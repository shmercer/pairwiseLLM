#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <fcntl.h>
#ifdef __linux__
#include <errno.h>
#include <limits.h>
#include <linux/magic.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <sys/statfs.h>
#include <unistd.h>

static const int directory_flags = O_DIRECTORY | O_PATH | O_NOFOLLOW | O_CLOEXEC;

static int open_retained_parent(char *path, char **leaf)
{
    int parent = open("/", directory_flags);
    char *rest;
    *leaf = strtok_r(path, "/", &rest);
    if (parent == -1 || *leaf == NULL)
        return -1;
    for (char *next; (next = strtok_r(NULL, "/", &rest)) != NULL; *leaf = next) {
        int directory = openat(parent, *leaf, directory_flags);
        if (directory == -1)
            return -1;
        close(parent);
        parent = directory;
    }
    return parent;
}

static int same_file(const struct stat *before, const struct stat *after)
{
    return S_ISREG(after->st_mode) &&
        before->st_dev == after->st_dev && before->st_ino == after->st_ino &&
        before->st_size == after->st_size &&
        before->st_mtim.tv_sec == after->st_mtim.tv_sec &&
        before->st_mtim.tv_nsec == after->st_mtim.tv_nsec &&
        before->st_ctim.tv_sec == after->st_ctim.tv_sec &&
        before->st_ctim.tv_nsec == after->st_ctim.tv_nsec;
}

static int write_bytes(int fd, const char *bytes, size_t length)
{
    while (length > 0) {
        ssize_t count = write(fd, bytes, length);
        if (count == -1 && errno == EINTR)
            continue;
        if (count <= 0)
            return 0;
        bytes += count;
        length -= (size_t) count;
    }
    return 1;
}

/* This mode runs in a short-lived child. Exit closes every descriptor,
   including on error. Emit only bytes from a stable, named regular file. */
int read_retained_file(char *path, const char *limit_arg)
{
    char *end;
    errno = 0;
    unsigned long limit = strtoul(limit_arg, &end, 10);
    if (errno || end == limit_arg || *end || limit > 16UL * 1024 * 1024 ||
        path[0] != '/' || path[strlen(path) - 1] == '/')
        return 1;

    char *name;
    int parent = open_retained_parent(path, &name);
    if (parent == -1)
        return 1;

    /* O_PATH inspects even a special file without opening it for I/O.
       The procfs path opens that same inode and never resolves the artifact name again. */
    int pinned = openat(parent, name, O_PATH | O_NOFOLLOW | O_CLOEXEC);
    struct stat before, after, named;
    if (pinned == -1 || fstat(pinned, &before) == -1 || !S_ISREG(before.st_mode) ||
        before.st_size < 0 || before.st_size > (off_t) limit)
        return 1;

    char fd_path[64];
    snprintf(fd_path, sizeof(fd_path), "/proc/self/fd/%d", pinned);
    int file = open(fd_path, O_RDONLY | O_NONBLOCK | O_CLOEXEC);
    if (file == -1 || fstat(file, &after) == -1 || !same_file(&before, &after))
        return 1;

    size_t expected = (size_t) before.st_size;
    char *bytes = malloc(expected + 1);
    if (bytes == NULL)
        return 1;
    size_t used = 0;
    ssize_t count;
    while (used <= expected) {
        count = read(file, bytes + used, expected + 1 - used);
        if (count == -1 && errno == EINTR)
            continue;
        if (count <= 0)
            break;
        used += (size_t) count;
    }
    int ok = count == 0 && used == expected &&
        fstat(file, &after) == 0 && same_file(&before, &after) &&
        fstatat(parent, name, &named, AT_SYMLINK_NOFOLLOW) == 0 && same_file(&before, &named) &&
        write_bytes(STDOUT_FILENO, bytes, used);
    free(bytes);
    return ok ? 0 : 1;
}

#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
static int reference_path(const char *path)
{
    if (*path != '/' || !path[1] || strlen(path) >= PATH_MAX)
        return 0;
    for (const char *part = path + 1; ; ) {
        size_t length = strcspn(part, "/");
        if (length == 0 || (length == 1 && part[0] == '.') ||
            (length == 2 && part[0] == '.' && part[1] == '.'))
            return 0;
        if (part[length] == '\0')
            return 1;
        part += length + 1;
    }
}

static int on_same_mount(int store, int destination)
{
    struct statx left, right;
    return statx(store, "", AT_EMPTY_PATH, STATX_MNT_ID, &left) == 0 &&
        statx(destination, "", AT_EMPTY_PATH, STATX_MNT_ID, &right) == 0 &&
        (left.stx_mask & STATX_MNT_ID) && (right.stx_mask & STATX_MNT_ID) &&
        left.stx_mnt_id == right.stx_mnt_id;
}

static int still_at_path(int proc, int fd, const char *path, size_t length)
{
    char descriptor[32], actual[PATH_MAX];
    snprintf(descriptor, sizeof(descriptor), "%d", fd);
    ssize_t size = readlinkat(proc, descriptor, actual, sizeof(actual));
    return size >= 0 && (size_t) size == length && memcmp(actual, path, length) == 0;
}

/* Validate and publish against the same directory descriptor. A strict path
   and a single mount make the store prefix unambiguous, including bind aliases. */
static int write_reference(const char *store, const char *path, const char *bytes)
{
    size_t size = bytes == NULL ? 0 : strlen(bytes), store_length = strlen(store);
    if ((bytes != NULL && (size == 0 || size > 16 * 1024)) ||
        !reference_path(store) || !reference_path(path) ||
        (strncmp(path, store, store_length) == 0 &&
         (path[store_length] == '/' || path[store_length] == '\0')))
        return 1;

    char store_parts[PATH_MAX], path_parts[PATH_MAX], *store_name, *name;
    strcpy(store_parts, store);
    strcpy(path_parts, path);
    int store_parent = open_retained_parent(store_parts, &store_name);
    if (store_parent == -1)
        return 1;
    int store_fd = openat(store_parent, store_name, directory_flags);
    int parent = open_retained_parent(path_parts, &name);
    if (store_fd == -1 || parent == -1 || !on_same_mount(store_fd, parent))
        return 1;

    int proc = open("/proc/self/fd", directory_flags);
    struct statfs fs;
    const char *slash = strrchr(path, '/');
    size_t parent_length = slash == path ? 1 : (size_t) (slash - path);
    if (proc == -1 || fstatfs(proc, &fs) == -1 || fs.f_type != PROC_SUPER_MAGIC ||
        !still_at_path(proc, store_fd, store, store_length) ||
        !still_at_path(proc, parent, path, parent_length))
        return 1;

    if (bytes == NULL) {
        struct stat existing;
        return !(fstatat(parent, name, &existing, AT_SYMLINK_NOFOLLOW) == -1 && errno == ENOENT);
    }

    /* The staged file has no name to replace. linkat() publishes the complete
       inode at most once and cannot replace any existing destination entry. */
    int file = openat(parent, ".", O_TMPFILE | O_WRONLY | O_CLOEXEC, S_IRUSR | S_IWUSR);
    if (file == -1 || fchmod(file, S_IRUSR | S_IWUSR) == -1 ||
        !write_bytes(file, bytes, size) || fsync(file) == -1)
        return 1;
    char descriptor[32];
    struct stat opened, source;
    snprintf(descriptor, sizeof(descriptor), "%d", file);
    return !(fstat(file, &opened) == 0 && opened.st_nlink == 0 &&
        fstatat(proc, descriptor, &source, 0) == 0 && same_file(&opened, &source) &&
        still_at_path(proc, store_fd, store, store_length) &&
        still_at_path(proc, parent, path, parent_length) &&
        linkat(proc, descriptor, parent, name, AT_SYMLINK_FOLLOW) == 0);
}
#endif

int check_retained_reference(const char *store, const char *path)
{
#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
    return write_reference(store, path, NULL);
#else
    (void) store;
    (void) path;
    return 1;
#endif
}

int write_retained_reference(const char *store, const char *path, const char *bytes)
{
#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
    return write_reference(store, path, bytes);
#else
    (void) store;
    (void) path;
    (void) bytes;
    return 1;
#endif
}
#endif

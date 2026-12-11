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

static int trusted_directory(int fd, int caller_only)
{
    struct stat info;
    if (fstat(fd, &info) == -1 || !S_ISDIR(info.st_mode))
        return 0;
    uid_t caller = geteuid();
    int shared_write = info.st_mode & (S_IWGRP | S_IWOTH);
    if (caller_only)
        return info.st_uid == caller && !shared_write;
    return (info.st_uid == 0 || info.st_uid == caller) &&
        (!shared_write || (info.st_mode & S_ISVTX));
}

static int open_retained_parent(char *path, char **leaf, int trusted)
{
    int parent = open("/", directory_flags);
    char *rest;
    *leaf = strtok_r(path, "/", &rest);
    if (parent == -1 || *leaf == NULL)
        return -1;
    for (char *next; (next = strtok_r(NULL, "/", &rest)) != NULL; *leaf = next) {
        if (trusted && !trusted_directory(parent, 0))
            return -1;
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

/* The short-lived helper owns the descriptors. Emit only bytes from a
   stable, named regular file. A recovery receipt must also be caller-owned. */
static int read_retained_at(int parent, const char *name, unsigned long limit, int trusted)
{
    /* O_PATH inspects even a special file without opening it for I/O.
       The procfs path opens that same inode and never resolves the artifact name again. */
    int pinned = openat(parent, name, O_PATH | O_NOFOLLOW | O_CLOEXEC);
    struct stat before, after, named;
    if (pinned == -1 || fstat(pinned, &before) == -1 || !S_ISREG(before.st_mode) ||
        before.st_size < 0 || before.st_size > (off_t) limit ||
        (trusted && (before.st_uid != geteuid() || (before.st_mode & (S_IWGRP | S_IWOTH)))))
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

int read_retained_file(char *path, const char *limit_arg)
{
    char *end;
    errno = 0;
    unsigned long limit = strtoul(limit_arg, &end, 10);
    if (errno || end == limit_arg || *end || limit > 16UL * 1024 * 1024 ||
        path[0] != '/' || path[strlen(path) - 1] == '/')
        return 1;

    char *name;
    int parent = open_retained_parent(path, &name, 0);
    return parent == -1 ? 1 : read_retained_at(parent, name, limit, 0);
}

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

int read_recovery_receipt(char *destination)
{
    if (!reference_path(destination))
        return 1;
    char *name;
    int parent = open_retained_parent(destination, &name, 1);
    if (parent == -1 || !trusted_directory(parent, 1))
        return 1;
    int cut = openat(parent, name, directory_flags);
    if (cut == -1 || !trusted_directory(cut, 1))
        return 1;
    return read_retained_at(cut, "handoff.json", 16384UL, 1);
}

#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
static int path_within(const char *path, const char *root)
{
    size_t length = strlen(root);
    if (strcmp(root, "/") == 0)
        return path[0] == '/';
    return strncmp(path, root, length) == 0 && (path[length] == '/' || path[length] == '\0');
}

struct mount_record {
    unsigned long long id;
    unsigned int major, minor;
    char root[PATH_MAX], point[PATH_MAX];
};

/* mountinfo escapes space, tab, newline and backslash with octal triplets. */
static int decode_mount_path(const char *start, const char *end, char *path)
{
    size_t size = 0;
    while (start < end && size < PATH_MAX - 1) {
        if (*start != '\\') {
            path[size++] = *start++;
            continue;
        }
        if (end - start < 4)
            return 0;
        if (memcmp(start, "\\040", 4) == 0)
            path[size++] = ' ';
        else if (memcmp(start, "\\011", 4) == 0)
            path[size++] = '\t';
        else if (memcmp(start, "\\012", 4) == 0)
            path[size++] = '\n';
        else if (memcmp(start, "\\134", 4) == 0)
            path[size++] = '\\';
        else
            return 0;
        start += 4;
    }
    path[size] = '\0';
    return start == end && (strcmp(path, "/") == 0 || reference_path(path));
}

static int parse_mount_record(const char *line, const char *end, struct mount_record *entry)
{
    unsigned long long parent_id;
    int offset = 0;
    if (sscanf(line, "%llu %llu %u:%u %n", &entry->id, &parent_id,
               &entry->major, &entry->minor, &offset) != 4 || offset == 0 || offset >= end - line)
        return 0;
    const char *root = line + offset;
    const char *split = memchr(root, ' ', end - root);
    if (split == NULL)
        return 0;
    const char *point = split + 1;
    const char *options = memchr(point, ' ', end - point);
    if (options == NULL || !decode_mount_path(root, split, entry->root) ||
        !decode_mount_path(point, options, entry->point))
        return 0;
    const char *separator = memmem(options + 1, end - options - 1, " - ", 3);
    if (separator == NULL || separator == options + 1)
        return 0;
    const char *type = separator + 3;
    const char *source = memchr(type, ' ', end - type);
    if (source == NULL || source == type)
        return 0;
    const char *super_options = memchr(source + 1, ' ', end - source - 1);
    return super_options != NULL && super_options > source + 1 && super_options + 1 < end;
}

/* All chosen directories already share a mount ID and have pinned names.
   Look for inbound mounts as well: an outside backing directory can be exposed
   at a descendant of either protected directory. Use one mountinfo snapshot
   so the backing coordinates and the aliases are checked against the same view. */
static int mountinfo_allows_output(const char *table, unsigned long long id,
                                   unsigned int major, unsigned int minor,
                                   const char *parent, const char *store, const char *cut)
{
    struct mount_record entry;
    char backing[2 * PATH_MAX];
    int found = 0;
    for (const char *line = table; *line; ) {
        const char *end = strchr(line, '\n');
        if (end == NULL || !parse_mount_record(line, end, &entry))
            return 0;
        line = end + 1;
        if (entry.id != id)
            continue;
        if (found || entry.major != major || entry.minor != minor ||
            !path_within(parent, entry.point) || !path_within(store, entry.point) ||
            (cut != NULL && !path_within(cut, entry.point)))
            return 0;
        const char *suffix = parent + strlen(entry.point);
        if (entry.point[1] == '\0')
            suffix = parent;
        if (strcmp(entry.root, "/") == 0 && *suffix == '/')
            suffix++;
        int size = snprintf(backing, sizeof(backing), "%s%s", entry.root, suffix);
        if (size < 0 || (size_t) size >= sizeof(backing))
            return 0;
        found = 1;
    }
    if (!found)
        return 0;

    for (const char *line = table; *line; ) {
        const char *end = strchr(line, '\n');
        if (end == NULL || !parse_mount_record(line, end, &entry))
            return 0;
        line = end + 1;
        if (entry.major == major && entry.minor == minor &&
            (path_within(entry.point, store) || (cut != NULL && path_within(entry.point, cut))) &&
            path_within(backing, entry.root))
            return 0;
    }
    return 1;
}

static int output_mount(int fd, struct statx *mount)
{
    return fd != -1 && statx(fd, "", AT_EMPTY_PATH, STATX_MNT_ID, mount) == 0 &&
        (mount->stx_mask & STATX_MNT_ID);
}

static int reference_mounts_allow_output(int parent, int store_fd, int cut_fd,
                                         const char *parent_path, const char *store, const char *cut)
{
    struct statx output, protected;
    if (!output_mount(parent, &output) || !output_mount(store_fd, &protected) ||
        output.stx_mnt_id != protected.stx_mnt_id ||
        (cut != NULL && (!output_mount(cut_fd, &protected) || output.stx_mnt_id != protected.stx_mnt_id)))
        return 0;

    const size_t limit = 8U * 1024 * 1024;
    FILE *stream = fopen("/proc/self/mountinfo", "re");
    struct statfs fs;
    if (stream == NULL)
        return 0;
    char *table = malloc(limit + 1);
    int ok = 0;
    if (table != NULL && fstatfs(fileno(stream), &fs) == 0 && fs.f_type == PROC_SUPER_MAGIC) {
        size_t size = fread(table, 1, limit + 1, stream);
        if (size <= limit && feof(stream) && !ferror(stream) && memchr(table, '\0', size) == NULL) {
            table[size] = '\0';
            ok = mountinfo_allows_output(table, output.stx_mnt_id,
                output.stx_dev_major, output.stx_dev_minor, parent_path, store, cut);
        }
    }
    free(table);
    fclose(stream);
    return ok;
}

static int still_at_path(int proc, int fd, const char *path, size_t length)
{
    char descriptor[32], actual[PATH_MAX];
    snprintf(descriptor, sizeof(descriptor), "%d", fd);
    ssize_t size = readlinkat(proc, descriptor, actual, sizeof(actual));
    return size >= 0 && (size_t) size == length && memcmp(actual, path, length) == 0;
}

static int open_output_directory(const char *path)
{
    char parts[PATH_MAX], *name;
    strcpy(parts, path);
    int parent = open_retained_parent(parts, &name, 0);
    if (parent == -1)
        return -1;
    int directory = openat(parent, name, directory_flags);
    close(parent);
    return directory;
}

/* Check both protected directories in the same helper that links the file. */
static int write_reference(const char *store, const char *path, const char *bytes, const char *cut)
{
    size_t size = bytes == NULL ? 0 : strlen(bytes);
    if ((bytes != NULL && (size == 0 || size > 16 * 1024)) ||
        !reference_path(store) || !reference_path(path) || path_within(path, store) ||
        (cut != NULL && (!reference_path(cut) || path_within(path, cut))))
        return 1;

    char path_parts[PATH_MAX], parent_path[PATH_MAX], *name;
    strcpy(path_parts, path);
    int parent = open_retained_parent(path_parts, &name, 0);
    int store_fd = open_output_directory(store);
    int cut_fd = cut == NULL ? -1 : open_output_directory(cut);
    const char *slash = strrchr(path, '/');
    size_t parent_length = slash == path ? 1 : (size_t) (slash - path);
    memcpy(parent_path, path, parent_length);
    parent_path[parent_length] = '\0';

    int proc = open("/proc/self/fd", directory_flags);
    struct statfs fs;
    if (parent == -1 || store_fd == -1 || (cut != NULL && cut_fd == -1) ||
        proc == -1 || fstatfs(proc, &fs) == -1 || fs.f_type != PROC_SUPER_MAGIC ||
        !still_at_path(proc, store_fd, store, strlen(store)) ||
        (cut != NULL && !still_at_path(proc, cut_fd, cut, strlen(cut))) ||
        !still_at_path(proc, parent, path, parent_length) ||
        !reference_mounts_allow_output(parent, store_fd, cut_fd, parent_path, store, cut))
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
        still_at_path(proc, store_fd, store, strlen(store)) &&
        (cut == NULL || still_at_path(proc, cut_fd, cut, strlen(cut))) &&
        still_at_path(proc, parent, path, parent_length) &&
        reference_mounts_allow_output(parent, store_fd, cut_fd, parent_path, store, cut) &&
        linkat(proc, descriptor, parent, name, AT_SYMLINK_FOLLOW) == 0);
}
#endif

int check_retained_reference(const char *store, const char *path, const char *cut)
{
#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
    return write_reference(store, path, NULL, cut);
#else
    (void) store;
    (void) path;
    (void) cut;
    return 1;
#endif
}

int write_retained_reference(const char *store, const char *path, const char *bytes, const char *cut)
{
#if defined(O_TMPFILE) && defined(STATX_MNT_ID) && defined(PROC_SUPER_MAGIC)
    return write_reference(store, path, bytes, cut);
#else
    (void) store;
    (void) path;
    (void) bytes;
    (void) cut;
    return 1;
#endif
}
#endif

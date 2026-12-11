#if defined(__linux__) && !defined(_GNU_SOURCE)
#define _GNU_SOURCE
#endif
#include <fcntl.h>
#ifdef __linux__
#include <errno.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/stat.h>
#include <unistd.h>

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

static int write_bytes(const unsigned char *bytes, size_t length)
{
    while (length > 0) {
        ssize_t count = write(STDOUT_FILENO, bytes, length);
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
    char *end, *rest;
    errno = 0;
    unsigned long limit = strtoul(limit_arg, &end, 10);
    if (errno || end == limit_arg || *end || limit > 16UL * 1024 * 1024 ||
        path[0] != '/' || path[strlen(path) - 1] == '/')
        return 1;

    int parent = open("/", O_DIRECTORY | O_PATH | O_CLOEXEC);
    if (parent == -1)
        return 1;
    char *name = strtok_r(path, "/", &rest);
    if (name == NULL)
        return 1;
    for (char *next; (next = strtok_r(NULL, "/", &rest)) != NULL; name = next) {
        int directory = openat(parent, name, O_DIRECTORY | O_PATH | O_NOFOLLOW | O_CLOEXEC);
        if (directory == -1)
            return 1;
        close(parent);
        parent = directory;
    }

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
    unsigned char *bytes = malloc(expected + 1);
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
        write_bytes(bytes, used);
    free(bytes);
    return ok ? 0 : 1;
}
#endif

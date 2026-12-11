#include <errno.h>
#include <fcntl.h>
#include <unistd.h>
#ifdef __linux__
#include <string.h>
int read_retained_file(char *path, const char *limit);
int read_recovery_receipt(char *destination);
int write_retained_reference(const char *store, const char *path, const char *bytes, const char *cut);
int check_retained_reference(const char *store, const char *path, const char *cut);
#endif

/* processx supplies its poll connection as fd 3. Keep launch status out of
   stdout and stderr, and close this descriptor when execv succeeds. */
static int notify(char byte)
{
    ssize_t written;
    do {
        written = write(3, &byte, 1);
    } while (written == -1 && errno == EINTR);
    return written == 1;
}

int main(int argc, char *argv[])
{
#ifdef __linux__
    if (argc == 4 && strcmp(argv[1], "--read-retained") == 0)
        return read_retained_file(argv[2], argv[3]);
    if (argc == 3 && strcmp(argv[1], "--read-recovery-receipt") == 0)
        return read_recovery_receipt(argv[2]);
    if ((argc == 5 || argc == 6) && strcmp(argv[1], "--write-reference") == 0)
        return write_retained_reference(argv[2], argv[3], argv[4], argv[5]);
    if ((argc == 4 || argc == 5) && strcmp(argv[1], "--check-reference") == 0)
        return check_retained_reference(argv[2], argv[3], argv[4]);
#endif
    if (argc < 2 || argv[1][0] != '/' ||
        fcntl(3, F_SETFD, FD_CLOEXEC) == -1 || !notify(1))
        _exit(125);

    /* A second byte reports a returned execv. The exit code is kept separate
       because a successfully launched backend can also exit with 125. */
    execv(argv[1], argv + 1);
    notify(0);
    _exit(125);
}

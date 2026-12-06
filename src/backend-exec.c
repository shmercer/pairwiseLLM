#include <errno.h>
#include <fcntl.h>
#include <unistd.h>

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
    if (argc < 2 || argv[1][0] != '/' ||
        fcntl(3, F_SETFD, FD_CLOEXEC) == -1 || !notify(1))
        _exit(125);

    /* A second byte reports a returned execv. The exit code is kept separate
       because a successfully launched backend can also exit with 125. */
    execv(argv[1], argv + 1);
    notify(0);
    _exit(125);
}

/* Exercise the production parser with mountinfo fixtures. No mounts are made. */
#include "retained-read.c"
#include <assert.h>

#if !defined(O_TMPFILE) || !defined(STATX_MNT_ID) || !defined(PROC_SUPER_MAGIC)
int main(void)
{
    return 77;
}
#else
static int allows(const char *info, const char *path, const char *cut)
{
    return mountinfo_allows_output(info, 10, 8, 1, path, "/local/store", cut);
}

int main(int argc, char **argv)
{
    assert(argc == 2);
    /* Namespace positions on mount 10 live below /subvolume on the backing FS. */
    #define BASE "10 1 8:1 /subvolume /local rw - ext4 /dev/test rw\n"
    #define STORE_ALIAS "31 10 8:1 /subvolume/exports\\040space /local/store/inbound rw - ext4 /dev/test rw\n"
    #define CUT_ALIAS "32 10 8:1 /subvolume/exports\\040space /local/cut/inbound rw - ext4 /dev/test rw\n"
    assert(allows(BASE, "/local/exports space/child", "/local/cut"));
    assert(!allows(BASE STORE_ALIAS, "/local/exports space/child", NULL));
    assert(!allows(STORE_ALIAS BASE, "/local/exports space", "/local/cut"));
    assert(!allows(BASE CUT_ALIAS, "/local/exports space", "/local/cut"));
    assert(allows(BASE CUT_ALIAS, "/local/exports space", NULL));
    assert(allows(BASE STORE_ALIAS CUT_ALIAS, "/local/exports space2", "/local/cut"));
    assert(allows(BASE "31 10 8:2 /subvolume/exports\\040space /local/store/inbound rw - ext4 /dev/other rw\n",
                  "/local/exports space", "/local/cut"));
    assert(allows(BASE "31 10 8:1 /subvolume/exports\\040space /local/store-other/inbound rw - ext4 /dev/test rw\n",
                  "/local/exports space", "/local/cut"));
    assert(!allows(STORE_ALIAS, "/local/exports space", "/local/cut"));
    assert(!allows(BASE BASE, "/local/exports space", "/local/cut"));
    assert(!allows(BASE "truncated", "/local/exports space", "/local/cut"));
    assert(!allows(BASE "31 10 8:1 /subvolume/exports\\040space /local/store/in\\040bound", "/local/exports space", NULL));
    assert(!allows(BASE "31 10 8:1 /subvolume/exports\\041space /local/store/inbound rw - ext4 /dev/test rw\n",
                   "/local/exports space", NULL));
    assert(!allows(BASE "31 10 8:1 /subvolume/exports /local/store/inbound rw - ext4\n",
                   "/local/out", NULL));
    assert(!allows(BASE, "/elsewhere", NULL));
    assert(!mountinfo_allows_output(BASE, 10, 8, 2, "/local/out", "/local/store", NULL));

    /* Trust checks on a disposable fixture, independently of namespace root ownership. */
    int fd = open(argv[1], directory_flags);
    assert(fd != -1 && trusted_directory(fd, 1) && trusted_directory(fd, 0));
    assert(chmod(argv[1], 0770) == 0 && !trusted_directory(fd, 1) && !trusted_directory(fd, 0));
    assert(chmod(argv[1], 01777) == 0 && !trusted_directory(fd, 1) && trusted_directory(fd, 0));
    assert(chmod(argv[1], 0700) == 0);
    close(fd);
    return 0;
}

#endif

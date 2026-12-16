#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <grp.h>
#include <netinet/in.h>
#include <pwd.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <string.h>
#include <sys/socket.h>
#include <sys/stat.h>
#include <sys/statvfs.h>
#include <time.h>
#include <unistd.h>

#define CONSTANT(name, value) printf("(define %s %lld)\n", name, (long long)(value))
#define OFFSET(name, type, member) printf("(define %s %zu)\n", name, offsetof(type, member))

#ifdef __APPLE__
#define MTIME st_mtimespec
/* On x86-64 the headers bind stat, fstat and lstat to stat$INODE64 and the
   like, whose struct stat this program sees; a lookup of a plain name finds
   the older call, whose layout differs. */
#define STAT_ENTRY "stat" __DARWIN_SUF_64_BIT_INO_T
#define FSTAT_ENTRY "fstat" __DARWIN_SUF_64_BIT_INO_T
#define LSTAT_ENTRY "lstat" __DARWIN_SUF_64_BIT_INO_T
/* The headers bind realpath to this name on both machines; the plain
   name is an older call. */
#define REALPATH_ENTRY "realpath" __DARWIN_SUF_EXTSN
#else
#define MTIME st_mtim
#define STAT_ENTRY "stat"
#define FSTAT_ENTRY "fstat"
#define LSTAT_ENTRY "lstat"
#define REALPATH_ENTRY "realpath"
#endif

struct field {
    const char *name;
    size_t offset;
    size_t size;
    int is_signed;
};

#define FIELD(type, name, member)                                                                              \
    {name, offsetof(type, member), sizeof(((type *)0)->member), (__typeof__(((type *)0)->member))-1 < 0}

static int by_offset(const void *a, const void *b)
{
    size_t x = ((const struct field *)a)->offset, y = ((const struct field *)b)->offset;
    return (x > y) - (x < y);
}

static void padding(size_t *at, size_t to)
{
    if (to > *at) printf("\n    [pad-%zu (array %zu unsigned-8)]", *at, to - *at);
    *at = to;
}

/* Fields the Scheme side never reads are padding, so the ftype has the
   size and offsets of this system's struct whatever else it holds. */
static void ftype(const char *name, struct field *fields, size_t count, size_t size)
{
    size_t at = 0;
    qsort(fields, count, sizeof fields[0], by_offset);
    printf("(define-ftype %s\n  (struct", name);
    for (size_t i = 0; i != count; ++i) {
        padding(&at, fields[i].offset);
        printf("\n    [%s %s-%zu]", fields[i].name, fields[i].is_signed ? "integer" : "unsigned",
               fields[i].size * 8);
        at += fields[i].size;
    }
    padding(&at, size);
    printf("))\n");
}

static void stat_ftype(void)
{
    struct field fields[] = {
        FIELD(struct stat, "device", st_dev),
        FIELD(struct stat, "inode", st_ino),
        FIELD(struct stat, "links", st_nlink),
        FIELD(struct stat, "mode", st_mode),
        FIELD(struct stat, "uid", st_uid),
        FIELD(struct stat, "gid", st_gid),
        FIELD(struct stat, "size", st_size),
        FIELD(struct stat, "blocks", st_blocks),
        FIELD(struct stat, "modified", MTIME.tv_sec),
        FIELD(struct stat, "modified-nanoseconds", MTIME.tv_nsec),
    };
    ftype("stat", fields, sizeof fields / sizeof fields[0], sizeof(struct stat));
}

/* macOS's block and file counts are 32 bits wide. */
static void statvfs_ftype(void)
{
    struct field fields[] = {
        FIELD(struct statvfs, "fragment-size", f_frsize),
        FIELD(struct statvfs, "blocks", f_blocks),
        FIELD(struct statvfs, "blocks-free", f_bfree),
        FIELD(struct statvfs, "blocks-available", f_bavail),
        FIELD(struct statvfs, "files", f_files),
        FIELD(struct statvfs, "files-free", f_ffree),
    };
    ftype("statvfs", fields, sizeof fields / sizeof fields[0], sizeof(struct statvfs));
}

static void timespec_ftype(void)
{
    struct field fields[] = {
        FIELD(struct timespec, "seconds", tv_sec),
        FIELD(struct timespec, "nanoseconds", tv_nsec),
    };
    ftype("timespec", fields, sizeof fields / sizeof fields[0], sizeof(struct timespec));
}

int main(void)
{
    printf("(define stat-entry \"%s\")\n", STAT_ENTRY);
    printf("(define fstat-entry \"%s\")\n", FSTAT_ENTRY);
    printf("(define lstat-entry \"%s\")\n", LSTAT_ENTRY);
    printf("(define realpath-entry \"%s\")\n", REALPATH_ENTRY);
    stat_ftype();
    statvfs_ftype();
    timespec_ftype();
    printf("(define passwd-size %zu)\n", sizeof(struct passwd));
    OFFSET("passwd-name", struct passwd, pw_name);
    OFFSET("passwd-home", struct passwd, pw_dir);
    printf("(define group-size %zu)\n", sizeof(struct group));
    OFFSET("group-name", struct group, gr_name);
    /* glibc's strerror_r returns the message, which need not be in the
       buffer; the POSIX one, which macOS has, returns 0 and fills the
       buffer. */
    {
        char buffer[1];
        printf("(define strerror-r-returns-message? %s)\n",
               _Generic(strerror_r(0, buffer, sizeof buffer), char *: "#t", default: "#f"));
    }
    CONSTANT("sc-clk-tck", _SC_CLK_TCK);
    CONSTANT("sc-pagesize", _SC_PAGESIZE);
    CONSTANT("sc-nprocessors-onln", _SC_NPROCESSORS_ONLN);
    CONSTANT("s-ifmt", S_IFMT);
    CONSTANT("s-ifdir", S_IFDIR);
    CONSTANT("s-ifreg", S_IFREG);
    CONSTANT("s-iflnk", S_IFLNK);

    CONSTANT("o-rdonly", O_RDONLY);
    CONSTANT("o-wronly", O_WRONLY);
    CONSTANT("o-creat", O_CREAT);
    CONSTANT("o-excl", O_EXCL);
    CONSTANT("o-cloexec", O_CLOEXEC);
    CONSTANT("o-nonblock", O_NONBLOCK);
    CONSTANT("o-noctty", O_NOCTTY);
    CONSTANT("f-getfl", F_GETFL);
    CONSTANT("f-setfl", F_SETFL);
    CONSTANT("at-fdcwd", AT_FDCWD);
    CONSTANT("at-symlink-nofollow", AT_SYMLINK_NOFOLLOW);
    CONSTANT("utime-omit", UTIME_OMIT);
    /* macOS's fsync leaves the data in the drive's cache; F_FULLFSYNC asks
       the drive to write it to the medium. */
#ifdef F_FULLFSYNC
    CONSTANT("f-fullfsync", F_FULLFSYNC);
#else
    printf("(define f-fullfsync #f)\n");
#endif

    CONSTANT("enoent", ENOENT);
    CONSTANT("esrch", ESRCH);
    CONSTANT("eintr", EINTR);
    CONSTANT("eio", EIO);
    CONSTANT("eacces", EACCES);
    CONSTANT("einval", EINVAL);
    CONSTANT("erange", ERANGE);
    CONSTANT("enodata", ENODATA);
    CONSTANT("enotsup", ENOTSUP);
    CONSTANT("enotdir", ENOTDIR);
    CONSTANT("eisdir", EISDIR);
    CONSTANT("exdev", EXDEV);
    CONSTANT("enotempty", ENOTEMPTY);
    CONSTANT("enxio", ENXIO);
    CONSTANT("enodev", ENODEV);
    CONSTANT("eopnotsupp", EOPNOTSUPP);
    CONSTANT("eexist", EEXIST);

    CONSTANT("af-inet", AF_INET);
    CONSTANT("sock-stream", SOCK_STREAM);
    CONSTANT("sol-socket", SOL_SOCKET);
    CONSTANT("so-reuseaddr", SO_REUSEADDR);
    CONSTANT("shut-rdwr", SHUT_RDWR);
    /* A write to a closed socket raises SIGPIPE unless the send says not
       to, where MSG_NOSIGNAL exists, or the socket says so once, where
       SO_NOSIGPIPE does. */
#ifdef MSG_NOSIGNAL
    CONSTANT("msg-nosignal", MSG_NOSIGNAL);
#else
    CONSTANT("msg-nosignal", 0);
#endif
#ifdef SO_NOSIGPIPE
    CONSTANT("so-nosigpipe", SO_NOSIGPIPE);
#else
    printf("(define so-nosigpipe #f)\n");
#endif
    printf("(define sockaddr-in-size %zu)\n", sizeof(struct sockaddr_in));
#ifdef __APPLE__
    OFFSET("sockaddr-in-length", struct sockaddr_in, sin_len);
#else
    printf("(define sockaddr-in-length #f)\n");
#endif
    OFFSET("sockaddr-in-family", struct sockaddr_in, sin_family);
    printf("(define sockaddr-in-family-size %zu)\n", sizeof(((struct sockaddr_in *)0)->sin_family));
    OFFSET("sockaddr-in-port", struct sockaddr_in, sin_port);
    OFFSET("sockaddr-in-addr", struct sockaddr_in, sin_addr);
    return 0;
}

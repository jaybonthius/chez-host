#define _GNU_SOURCE
#include <errno.h>
#include <fcntl.h>
#include <netinet/in.h>
#include <stddef.h>
#include <stdio.h>
#include <stdlib.h>
#include <sys/socket.h>
#include <sys/stat.h>

#define CONSTANT(name, value) printf("(define %s %lld)\n", name, (long long)(value))
#define OFFSET(name, type, member) printf("(define %s %zu)\n", name, offsetof(type, member))

#ifdef __APPLE__
#define MTIME st_mtimespec
/* On x86-64 the headers bind lstat to lstat$INODE64, whose struct stat this
   program sees; a lookup of plain "lstat" finds the older call, whose
   layout differs. */
#define LSTAT_ENTRY "lstat" __DARWIN_SUF_64_BIT_INO_T
#else
#define MTIME st_mtim
#define LSTAT_ENTRY "lstat"
#endif

struct field {
    const char *name;
    size_t offset;
    size_t size;
    int is_signed;
};

#define FIELD(name, member)                                                                                    \
    {name, offsetof(struct stat, member), sizeof(((struct stat *)0)->member),                                  \
     (__typeof__(((struct stat *)0)->member))-1 < 0}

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
   size and offsets of this system's struct stat whatever else it holds. */
static void stat_ftype(void)
{
    struct field fields[] = {
        FIELD("links", st_nlink),        FIELD("mode", st_mode),   FIELD("uid", st_uid),
        FIELD("gid", st_gid),            FIELD("size", st_size),   FIELD("blocks", st_blocks),
        FIELD("modified", MTIME.tv_sec), FIELD("modified-nanoseconds", MTIME.tv_nsec),
    };
    size_t count = sizeof fields / sizeof fields[0], at = 0;
    qsort(fields, count, sizeof fields[0], by_offset);
    printf("(define-ftype stat\n  (struct");
    for (size_t i = 0; i != count; ++i) {
        padding(&at, fields[i].offset);
        printf("\n    [%s %s-%zu]", fields[i].name, fields[i].is_signed ? "integer" : "unsigned",
               fields[i].size * 8);
        at += fields[i].size;
    }
    padding(&at, sizeof(struct stat));
    printf("))\n");
}

int main(void)
{
    printf("(define lstat-entry \"%s\")\n", LSTAT_ENTRY);
    stat_ftype();
    CONSTANT("s-ifmt", S_IFMT);
    CONSTANT("s-ifdir", S_IFDIR);
    CONSTANT("s-ifreg", S_IFREG);
    CONSTANT("s-iflnk", S_IFLNK);

    CONSTANT("o-rdonly", O_RDONLY);
    CONSTANT("o-cloexec", O_CLOEXEC);

    CONSTANT("enoent", ENOENT);
    CONSTANT("esrch", ESRCH);
    CONSTANT("eintr", EINTR);
    CONSTANT("eio", EIO);
    CONSTANT("eacces", EACCES);
    CONSTANT("einval", EINVAL);
    CONSTANT("erange", ERANGE);
    CONSTANT("enodata", ENODATA);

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

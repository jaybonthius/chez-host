# chez-host

Questions to the system that read no file tree a caller could point elsewhere, for threaded Chez Scheme 10.4.1 on Linux with glibc and on macOS: the clock rate, page size and processor count, the host's name, account names, a file system's space, a path's owner and mode, and a reader for kernel files that tells a missing file from a refused one. It binds the C library with `foreign-procedure`, and offers the system's numbers and struct layouts that a binding of its own needs, read at build time by a small C program. On macOS, `host-clock-ticks`, `host-page-size`, `host-cpu-count` and `host-file-system-space` give wrong answers: they use Linux's `sysconf` numbers and glibc's `struct statvfs`.

```scheme
(import (chezscheme) (host))

(host-clock-ticks)                                   ; 100
(host-user-name 1000)                                ; "ada"
(file-system-space-available (host-file-system-space "/"))
(host-read-file "/proc/loadavg")                     ; "0.52 0.61 0.66 2/1310 48211\n"
(host-read-file "/proc/999999/stat")                 ; #f
```

| Form | What it does |
|---|---|
| `(host-clock-ticks)`, `(host-page-size)`, `(host-cpu-count)` | `sysconf`'s clock ticks per second, page size in bytes and processors online |
| `(host-name)` | the host's name |
| `(host-user-name uid)`, `(host-group-name gid)` | the account's name, or `#f` for an id with none; through `getpwuid_r` and `getgrgid_r`, so the system's name service is asked, which may be a network directory |
| `(host-file-system-space path)` | a `file-system-space` from `statvfs`: `file-system-space-total`, `-free` and `-available` in bytes, `-files` and `-files-free`. Raises `&i/o-file-does-not-exist`, `&i/o-file-protection` or `&i/o-filename`, naming the path, when the system refuses |
| `(host-read-file path)` | the file's text, read to its end, as a kernel file needs (its length is 0); `#f` when the file is absent or has no value now; raises `&i/o-file-protection` when refused and `&i/o-filename` for any other failure, naming the path |
| `(host-read-link path)` | a symbolic link's target, or `#f` and raises as `host-read-file` |
| `(host-path-owner-and-mode path)` | a pair of the owner's user id and the mode, file type bits included, of the path itself, not of what a link names; `#f` when it cannot be read |
| `(host-path-missing? path)` | whether the path is absent; any other failure leaves it taken to exist |
| `stat`, `lstat-entry` | an ftype of this system's `struct stat` with fields `links`, `mode`, `uid`, `gid`, `size`, `blocks`, `modified` and `modified-nanoseconds`, and the name to bind `lstat` by (`lstat$INODE64` on x86-64 macOS, whose plain `lstat` has another layout) |
| `s-ifmt`, `s-ifdir`, `s-ifreg`, `s-iflnk`, `af-inet`, `sock-stream`, `sol-socket`, `so-reuseaddr`, `shut-rdwr`, `eintr` | the C constants of the same names |
| `msg-nosignal`, `so-nosigpipe` | `MSG_NOSIGNAL`, or 0 where there is none; `SO_NOSIGPIPE`, or `#f` where there is none |
| `sockaddr-in-size`, `sockaddr-in-length`, `sockaddr-in-family`, `sockaddr-in-family-size`, `sockaddr-in-port`, `sockaddr-in-addr` | `struct sockaddr_in`'s size and its fields' offsets, `#f` for a length field the system lacks, and the family field's width in bytes |
| `(host-errno-kind errno)`, `(errno-kind name)` | what a failed read means, the mapping both readers use: `absent` for `ENOENT`, `ESRCH` (a process gone), and `EIO`, `ENODATA` and `EINVAL` (a device file with no value now); `denied` for `EACCES`; `error` otherwise |

Each call that can wait, on a network directory, a dead network mount or a device that a kernel file reads from, lets other threads collect while it waits, so a thread blocked in one holds up no other. The library keeps no state, and every procedure may be called from any thread.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The build needs a C compiler as `cc`. The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`, and run on the machine itself; those that read `/proc` run on Linux only. Programs import `(host)` with `--libdirs /path/to/chez-host/src::/path/to/chez-host/build/obj/src`. `(host)` includes `build/host/layout.ss`, found beside `src/host.sls` or in the working folder, so a build that compiles it elsewhere writes the file with `make layout LAYOUT=src/build/host/layout.ss`. `CAP` prefixes every build and test process.

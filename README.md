# chez-host

Questions to the system that read no file tree a caller could point elsewhere, for threaded Chez Scheme 10.4.1 on Linux with glibc and on macOS: the clock rate, page size and processor count, the host's name, account names and home folders, a file system's space, a path's owner and mode, its real path and modified time, the device and inode of an open file, flushing a file to the disk, opening a regular file without waiting on a FIFO or device, creating a file that must be new, and a reader for kernel files that tells a missing file from a refused one. It binds the C library with `foreign-procedure`, and offers the system's numbers and struct layouts that a binding of its own needs; every number and layout that differs between systems is read at build time by a small C program.

```scheme
(import (chezscheme) (host))

(host-clock-ticks)                                   ; 100
(host-user-name 1000)                                ; "ada"
(file-system-space-available (host-file-system-space "/"))
(host-read-file "/proc/loadavg")                     ; "0.52 0.61 0.66 2/1310 48211\n"
(host-read-file "/proc/999999/stat")                 ; #f
```

A path or a user name holding a NUL character raises an assertion, since C would read it as a shorter one.

| Form | What it does |
|---|---|
| `(host-clock-ticks)`, `(host-page-size)`, `(host-cpu-count)` | `sysconf`'s clock ticks per second, page size in bytes and processors online |
| `(host-name)` | the host's name |
| `(host-user-name uid)`, `(host-group-name gid)` | the account's name, or `#f` for an id with none; through `getpwuid_r` and `getgrgid_r`, so the system's name service is asked, which may be a network directory |
| `(host-user-home)`, `(host-user-home name)` | the home folder of the current user, by its id, or of the named user; `#f` for an unknown user. It is the account's, not `HOME` |
| `(host-file-system-space path)` | a `file-system-space` from `statvfs`: `file-system-space-total`, `-free` and `-available` in bytes, `-files` and `-files-free`. Raises `&i/o-file-does-not-exist`, `&i/o-file-protection` or `&i/o-filename`, naming the path, when the system refuses |
| `(host-read-file path)` | the file's text, read to its end, as a kernel file needs (its length is 0); `#f` when the file is absent or has no value now; raises `&i/o-file-protection` when refused and `&i/o-filename` for any other failure, naming the path |
| `(host-read-link path)` | a symbolic link's target, or `#f` and raises as `host-read-file` |
| `(host-open-regular-file path)` | a binary input port on the regular file at `path`, links followed, block-buffered and blocking; `#f` for a folder, FIFO, socket or device, which it opens only when the path changed kind since its `stat`, and then without waiting; raises `&i/o-file-does-not-exist`, `&i/o-file-protection` or `&i/o-filename`, naming the path, when the system refuses |
| `(host-open-new-file path mode)`, `(host-open-new-file path mode b-mode)` | creates the file at `path` with `mode`, less the umask, and returns a binary output port on it, block-buffered unless `b-mode` says otherwise; `#f` when anything is at `path`, a link included, which it never follows or opens, though a `path` ending in `/` raises; raises `&i/o-file-does-not-exist`, `&i/o-file-protection` or `&i/o-filename`, naming the path, when the system refuses; a raise or stop that lands as the call returns leaves the file, so a caller that must know every file it made calls it with interrupts disabled; on NFS or FUSE a create can leave the file it failed or answered `#f` for |
| `(host-path-owner-and-mode path)` | a pair of the owner's user id and the mode, file type bits included, of the path itself, not of what a link names; `#f` when it cannot be read |
| `(host-file-device-and-inode fd)` | a pair of the device and inode of the file open on the descriptor `fd`, whatever its path names now, through `fstat`; `#f` when it cannot be read. Compared with the `device` and `inode` an earlier `lstat` of the path read, it tells whether the file opened is the one examined |
| `(host-path-missing? path)` | whether the path is absent; any other failure leaves it taken to exist |
| `(host-real-path path)` | the absolute path with every link, `.` and `..` resolved, or `#f` when a part of it is missing or cannot be read |
| `(host-set-modified-time! path seconds)` | sets the path's modified time to `seconds` since 1970, of the path itself, not of what a link names, and leaves its access time; 0, or the errno when the system refuses |
| `(host-sync-file! fd)`, `(host-sync-file-data! fd)` | flushes an open file, and with the first form its attributes, to the medium: `fsync` and `fdatasync` on Linux; on macOS both `F_FULLFSYNC`, since `fsync` there leaves the data in the drive's cache, or `fsync` where the file system refuses it. 0, or the errno: a caller raises for a file it promised to write, and ignores the errno for a folder, which some file systems cannot flush |
| `(host-error-message errno)` | the system's message for an errno |
| `stat`, `lstat-entry` | an ftype of this system's `struct stat` with fields `device`, `inode`, `links`, `mode`, `uid`, `gid`, `size`, `blocks`, `modified` and `modified-nanoseconds`, and the name to bind `lstat` by (`lstat$INODE64` on x86-64 macOS, whose plain `lstat` has another layout) |
| `s-ifmt`, `s-ifdir`, `s-ifreg`, `s-iflnk`, `af-inet`, `sock-stream`, `sol-socket`, `so-reuseaddr`, `shut-rdwr`, `eintr`, `enotdir`, `eisdir`, `exdev`, `enotempty` | the C constants of the same names |
| `msg-nosignal`, `so-nosigpipe` | `MSG_NOSIGNAL`, or 0 where there is none; `SO_NOSIGPIPE`, or `#f` where there is none |
| `sockaddr-in-size`, `sockaddr-in-length`, `sockaddr-in-family`, `sockaddr-in-family-size`, `sockaddr-in-port`, `sockaddr-in-addr` | `struct sockaddr_in`'s size and its fields' offsets, `#f` for a length field the system lacks, and the family field's width in bytes |
| `(host-errno-kind errno)`, `(errno-kind name)` | what a failed read means, the mapping both readers use: `absent` for `ENOENT`, `ESRCH` (a process gone), and `EIO`, `ENODATA` and `EINVAL` (a device file with no value now); `denied` for `EACCES`; `error` otherwise |

Each call that can wait, on a network directory, a dead network mount or a device that a kernel file reads from, lets other threads collect while it waits, so a thread blocked in one holds up no other, except in the `fstat` that Chez's `open-fd-input-port` and `open-fd-output-port` repeat inside `host-open-regular-file` and `host-open-new-file`. The library keeps no state, and every procedure may be called from any thread.

## Building and testing

```sh
make SCHEME=/path/to/chez-10.4.1/scheme deps build
make SCHEME=/path/to/chez-10.4.1/scheme test
```

The build needs a C compiler as `cc`. The tests need [chez-test](https://github.com/jaybonthius/chez-test), found beside this library or at `TEST_DIR`, and run on the machine itself; those that read `/proc` run on Linux only, and on Linux the tests need `fusermount3` and `/dev/fuse`. Programs import `(host)` with `--libdirs /path/to/chez-host/src::/path/to/chez-host/build/obj/src`. `(host)` includes `build/host/layout.ss`, found beside `src/host.sls` or in the working folder, so a build that compiles it elsewhere writes the file with `make layout LAYOUT=src/build/host/layout.ss`. `CAP` prefixes every build and test process.

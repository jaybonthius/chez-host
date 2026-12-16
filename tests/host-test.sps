(import (chezscheme) (test) (host))

(define folder
  (let ([f (format "~a/chez-host-test-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))])
    (mkdir f)
    f))

(define (in-folder name) (string-append folder "/" name))

(define (command-output command)
  (let-values ([(to from errors pid) (open-process-ports command (buffer-mode block) (native-transcoder))])
    (close-port to)
    (let ([text (get-string-all from)])
      (close-port from)
      (close-port errors)
      (if (eof-object? text) "" text))))

(define (words text)
  (let loop ([chars (string->list text)] [word '()] [acc '()])
    (define (with-word) (if (null? word) acc (cons (list->string (reverse word)) acc)))
    (cond
      [(null? chars) (reverse (with-word))]
      [(char-whitespace? (car chars)) (loop (cdr chars) '() (with-word))]
      [else (loop (cdr chars) (cons (car chars) word) acc)])))

(define linux? (string=? "Linux" (car (words (command-output "uname -s")))))

(define (getconf name) (string->number (car (words (command-output (string-append "getconf " name))))))

(test "the clock rate, page size and processor count are the system's"
  (check-equal? (getconf "CLK_TCK") (host-clock-ticks))
  (check-equal? (getconf "PAGESIZE") (host-page-size))
  (check-equal? (getconf "_NPROCESSORS_ONLN") (host-cpu-count)))

(test "the host name is the system's"
  (check-equal? (car (words (command-output (if linux? "cat /proc/sys/kernel/hostname" "hostname")))) (host-name)))

(test "an account name is found by id, and an unknown id has none"
  (let ([uid (string->number (car (words (command-output "id -u"))))]
        [gid (string->number (car (words (command-output "id -g"))))])
    (check-equal? (car (words (command-output "id -un"))) (host-user-name uid))
    (check-equal? (car (words (command-output "id -gn"))) (host-group-name gid))
    ;; Not 4294967294, which is macOS's nobody.
    (check-equal? #f (host-user-name 4000000000))
    (check-equal? #f (host-group-name 4000000000))
    (check-raises assertion-violation? (host-user-name -1))
    (check-raises assertion-violation? (host-user-name "jay"))))

(test "a file system's space is what the system reports, and its sizes are ordered"
  (let ([space (host-file-system-space "/")])
    (check (>= (file-system-space-total space) (file-system-space-free space) (file-system-space-available space)))
    (check (<= (file-system-space-files-free space) (file-system-space-files space)))
    (if linux?
        (let ([stat (map string->number (words (command-output "stat -f -c '%b %S %c %d' /")))])
          (check-equal? (* (car stat) (cadr stat)) (file-system-space-total space))
          (check-equal? (caddr stat) (file-system-space-files space)))
        (check-equal? (* 1024 (string->number (cadr (words (command-output "df -P -k / | tail -1")))))
          (file-system-space-total space)))))

(test "a missing path's space raises a does-not-exist error naming the path and the system's reason"
  (check-raises i/o-file-does-not-exist-error? (host-file-system-space (in-folder "missing")))
  (check-equal? (list (in-folder "missing") (list (in-folder "missing") "No such file or directory"))
    (guard (c [(i/o-filename-error? c) (list (i/o-error-filename c) (condition-irritants c))])
      (host-file-system-space (in-folder "missing")))))

(when linux?
  (test "a kernel file is read to its end, though its length is 0"
    (let ([text (host-read-file "/proc/self/stat")])
      (check (string? text))
      (check-equal? (number->string (get-process-id)) (car (words text))))
    (let ([big (host-read-file "/proc/self/maps")])
      (check (> (string-length big) 4096))))

  (test "an absent process's file reads as #f, and a refused one raises a protection error"
    (check-equal? #f (host-read-file "/proc/999999999/stat"))
    (check-raises i/o-file-protection-error? (host-read-file "/proc/1/io"))))

(test "an absent file reads as #f, and any failure but a refusal raises an error naming the path"
  (check-equal? #f (host-read-file (in-folder "missing")))
  (check-raises i/o-filename-error? (host-read-file folder))
  (check-raises assertion-violation? (host-read-file 'path)))

;; ENODATA is 61 on Linux and 96 on macOS.
(test "the errno mapping: a process gone, a missing file and a device with no value are absent; a refusal is denied; the rest are errors"
  (for-each (lambda (errno) (check-equal? (errno-kind absent) (host-errno-kind errno)))
    (list 2 3 5 22 (if linux? 61 96)))
  (check-equal? (errno-kind denied) (host-errno-kind 13))
  (for-each (lambda (errno) (check-equal? (errno-kind error) (host-errno-kind errno))) '(1 21 20 24)))

(test "a link's target is read, and a missing link is #f"
  (let ([link (in-folder "target-link")])
    (check-equal? 0 (system (format "ln -s some/target ~a" link)))
    (check-equal? "some/target" (host-read-link link))
    (delete-file link))
  (when linux?
    (check-equal? (number->string (get-process-id)) (host-read-link "/proc/self")))
  (check-equal? #f (host-read-link (in-folder "missing"))))

(define c-mkfifo (foreign-procedure "mkfifo" (string int) int))
(define c-getuid (foreign-procedure "getuid" () unsigned-32))

(define-record-type system-layout
  (fields stat-size stat-offsets lstat-entry constants sockaddr-in internals paths opening creating))

;; From each system's headers: struct stat's size and the offsets of its
;; links, mode, uid, gid, size, blocks, modified, modified-nanoseconds,
;; device and inode fields; then af-inet, sock-stream, sol-socket,
;; so-reuseaddr, shut-rdwr, eintr, msg-nosignal and so-nosigpipe; then
;; sockaddr_in's size and its length, family, family size, port and
;; address; then what the library uses itself: struct passwd's size and
;; name offset, struct group's, whether strerror_r returns the message,
;; _SC_CLK_TCK, _SC_PAGESIZE and _SC_NPROCESSORS_ONLN, and struct statvfs's
;; size and the offsets of its f_frsize, f_blocks, f_bfree, f_bavail,
;; f_files and f_ffree; then the name realpath is bound by, struct passwd's
;; home offset, struct timespec's size and offsets, AT_FDCWD,
;; AT_SYMLINK_NOFOLLOW, UTIME_OMIT, F_FULLFSYNC, ENOTSUP, ENOTDIR, EISDIR,
;; EXDEV and ENOTEMPTY; then the names stat and fstat are bound by,
;; O_NONBLOCK, O_NOCTTY, F_GETFL, F_SETFL, ENXIO, ENODEV and EOPNOTSUPP;
;; then O_WRONLY, O_CREAT, O_EXCL and EEXIST.
(define layouts
  (let ([linux-constants '(2 1 1 2 2 4 #x4000 #f)]
        [linux-sockaddr-in '(16 #f 0 2 2 4)]
        [linux-internals '(48 0 32 0 #t 2 30 84 112 (8 16 24 32 40 48))]
        [macos-stat-offsets '(6 4 16 20 96 104 48 56 0 8)]
        [macos-constants '(2 1 #xffff 4 2 4 #x80000 #x1022)]
        [macos-sockaddr-in '(16 0 1 1 2 4)]
        [macos-internals '(72 0 32 0 #f 3 29 58 64 (8 16 20 24 28 32))]
        [linux-paths '("realpath" 32 (16 0 8) -100 #x100 #x3ffffffe #f 95 20 21 18 39)]
        [macos-paths '("realpath$DARWIN_EXTSN" 48 (16 0 8) -2 #x20 -2 51 45 20 21 18 66)]
        [linux-opening '("stat" "fstat" #x800 #x100 3 4 6 19 95)]
        [macos-opening '(4 #x20000 3 4 6 19 102)]
        [linux-creating '(1 #x40 #x80 17)]
        [macos-creating '(1 #x200 #x800 17)])
    `([ta6le . ,(make-system-layout 144 '(16 24 28 32 48 64 88 96 0 8) "lstat" linux-constants linux-sockaddr-in
                  linux-internals linux-paths linux-opening linux-creating)]
      [tarm64le . ,(make-system-layout 128 '(20 16 24 28 48 64 88 96 0 8) "lstat" linux-constants linux-sockaddr-in
                     linux-internals linux-paths linux-opening linux-creating)]
      [ta6osx . ,(make-system-layout 144 macos-stat-offsets "lstat$INODE64" macos-constants macos-sockaddr-in
                   macos-internals macos-paths `("stat$INODE64" "fstat$INODE64" ,@macos-opening) macos-creating)]
      [tarm64osx . ,(make-system-layout 144 macos-stat-offsets "lstat" macos-constants macos-sockaddr-in
                      macos-internals macos-paths `("stat" "fstat" ,@macos-opening) macos-creating)])))

(define generated-internals
  (let ()
    (include "build/host/layout.ss")
    (let ([v (make-ftype-pointer statvfs 0)])
      (list passwd-size passwd-name group-size group-name strerror-r-returns-message?
            sc-clk-tck sc-pagesize sc-nprocessors-onln (ftype-sizeof statvfs)
            (map ftype-pointer-address
                 (list (ftype-&ref statvfs (fragment-size) v) (ftype-&ref statvfs (blocks) v)
                       (ftype-&ref statvfs (blocks-free) v) (ftype-&ref statvfs (blocks-available) v)
                       (ftype-&ref statvfs (files) v) (ftype-&ref statvfs (files-free) v)))))))

(define generated-paths
  (let ()
    (include "build/host/layout.ss")
    (let ([t (make-ftype-pointer timespec 0)])
      (list realpath-entry passwd-home
            (list (ftype-sizeof timespec) (ftype-pointer-address (ftype-&ref timespec (seconds) t))
                  (ftype-pointer-address (ftype-&ref timespec (nanoseconds) t)))
            at-fdcwd at-symlink-nofollow utime-omit f-fullfsync enotsup enotdir eisdir exdev enotempty))))

(define generated-opening
  (let ()
    (include "build/host/layout.ss")
    (list stat-entry fstat-entry o-nonblock o-noctty f-getfl f-setfl enxio enodev eopnotsupp)))

(define generated-creating
  (let ()
    (include "build/host/layout.ss")
    (list o-wronly o-creat o-excl eexist)))

(test "the generated numbers and layouts are the ones the system's headers give"
  (let ([layout (cond [(assq (machine-type) layouts) => cdr] [else #f])]
        [s (make-ftype-pointer stat 0)])
    (check layout)
    (when layout
      (check-equal? (system-layout-stat-size layout) (ftype-sizeof stat))
      (check-equal? (system-layout-stat-offsets layout)
        (map ftype-pointer-address
             (list (ftype-&ref stat (links) s) (ftype-&ref stat (mode) s) (ftype-&ref stat (uid) s)
                   (ftype-&ref stat (gid) s) (ftype-&ref stat (size) s) (ftype-&ref stat (blocks) s)
                   (ftype-&ref stat (modified) s) (ftype-&ref stat (modified-nanoseconds) s)
                   (ftype-&ref stat (device) s) (ftype-&ref stat (inode) s))))
      (check-equal? (system-layout-lstat-entry layout) lstat-entry)
      (check-equal? '(#o170000 #o040000 #o100000 #o120000) (list s-ifmt s-ifdir s-ifreg s-iflnk))
      (check-equal? (system-layout-constants layout)
        (list af-inet sock-stream sol-socket so-reuseaddr shut-rdwr eintr msg-nosignal so-nosigpipe))
      (check-equal? (system-layout-sockaddr-in layout)
        (list sockaddr-in-size sockaddr-in-length sockaddr-in-family sockaddr-in-family-size
              sockaddr-in-port sockaddr-in-addr))
      (check-equal? (system-layout-internals layout) generated-internals)
      (check-equal? (system-layout-paths layout) generated-paths)
      (check-equal? (system-layout-opening layout) generated-opening)
      (check-equal? (system-layout-creating layout) generated-creating))))

(test "a path's owner and mode are read through the generated layout, without following a link"
  (let ([file (in-folder "mode")] [link (in-folder "link")])
    (close-port (open-file-output-port file (file-options no-fail)))
    (chmod file #o640)
    (check-equal? (cons (c-getuid) (fxior s-ifreg #o640)) (host-path-owner-and-mode file))
    (check-equal? (cons (c-getuid) (fxior s-ifdir #o700))
      (begin (chmod folder #o700) (host-path-owner-and-mode folder)))
    (check-equal? 0 (system (format "ln -s ~a ~a" file link)))
    (check-equal? s-iflnk (fxand s-ifmt (cdr (host-path-owner-and-mode link))))
    (check-equal? #f (host-path-owner-and-mode (in-folder "missing")))
    (check (host-path-missing? (in-folder "missing")))
    (check (not (host-path-missing? file)))
    (check-raises assertion-violation? (host-path-owner-and-mode 'path))
    (delete-file link)
    (delete-file file)))

(define (real-folder folder) (car (words (command-output (format "cd ~a && pwd -P" folder)))))

(test "a real path follows every link, and a missing path has none"
  (let ([target (in-folder "real-target")] [link (in-folder "real-link")])
    (mkdir target)
    (check-equal? 0 (system (format "ln -s ~a ~a" target link)))
    (check-equal? (string-append (real-folder folder) "/real-target") (host-real-path link))
    (check-equal? (string-append (real-folder folder) "/real-target")
      (host-real-path (string-append link "/../real-target/.")))
    (check-equal? (real-folder "/tmp") (host-real-path "/tmp"))
    (check-equal? #f (host-real-path (in-folder "missing")))
    (check-raises assertion-violation? (host-real-path 'path))
    (delete-file link)
    (delete-directory target)))

(test "the user's home folder is found by id or by name, and an unknown name has none"
  (let ([home (host-user-home)])
    (check (string? home))
    (check (char=? #\/ (string-ref home 0)))
    (check (file-directory? home))
    (check-equal? home (host-user-home (host-user-name (c-getuid)))))
  (check-equal? #f (host-user-home "no-such-user-of-chez-host"))
  (check-raises assertion-violation? (host-user-home 1000))
  (check-raises assertion-violation? (host-user-home (string-append (host-user-name (c-getuid)) "\x0;evil"))))

(test "a path's modified time is set to the second, on a link itself, and a missing path gives its errno"
  (let ([file (in-folder "dated")] [link (in-folder "dated-link")])
    (close-port (open-file-output-port file (file-options no-fail)))
    (check-equal? 0 (system (format "ln -s ~a ~a" file link)))
    (check-equal? 0 (host-set-modified-time! file 1577836800))
    (check-equal? 1577836800 (time-second (file-modification-time file)))
    (check-equal? 0 (time-nanosecond (file-modification-time file)))
    (check-equal? 0 (host-set-modified-time! link 1262304000))
    (check-equal? 1262304000 (time-second (file-modification-time link #f)))
    (check-equal? 1577836800 (time-second (file-modification-time file)))
    (check-equal? 2 (host-set-modified-time! (in-folder "missing") 0))
    (check-raises assertion-violation? (host-set-modified-time! file 1.5))
    (delete-file link)
    (delete-file file)))

(define c-open (foreign-procedure "open" (string int) int))
(define c-close (foreign-procedure "close" (int) int))
(define c-pipe (foreign-procedure "pipe" (u8*) int))

(test "a file and a folder are flushed to the disk, and a pipe, which cannot be, gives its errno"
  (let ([port (open-file-output-port (in-folder "synced") (file-options no-fail))])
    (put-bytevector port (string->utf8 "kept"))
    (flush-output-port port)
    (check-equal? 0 (host-sync-file! (port-file-descriptor port)))
    (check-equal? 0 (host-sync-file-data! (port-file-descriptor port)))
    (close-port port)
    (delete-file (in-folder "synced")))
  (let ([fd (c-open folder 0)])
    (check (fx>= fd 0))
    (check-equal? 0 (host-sync-file! fd))
    (c-close fd))
  (let ([fds (make-bytevector 8)])
    (check-equal? 0 (c-pipe fds))
    (let ([errno (host-sync-file! (bytevector-s32-native-ref fds 0))])
      (check (and (fixnum? errno) (fx> errno 0))))
    (c-close (bytevector-s32-native-ref fds 0))
    (c-close (bytevector-s32-native-ref fds 4)))
  (check-raises assertion-violation? (host-sync-file! -1))
  (check-raises assertion-violation? (host-sync-file-data! 'fd)))

(define c-lstat (foreign-procedure lstat-entry (string uptr) int))

(define (path-device-and-inode path)
  (let ([status (foreign-alloc (ftype-sizeof stat))])
    (check-equal? 0 (c-lstat path status))
    (let* ([s (make-ftype-pointer stat status)]
           [found (cons (ftype-ref stat (device) s) (ftype-ref stat (inode) s))])
      (foreign-free status)
      found)))

(test "an open file's device and inode are Python's from os.fstat, and a path's from os.lstat"
  (let* ([file (in-folder "identity")]
         [hard (in-folder "identity-hard")]
         [other (in-folder "identity-other")]
         [link (in-folder "identity-link")]
         [script (in-folder "identity.py")]
         [paths (list file hard other link folder)])
    (for-each (lambda (path) (close-port (open-file-output-port path (file-options no-fail)))) (list file other))
    (check-equal? 0 (system (format "ln '~a' '~a' && ln -s '~a' '~a'" file hard other link)))
    (call-with-port (open-file-output-port script (file-options no-fail) (buffer-mode block) (native-transcoder))
      (lambda (p)
        (put-string p
          (string-append
            "import os, sys\n"
            "for path in sys.argv[1:]:\n"
            "    s = os.lstat(path)\n"
            "    fd = os.open(path, os.O_RDONLY)\n"
            "    f = os.fstat(fd)\n"
            "    os.close(fd)\n"
            "    print(s.st_dev, s.st_ino, f.st_dev, f.st_ino)\n"))))
    (let ([opened (map (lambda (path)
                         (let ([port (open-file-input-port path)])
                           (let ([found (host-file-device-and-inode (port-file-descriptor port))])
                             (close-port port)
                             found)))
                       paths)])
      (check-equal?
        (map string->number
             (words (command-output
                      (apply string-append "python3 " script (map (lambda (path) (format " '~a'" path)) paths)))))
        (apply append
          (map (lambda (path found) (let ([at (path-device-and-inode path)]) (list (car at) (cdr at) (car found) (cdr found))))
               paths opened)))
      (check-equal? (car opened) (cadr opened))
      (check (not (equal? (car opened) (caddr opened))))
      (check-equal? (caddr opened) (cadddr opened))
      (check (not (equal? (path-device-and-inode link) (cadddr opened)))))
    (let ([fd (c-open file 0)])
      (check (fx>= fd 0))
      (c-close fd)
      (check-equal? #f (host-file-device-and-inode fd)))
    (check-raises assertion-violation? (host-file-device-and-inode -1))
    (check-raises assertion-violation? (host-file-device-and-inode 'fd))
    (for-each delete-file (list file hard other link script))))

(test "an errno's message is the system's"
  (check-equal? "No such file or directory" (host-error-message 2))
  (check-raises assertion-violation? (host-error-message 'enoent)))

(test "a thread blocked reading a FIFO with no writer does not hold up a collection on another thread"
  (let ([fifo (in-folder "fifo")] [result (box 'waiting)])
    (check-equal? 0 (c-mkfifo fifo #o600))
    (let ([reader (fork-thread (lambda () (set-box! result (host-read-file fifo))))])
      (sleep (make-time 'time-duration 100000000 0))
      (collect)
      (check-equal? 'waiting (unbox result))
      (call-with-port (open-file-output-port fifo (file-options no-fail) (buffer-mode block) (native-transcoder))
        (lambda (p) (put-string p "written")))
      (thread-join reader)
      (check-equal? "written" (unbox result)))
    (delete-file fifo)))

(define c-socket (foreign-procedure "socket" (int int int) int))
(define c-bind (foreign-procedure "bind" (int u8* int) int))
(define c-read (foreign-procedure "read" (int u8* size_t) ssize_t))
(define c-write (foreign-procedure "write" (int u8* size_t) ssize_t))
(define c-linkat (foreign-procedure "linkat" (int string int string int) int))
(define c-rename (foreign-procedure "rename" (string string) int))
(define c-fcntl (foreign-procedure (__varargs_after 2) "fcntl" (int int int) int))
(define c-signal (foreign-procedure "signal" (int uptr) uptr))

(define macos? (not linux?))
(define o-wronly 1)
(define f-getfd 1)
(define fd-cloexec 1)
(define o-nonblock (if macos? 4 #o4000))
(define at-fdcwd (if macos? -2 -100))

(define (open-descriptors)
  (length (directory-list (if linux? "/proc/self/fd" "/dev/fd"))))

(define (write-file! path text)
  (call-with-port (open-file-output-port path (file-options no-fail))
    (lambda (p) (put-bytevector p (string->utf8 text)))))

(define (symlink! target link) (check-equal? 0 (system (format "ln -s '~a' '~a'" target link))))

;; macOS's sockaddr_un starts with its length, then a one-byte family;
;; Linux's with a two-byte family. AF_UNIX and SOCK_STREAM are 1 on both.
(define (bound-socket path)
  (let* ([name (string->utf8 path)] [n (bytevector-length name)] [address (make-bytevector (+ n 3) 0)]
         [fd (c-socket 1 1 0)])
    (if macos?
        (begin (bytevector-u8-set! address 0 (+ n 3)) (bytevector-u8-set! address 1 1))
        (bytevector-u16-native-set! address 0 1))
    (bytevector-copy! name 0 address 2 n)
    (check-equal? 0 (c-bind fd address (bytevector-length address)))
    fd))

(define (bytevector-slice bv n)
  (let ([slice (make-bytevector n)])
    (bytevector-copy! bv 0 slice 0 n)
    slice))

(define (opened-bytes path)
  (let ([port (host-open-regular-file path)])
    (and port (call-with-port port get-bytevector-all))))

(define (refusal thunk)
  (guard (c [(i/o-file-does-not-exist-error? c) 'does-not-exist]
            [(i/o-file-protection-error? c) 'protection]
            [(i/o-filename-error? c) 'filename])
    (thunk)
    'none))

(define plain (in-folder "plain"))
(define empty (in-folder "empty"))
(define fifo (in-folder "open-fifo"))
(define socket-path (in-folder "socket"))
(define unreadable (in-folder "unreadable"))
(define links
  (map (lambda (name target) (cons (in-folder name) target))
       '("to-plain" "to-folder" "to-fifo" "to-null" "to-zero" "dangling" "loop-a" "loop-b")
       (list plain folder fifo "/dev/null" "/dev/zero" (in-folder "missing") (in-folder "loop-b") (in-folder "loop-a"))))
(define root? (eqv? 0 (c-getuid)))

(write-file! plain "plain\n")
(write-file! empty "")
(write-file! unreadable "secret\n")
(chmod unreadable #o000)
(check-equal? 0 (c-mkfifo fifo #o600))
(for-each (lambda (l) (symlink! (cdr l) (car l))) links)
(define socket-fd (bound-socket socket-path))

(test "a regular file opens as a blocking port on its bytes"
  (let ([port (host-open-regular-file plain)])
    (check (and (binary-port? port) (input-port? port)))
    (check-equal? #f (port-nonblocking? port))
    (check-equal? fd-cloexec (fxand fd-cloexec (c-fcntl (port-file-descriptor port) f-getfd 0)))
    (check-equal? 6 (port-length port))
    (check-equal? (string->utf8 "plain\n") (get-bytevector-all port))
    (close-port port))
  (let ([port (host-open-regular-file empty)])
    (check-equal? 0 (port-length port))
    (check (eof-object? (get-bytevector-all port)))
    (close-port port))
  (check-raises assertion-violation? (host-open-regular-file 'path)))

(test "a folder gives #f"
  (check-equal? #f (host-open-regular-file folder)))

(test "a link is judged by its target"
  (check-equal? (string->utf8 "plain\n") (opened-bytes (in-folder "to-plain")))
  (for-each (lambda (name) (check-equal? #f (host-open-regular-file (in-folder name))))
    '("to-folder" "to-fifo" "to-null" "to-zero"))
  (check-equal? 'does-not-exist (refusal (lambda () (host-open-regular-file (in-folder "dangling")))))
  (check-equal? 'filename (refusal (lambda () (host-open-regular-file (in-folder "loop-a"))))))

(define (fifo-ends)
  (let* ([reader (c-open fifo o-nonblock)] [writer (c-open fifo (fxior o-wronly o-nonblock))])
    (check (fx>= reader 0))
    (check (fx>= writer 0))
    (values reader writer)))

;; Only Linux shows that a process waits in its open of a FIFO.
(define (waiting-in-open? pid)
  (equal? "wait_for_partner" (host-read-file (format "/proc/~a/wchan" pid))))

;; #t, or what the process waited in when it did not wait in the open
;; within 30 s, as on a kernel that names the wait otherwise.
(define (waited-in-open pid)
  (let ([deadline (add-duration (current-time) (make-time 'time-duration 0 30))])
    (let wait ()
      (cond
        [(waiting-in-open? pid) #t]
        [(time<? deadline (current-time)) (host-read-file (format "/proc/~a/wchan" pid))]
        [else (wait)]))))

(test "a FIFO gives #f at once, with or without a writer"
  (check-equal? #f (host-open-regular-file fifo))
  (let-values ([(reader writer) (fifo-ends)])
    (check-equal? 4 (c-write writer (string->utf8 "kept") 4))
    (check-equal? #f (host-open-regular-file fifo))
    (let ([buffer (make-bytevector 16)])
      (check-equal? 4 (c-read reader buffer 16))
      (check-equal? "kept" (utf8->string (bytevector-slice buffer 4))))
    (c-close writer)
    (c-close reader))
  (when linux?
    (let-values ([(to from errors pid)
                  (open-process-ports (format "exec printf kept > '~a'" fifo) (buffer-mode block) (native-transcoder))])
      (check-equal? #t (waited-in-open pid))
      (check-equal? #f (host-open-regular-file fifo))
      (check (waiting-in-open? pid))
      (let ([port (open-fd-input-port (c-open fifo o-nonblock))])
        (set-port-nonblocking! port #f)
        (check-equal? (string->utf8 "kept") (get-bytevector-all port))
        (close-port port))
      (for-each close-port (list to from errors)))))

(test "a socket gives #f"
  (check-equal? #f (host-open-regular-file socket-path)))

(define block-device
  (let ([found (words (command-output "find /dev -maxdepth 1 -type b 2>/dev/null"))])
    (and (pair? found) (car found))))

(test "a device gives #f"
  (for-each (lambda (device) (check-equal? #f (host-open-regular-file device)))
    (if block-device
        (list "/dev/null" "/dev/zero" "/dev/tty" block-device)
        (list "/dev/null" "/dev/zero" "/dev/tty"))))

(test "a missing file raises a does-not-exist error naming the path"
  (check-equal? (list (in-folder "missing") "No such file or directory")
    (guard (c [(i/o-file-does-not-exist-error? c) (condition-irritants c)])
      (host-open-regular-file (in-folder "missing")))))

(unless root?
  (test "an unreadable file raises a protection error"
    (check-equal? (list unreadable (host-error-message 13))
      (guard (c [(i/o-file-protection-error? c) (condition-irritants c)])
        (host-open-regular-file unreadable)))))

(test "a path swapped between kinds never waits"
  (let ([target (in-folder "swapped")] [staging (in-folder "swapping")] [stop (box #f)]
        [sources (vector plain fifo plain socket-path plain (in-folder "to-zero"))]
        [before (open-descriptors)])
    (check-equal? 0 (c-linkat at-fdcwd plain at-fdcwd target 0))
    ;; rename does nothing when both names are links to one file, so each
    ;; source differs from the one before, the first from plain. Plain comes
    ;; before each other kind, so a call whose stat finds plain opens it.
    (let ([swapper (fork-thread
                     (lambda ()
                       (let loop ([i 1])
                         (unless (unbox stop)
                           (c-linkat at-fdcwd (vector-ref sources (mod i (vector-length sources))) at-fdcwd staging 0)
                           (c-rename staging target)
                           (loop (+ i 1))))))])
      (let loop ([i 0] [ports 0] [refusals 0] [others 0])
        (if (= i 20000)
            (begin
              (set-box! stop #t)
              (thread-join swapper)
              (check (> ports 0))
              (check (> refusals 0))
              (check-equal? 0 others)
              (check-equal? before (open-descriptors)))
            (let* ([port (host-open-regular-file target)]
                   [bytes (and port (call-with-port port (lambda (port) (get-bytevector-n port 16))))])
              (loop (+ i 1) (if port (+ ports 1) ports) (if port refusals (+ refusals 1))
                (if (and port (not (equal? bytes (string->utf8 "plain\n")))) (+ others 1) others))))))
    (delete-file target)))

(define sigio 29)
(define sig-ign 1)
(define f-setlease 1024)
(define f-wrlck 1)
(define eagain 11)

(when linux?
  (test "a file under another program's write lease raises at once with the system's message"
    ;; The lease's holder is sent SIGIO when the lease is broken, which
    ;; would end this process.
    (c-signal sigio sig-ign)
    (let ([leased (in-folder "leased")])
      (write-file! leased "leased\n")
      (let ([fd (c-open leased 0)])
        (check-equal? 0 (c-fcntl fd f-setlease f-wrlck))
        (check-equal? (list leased (host-error-message eagain))
          (guard (c [(and (i/o-filename-error? c) (not (i/o-file-does-not-exist-error? c))
                          (not (i/o-file-protection-error? c)))
                     (condition-irritants c)])
            (let ([port (host-open-regular-file leased)])
              (when port (close-port port))
              'opened)))
        (c-close fd))
      (delete-file leased))))

;; A device the user may not open is left out: Python opens it and is
;; refused, where the stat before the open answers #f.
(test "each kind's answer is Python's from os.open with O_NONBLOCK and os.fstat"
  (let ([script (in-folder "verdicts.py")]
        [paths (append (list plain empty folder fifo socket-path "/dev/null" "/dev/zero" "/dev/tty" (in-folder "missing"))
                       (map car links)
                       (if root? '() (list unreadable)))])
    (write-file! script
      (string-append
        "import errno, os, stat, sys\n"
        "for path in sys.argv[1:]:\n"
        "    try:\n"
        "        fd = os.open(path, os.O_RDONLY | os.O_NONBLOCK | os.O_NOCTTY)\n"
        "    except OSError as e:\n"
        "        print(errno.errorcode[e.errno])\n"
        "        continue\n"
        "    print('regular' if stat.S_ISREG(os.fstat(fd).st_mode) else 'other')\n"
        "    os.close(fd)\n"))
    (check-equal?
      (map (lambda (word)
             (cond
               [(member word '("ENXIO" "ENODEV" "EOPNOTSUPP" "ENOTSUP")) "other"]
               [(member word '("regular" "other" "ENOENT" "EACCES")) word]
               [else "error"]))
           (words (command-output
                    (apply string-append "python3 " script (map (lambda (path) (format " '~a'" path)) paths)))))
      (map (lambda (path)
             (guard (c [(i/o-file-does-not-exist-error? c) "ENOENT"]
                       [(i/o-file-protection-error? c) "EACCES"]
                       [(i/o-filename-error? c) "error"])
               (let ([port (host-open-regular-file path)])
                 (if port (begin (close-port port) "regular") "other"))))
           paths))
    (delete-file script)))

(define c-umask (foreign-procedure "umask" (int) int))

(define (with-umask mask thunk)
  (let ([old #f])
    (dynamic-wind (lambda () (set! old (c-umask mask))) thunk (lambda () (c-umask old)))))

(define (file-mode path) (fxand #o7777 (cdr (host-path-owner-and-mode path))))

(define (file-bytes path) (call-with-port (open-file-input-port path) get-bytevector-all))

(test "a new name is created with its mode, and the port writes it"
  (with-umask #o022
    (lambda ()
      (let* ([path (in-folder "new")] [port (host-open-new-file path #o640)])
        (check (and (binary-port? port) (output-port? port)))
        (check-equal? fd-cloexec (fxand fd-cloexec (c-fcntl (port-file-descriptor port) f-getfd 0)))
        (check-equal? #o640 (file-mode path))
        (put-bytevector port (string->utf8 "new\n"))
        (close-port port)
        (check-equal? (string->utf8 "new\n") (file-bytes path))
        (delete-file path))))
  (with-umask #o077
    (lambda ()
      (let* ([path (in-folder "masked")] [port (host-open-new-file path #o666)])
        (check-equal? #o600 (file-mode path))
        (close-port port)
        (delete-file path))))
  (let* ([path (in-folder "no-access")] [port (host-open-new-file path #o000)])
    (check-equal? #o000 (file-mode path))
    (put-bytevector port (string->utf8 "kept"))
    (close-port port)
    (chmod path #o600)
    (check-equal? (string->utf8 "kept") (file-bytes path))
    (delete-file path)))

(test "the buffer mode is the one asked for"
  (let* ([path (in-folder "unbuffered")] [port (host-open-new-file path #o600 (buffer-mode none))])
    (put-bytevector port (string->utf8 "at once"))
    (check-equal? (string->utf8 "at once") (file-bytes path))
    (close-port port)
    (delete-file path))
  (let* ([path (in-folder "buffered")] [port (host-open-new-file path #o600)])
    (put-bytevector port (string->utf8 "later"))
    (check (eof-object? (file-bytes path)))
    (flush-output-port port)
    (check-equal? (string->utf8 "later") (file-bytes path))
    (close-port port)
    (delete-file path)))

(test "a name already taken gives #f and changes nothing"
  (check-equal? #f (host-open-new-file plain #o600))
  (check-equal? #f (host-open-new-file folder #o600))
  (check-equal? #f (host-open-new-file (in-folder "to-plain") #o600))
  (check-equal? (string->utf8 "plain\n") (file-bytes plain))
  (check-equal? #f (host-open-new-file (in-folder "dangling") #o600))
  (check (host-path-missing? (in-folder "missing")))
  (check-equal? #f (host-open-new-file (in-folder "loop-a") #o600))
  (check-equal? #f (host-open-new-file socket-path #o600))
  (check-equal? #f (host-open-new-file "/dev/null" #o600))
  (let ([reader (c-open fifo o-nonblock)] [buffer (make-bytevector 16)])
    (check-equal? #f (host-open-new-file fifo #o600))
    (check-equal? 0 (c-read reader buffer 16))
    (c-close reader))
  (check-equal? #f (host-open-new-file fifo #o600)))

(test "a missing folder raises a does-not-exist error naming the path"
  (let ([path (in-folder "missing/new")])
    (check-equal? (list path (list path "No such file or directory"))
      (guard (c [(i/o-file-does-not-exist-error? c) (list (i/o-error-filename c) (condition-irritants c))])
        (host-open-new-file path #o600)))))

(unless root?
  (test "an unwritable folder raises a protection error"
    (let* ([locked (in-folder "locked")] [path (string-append locked "/new")])
      (mkdir locked #o555)
      (check-equal? (list path (host-error-message 13))
        (guard (c [(i/o-file-protection-error? c) (condition-irritants c)])
          (host-open-new-file path #o600)))
      (delete-directory locked))))

(test "a path through a file or a link loop raises a filename error"
  (check-equal? 'filename (refusal (lambda () (host-open-new-file (string-append plain "/new") #o600))))
  (check-equal? 'filename (refusal (lambda () (host-open-new-file (string-append (in-folder "loop-a") "/new") #o600)))))

(test "bad arguments raise before anything is created"
  (let ([path (in-folder "never")])
    (check-raises assertion-violation? (host-open-new-file 'path #o600))
    (check-raises assertion-violation? (host-open-new-file path #o10000))
    (check-raises assertion-violation? (host-open-new-file path -1))
    (check-raises assertion-violation? (host-open-new-file path "600"))
    (check-raises assertion-violation? (host-open-new-file path #o600 'fast))
    (check (host-path-missing? path))))

(test "a port opened or created is named by its path, so a failure on it names the file"
  (let ([made (in-folder "named-new")])
    (let ([port (host-open-new-file made #o600)])
      (check-equal? made (port-name port))
      (close-port port))
    (let ([port (host-open-regular-file made)])
      (check-equal? made (port-name port))
      (close-port port))
    (delete-file made)))

(test "a path with a NUL character raises an assertion, and nothing is created at the path before it"
  (let ([path (string-append (in-folder "made") "\x0;after")])
    (check-raises assertion-violation? (host-file-system-space path))
    (check-raises assertion-violation? (host-read-file path))
    (check-raises assertion-violation? (host-read-link path))
    (check-raises assertion-violation? (host-open-regular-file path))
    (check-raises assertion-violation? (host-open-new-file path #o600))
    (check-raises assertion-violation? (host-path-owner-and-mode path))
    (check-raises assertion-violation? (host-path-missing? path))
    (check-raises assertion-violation? (host-real-path path))
    (check-raises assertion-violation? (host-set-modified-time! path 0))
    (check (host-path-missing? (in-folder "made")))))

(when linux?
  (test "a create on a stalled file system lets other threads collect"
    (let ([mount (in-folder "stalled")])
      (mkdir mount)
      (let-values ([(to from errors pid)
                    (open-process-ports (format "exec python3 tests/stalled-mount.py '~a'" mount)
                      (buffer-mode line) (native-transcoder))])
        (check-equal? "mounted" (get-line from))
        (let* ([result (box 'waiting)]
               [creator (fork-thread
                          (lambda ()
                            (set-box! result
                              (with-interrupts-disabled (host-open-new-file (string-append mount "/new") #o600)))))])
          (check-equal? "creating" (get-line from))
          (collect-rendezvous)
          (check-equal? 'waiting (unbox result))
          (put-string to "release\n")
          (flush-output-port to)
          (check-equal? "released" (get-line from))
          (thread-join creator)
          (check (output-port? (unbox result)))
          (when (port? (unbox result)) (close-port (unbox result))))
        ;; Right after the close a plain unmount can find the mount still
        ;; busy, which would leave the daemon serving and this test waiting
        ;; for it to exit.
        (check-equal? 0 (system (format "fusermount3 -u -z '~a'" mount)))
        (get-string-all from)
        (for-each close-port (list to from errors)))
      (delete-directory mount))))

(define (make-creating-cases root)
  (mkdir root)
  (write-file! (string-append root "/taken") "taken\n")
  (mkdir (string-append root "/sub"))
  (symlink! (string-append root "/taken") (string-append root "/to-taken"))
  (symlink! (string-append root "/missing") (string-append root "/dangling"))
  (symlink! (string-append root "/loop-b") (string-append root "/loop-a"))
  (symlink! (string-append root "/loop-a") (string-append root "/loop-b"))
  (check-equal? 0 (c-mkfifo (string-append root "/fifo") #o600))
  (unless root? (mkdir (string-append root "/locked") #o555))
  (bound-socket (string-append root "/socket")))

(define creating-cases
  (append '("new" "taken" "sub" "to-taken" "dangling" "loop-a" "fifo" "socket" "missing/new" "taken/new" "loop-a/new")
          (if root? '() '("locked/new"))))

(test "each case's answer is Python's from os.open with O_CREAT and O_EXCL"
  (let* ([ours (in-folder "ours")] [theirs (in-folder "theirs")] [script (in-folder "create.py")]
         [sockets (list (make-creating-cases ours) (make-creating-cases theirs))]
         [paths (lambda (root) (append (map (lambda (name) (string-append root "/" name)) creating-cases) '("/dev/null")))])
    (write-file! script
      (string-append
        "import errno, os, sys\n"
        "for path in sys.argv[1:]:\n"
        "    try:\n"
        "        fd = os.open(path, os.O_WRONLY | os.O_CREAT | os.O_EXCL | os.O_CLOEXEC, 0o640)\n"
        "    except OSError as e:\n"
        "        print(errno.errorcode[e.errno])\n"
        "        continue\n"
        "    print('created-%o' % (os.fstat(fd).st_mode & 0o7777))\n"
        "    os.close(fd)\n"))
    (check-equal?
      (map (lambda (word)
             (cond
               [(string=? word "EEXIST") "taken"]
               [(or (member word '("ENOENT" "EACCES")) (and (> (string-length word) 8) (string=? "created-" (substring word 0 8)))) word]
               [else "error"]))
           (words (command-output
                    (apply string-append "python3 " script (map (lambda (path) (format " '~a'" path)) (paths theirs))))))
      (map (lambda (path)
             (guard (c [(i/o-file-does-not-exist-error? c) "ENOENT"]
                       [(i/o-file-protection-error? c) "EACCES"]
                       [(i/o-filename-error? c) "error"])
               (let ([port (host-open-new-file path #o640)])
                 (if port
                     (begin (close-port port) (format "created-~o" (file-mode path)))
                     "taken"))))
           (paths ours)))
    (for-each c-close sockets)
    (delete-file script)
    (check-equal? 0 (system (format "rm -rf '~a' '~a'" ours theirs)))))

(c-close socket-fd)
(chmod unreadable #o600)
(for-each delete-file (append (list plain empty fifo socket-path unreadable) (map car links)))
(delete-directory folder)

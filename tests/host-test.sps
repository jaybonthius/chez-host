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
  (fields stat-size stat-offsets lstat-entry constants sockaddr-in internals paths))

;; From each system's headers: struct stat's size and the offsets of its
;; links, mode, uid, gid, size, blocks, modified and modified-nanoseconds
;; fields; then af-inet, sock-stream, sol-socket, so-reuseaddr, shut-rdwr,
;; eintr, msg-nosignal and so-nosigpipe; then sockaddr_in's size and its
;; length, family, family size, port and address; then what the library
;; uses itself: struct passwd's size and name offset, struct group's,
;; whether strerror_r returns the message, _SC_CLK_TCK, _SC_PAGESIZE and
;; _SC_NPROCESSORS_ONLN, and struct statvfs's size and the offsets of its
;; f_frsize, f_blocks, f_bfree, f_bavail, f_files and f_ffree; then the
;; name realpath is bound by, struct passwd's home offset, struct
;; timespec's size and offsets, AT_FDCWD, AT_SYMLINK_NOFOLLOW, UTIME_OMIT,
;; F_FULLFSYNC, ENOTSUP, ENOTDIR, EISDIR, EXDEV and ENOTEMPTY.
(define layouts
  (let ([linux-constants '(2 1 1 2 2 4 #x4000 #f)]
        [linux-sockaddr-in '(16 #f 0 2 2 4)]
        [linux-internals '(48 0 32 0 #t 2 30 84 112 (8 16 24 32 40 48))]
        [macos-stat-offsets '(6 4 16 20 96 104 48 56)]
        [macos-constants '(2 1 #xffff 4 2 4 #x80000 #x1022)]
        [macos-sockaddr-in '(16 0 1 1 2 4)]
        [macos-internals '(72 0 32 0 #f 3 29 58 64 (8 16 20 24 28 32))]
        [linux-paths '("realpath" 32 (16 0 8) -100 #x100 #x3ffffffe #f 95 20 21 18 39)]
        [macos-paths '("realpath$DARWIN_EXTSN" 48 (16 0 8) -2 #x20 -2 51 45 20 21 18 66)])
    `([ta6le . ,(make-system-layout 144 '(16 24 28 32 48 64 88 96) "lstat" linux-constants linux-sockaddr-in
                  linux-internals linux-paths)]
      [tarm64le . ,(make-system-layout 128 '(20 16 24 28 48 64 88 96) "lstat" linux-constants linux-sockaddr-in
                     linux-internals linux-paths)]
      [ta6osx . ,(make-system-layout 144 macos-stat-offsets "lstat$INODE64" macos-constants macos-sockaddr-in
                   macos-internals macos-paths)]
      [tarm64osx . ,(make-system-layout 144 macos-stat-offsets "lstat" macos-constants macos-sockaddr-in
                      macos-internals macos-paths)])))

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
                   (ftype-&ref stat (modified) s) (ftype-&ref stat (modified-nanoseconds) s))))
      (check-equal? (system-layout-lstat-entry layout) lstat-entry)
      (check-equal? '(#o170000 #o040000 #o100000 #o120000) (list s-ifmt s-ifdir s-ifreg s-iflnk))
      (check-equal? (system-layout-constants layout)
        (list af-inet sock-stream sol-socket so-reuseaddr shut-rdwr eintr msg-nosignal so-nosigpipe))
      (check-equal? (system-layout-sockaddr-in layout)
        (list sockaddr-in-size sockaddr-in-length sockaddr-in-family sockaddr-in-family-size
              sockaddr-in-port sockaddr-in-addr))
      (check-equal? (system-layout-internals layout) generated-internals)
      (check-equal? (system-layout-paths layout) generated-paths))))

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
  (check-raises assertion-violation? (host-user-home 1000)))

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

(delete-directory folder)

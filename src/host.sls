(library (host)
  (export
    ;; The system's constants
    host-clock-ticks host-page-size host-cpu-count host-name

    ;; Accounts
    host-user-name host-group-name host-user-home

    ;; File systems
    host-file-system-space file-system-space? file-system-space-total file-system-space-free
    file-system-space-available file-system-space-files file-system-space-files-free

    ;; Kernel files
    host-read-file host-read-link host-errno-kind errno-kind

    ;; Paths
    host-open-regular-file host-open-new-file host-path-owner-and-mode host-file-device-and-inode host-path-missing? host-real-path host-set-modified-time!

    ;; Durability
    host-sync-file! host-sync-file-data!

    ;; Errors
    host-error-message enotdir eisdir exdev enotempty

    ;; The system's numbers and layouts
    stat lstat-entry s-ifmt s-ifdir s-ifreg s-iflnk
    af-inet sock-stream sol-socket so-reuseaddr so-nosigpipe msg-nosignal shut-rdwr eintr
    sockaddr-in-size sockaddr-in-length sockaddr-in-family sockaddr-in-family-size sockaddr-in-port
    sockaddr-in-addr)
  (import (chezscheme))

  (include "build/host/layout.ss")

  (define c-sysconf
    (begin
      (load-shared-object #f)
      (foreign-procedure "sysconf" (int) long)))
  (define c-gethostname (foreign-procedure "gethostname" (uptr size_t) int))
  (define c-strerror-r
    (if strerror-r-returns-message?
        (foreign-procedure "strerror_r" (int uptr size_t) uptr)
        (let ([strerror-r (foreign-procedure "strerror_r" (int uptr size_t) int)])
          (lambda (errno buffer size)
            (strerror-r errno buffer size)
            buffer))))
  (define c-memcpy (foreign-procedure "memcpy" (u8* uptr size_t) uptr))
  ;; Each call can wait, on a network directory, a dead network mount or a
  ;; device a kernel file reads from, so it lets other threads collect
  ;; meanwhile and takes only integers and foreign memory.
  (define c-open (foreign-procedure __collect_safe __errno "open" (uptr int) int))
  (define c-close (foreign-procedure __collect_safe "close" (int) int))
  (define c-read (foreign-procedure __collect_safe __errno "read" (int uptr size_t) ssize_t))
  (define c-readlink (foreign-procedure __collect_safe __errno "readlink" (uptr uptr size_t) ssize_t))
  (define c-statvfs (foreign-procedure __collect_safe __errno "statvfs" (uptr uptr) int))
  (define c-getpwuid-r (foreign-procedure __collect_safe "getpwuid_r" (unsigned-32 uptr uptr size_t uptr) int))
  (define c-getpwnam-r (foreign-procedure __collect_safe "getpwnam_r" (uptr uptr uptr size_t uptr) int))
  (define c-getgrgid-r (foreign-procedure __collect_safe "getgrgid_r" (unsigned-32 uptr uptr size_t uptr) int))
  (define c-getuid (foreign-procedure "getuid" () unsigned-32))
  (define c-free (foreign-procedure "free" (uptr) void))

  (define c-stat (foreign-procedure __collect_safe __errno stat-entry (uptr uptr) int))
  (define c-fstat (foreign-procedure __collect_safe __errno fstat-entry (int uptr) int))
  (define c-lstat (foreign-procedure __collect_safe __errno lstat-entry (uptr uptr) int))
  (define c-realpath (foreign-procedure __collect_safe realpath-entry (uptr uptr) uptr))
  (define c-utimensat (foreign-procedure __collect_safe __errno "utimensat" (int uptr uptr int) int))
  (define c-fsync (foreign-procedure __collect_safe __errno "fsync" (int) int))
  (define c-fdatasync (foreign-procedure __collect_safe __errno "fdatasync" (int) int))
  (define c-fcntl (foreign-procedure __collect_safe __errno (__varargs_after 2) "fcntl" (int int) int))
  (define c-fcntl-int (foreign-procedure __collect_safe __errno (__varargs_after 2) "fcntl" (int int int) int))
  (define c-open-new (foreign-procedure __collect_safe __errno (__varargs_after 2) "open" (uptr int int) int))

  (define read-only-cloexec (fxior o-rdonly o-cloexec))
  ;; A FIFO or device swapped in after the stat opens without waiting for a
  ;; writer, and a terminal does not become the controlling one.
  (define read-only-nonblocking (fxior o-rdonly o-nonblock o-noctty o-cloexec))
  (define write-only-new (fxior o-wronly o-creat o-excl o-cloexec))
  (define chunk-size 4096)

  (define clock-ticks (c-sysconf sc-clk-tck))
  (define page-size (c-sysconf sc-pagesize))

  (define (host-clock-ticks) clock-ticks)
  (define (host-page-size) page-size)
  (define (host-cpu-count) (c-sysconf sc-nprocessors-onln))

  ;; C reads and writes bytevectors that never move, which the collector
  ;; frees: memory freed by a winder would be freed twice, since a guard
  ;; with no clause for a condition raised inside the body re-enters it to
  ;; raise again, and the winder runs again on the way out.
  (define (call-with-foreign size proc)
    (let ([bv (make-immobile-bytevector size 0)])
      (call-with-values (lambda () (proc (object->reference-address bv)))
        (lambda results
          (keep-live bv)
          (apply values results)))))

  (define (foreign->bytevector p n)
    (let ([bv (make-bytevector n)])
      (unless (fx= n 0) (c-memcpy bv p n))
      bv))

  (define (c-string->string p)
    (let loop ([n 0])
      (if (fx= (foreign-ref 'unsigned-8 p n) 0)
          (utf8->string (foreign->bytevector p n))
          (loop (fx+ n 1)))))

  (define (call-with-c-string s proc)
    (let* ([bv (string->utf8 s)] [n (bytevector-length bv)])
      (call-with-foreign (fx+ n 1)
        (lambda (p)
          (do ([i 0 (fx+ i 1)]) ((fx= i n))
            (foreign-set! 'unsigned-8 p i (bytevector-u8-ref bv i)))
          (foreign-set! 'unsigned-8 p n 0)
          (proc p)))))

  (define (host-name)
    (call-with-foreign 256
      (lambda (p)
        (foreign-set! 'unsigned-8 p 255 0)
        (c-gethostname p 255)
        (c-string->string p))))

  ;; getpwuid and getgrgid return one static entry that two threads would
  ;; share.
  (define (entry-text lookup key entry-size text-offset)
    (call-with-foreign entry-size
      (lambda (entry)
        (call-with-foreign (foreign-sizeof 'uptr)
          (lambda (found)
            (let retry ([size 1024])
              (let-values ([(errno name)
                            (call-with-foreign size
                              (lambda (buffer)
                                (let ([errno (lookup key entry buffer size found)])
                                  (values errno
                                          (and (fx= errno 0) (not (fx= (foreign-ref 'uptr found 0) 0))
                                               (c-string->string (foreign-ref 'uptr entry text-offset)))))))])
                (if (fx= errno erange) (retry (fx* size 2)) name))))))))

  (define (check-id who id)
    (unless (and (integer? id) (exact? id) (<= 0 id #xFFFFFFFF))
      (assertion-violation who "not a user or group id" id)))

  (define (host-user-name uid)
    (check-id 'host-user-name uid)
    (entry-text c-getpwuid-r uid passwd-size passwd-name))

  (define (host-group-name gid)
    (check-id 'host-group-name gid)
    (entry-text c-getgrgid-r gid group-size group-name))

  (define host-user-home
    (case-lambda
      [() (entry-text c-getpwuid-r (c-getuid) passwd-size passwd-home)]
      [(name)
       (unless (and (string? name) (not (holds-nul? name))) (assertion-violation 'host-user-home "not a user name" name))
       (call-with-c-string name (lambda (p) (entry-text c-getpwnam-r p passwd-size passwd-home)))]))

  (define (host-error-message errno)
    (unless (fixnum? errno) (assertion-violation 'host-error-message "not an errno" errno))
    (call-with-foreign 256 (lambda (buffer) (c-string->string (c-strerror-r errno buffer 256)))))

  ;; Worded as Chez's own file procedures word a failure, so a user reads
  ;; one form whichever raised it.
  (define (raise-path-error who path errno)
    (raise (condition (cond
                        [(fx= errno enoent) (make-i/o-file-does-not-exist-error path)]
                        [(fx= errno eacces) (make-i/o-file-protection-error path)]
                        [else (make-i/o-filename-error path)])
                      (make-who-condition who) (make-format-condition)
                      (make-message-condition "failed for ~a: ~(~a~)")
                      (make-irritants-condition (list path (host-error-message errno))))))

  (define-record-type file-system-space
    (sealed #t)
    (fields total free available files files-free))

  ;; C reads a string to its first NUL, so it would act on a shorter one.
  (define (holds-nul? s)
    (let ([n (string-length s)])
      (let loop ([i 0])
        (and (fx< i n) (or (char=? (string-ref s i) #\nul) (loop (fx+ i 1)))))))

  (define (check-path who path)
    (unless (string? path) (assertion-violation who "not a string" path))
    (when (holds-nul? path) (assertion-violation who "a path with a NUL character" path)))

  (define (host-file-system-space path)
    (check-path 'host-file-system-space path)
    (call-with-c-string path
      (lambda (p)
        (call-with-foreign (ftype-sizeof statvfs)
          (lambda (buffer)
            (let-values ([(result errno) (c-statvfs p buffer)])
              (unless (fx= result 0) (raise-path-error 'host-file-system-space path errno)))
            (let* ([s (make-ftype-pointer statvfs buffer)] [unit (ftype-ref statvfs (fragment-size) s)])
              (make-file-system-space
                (* unit (ftype-ref statvfs (blocks) s))
                (* unit (ftype-ref statvfs (blocks-free) s))
                (* unit (ftype-ref statvfs (blocks-available) s))
                (ftype-ref statvfs (files) s)
                (ftype-ref statvfs (files-free) s))))))))

  (define-enumeration errno-kind (absent denied error) errno-kinds)

  ;; A process gone gives ESRCH, and a device file with no value now gives
  ;; EIO, ENODATA or EINVAL; none of them is a fault of the reader.
  (define (host-errno-kind errno)
    (unless (fixnum? errno) (assertion-violation 'host-errno-kind "not an errno" errno))
    (cond
      [(memv errno (list enoent esrch eio einval enodata)) (errno-kind absent)]
      [(fx= errno eacces) (errno-kind denied)]
      [else (errno-kind error)]))

  (define (failed who path errno)
    (if (eq? (host-errno-kind errno) (errno-kind absent))
        #f
        (raise-path-error who path errno)))

  (define (read-to-end fd buffer)
    (let-values ([(out take) (open-bytevector-output-port)])
      (let loop ()
        (let-values ([(n errno) (c-read fd buffer chunk-size)])
          (cond
            [(fx> n 0) (put-bytevector out (foreign->bytevector buffer n)) (loop)]
            [(fx= n 0) (values (utf8->string (take)) 0)]
            [(fx= errno eintr) (loop)]
            [else (values #f errno)])))))

  (define (host-read-file path)
    (check-path 'host-read-file path)
    (call-with-c-string path
      (lambda (p)
        (let-values ([(text errno) (with-interrupts-disabled (read-file p))])
          (or text (failed 'host-read-file path errno))))))

  ;; A raise from a timer that landed between the open and a winder would
  ;; leave the descriptor open, so interrupts are held to the close.
  (define (read-file p)
    (let-values ([(fd errno) (retrying (lambda () (c-open p read-only-cloexec)))])
      (if (fx>= fd 0)
          (let-values ([(text errno) (call-with-foreign chunk-size (lambda (buffer) (read-to-end fd buffer)))])
            (c-close fd)
            (values text errno))
          (values #f errno))))

  (define (host-read-link path)
    (check-path 'host-read-link path)
    (call-with-c-string path
      (lambda (p)
        (let loop ([size 256])
          (let-values ([(n errno text)
                        (call-with-foreign size
                          (lambda (buffer)
                            (let-values ([(n errno) (c-readlink p buffer size)])
                              (values n errno
                                      (and (fx>= n 0) (fx< n size) (utf8->string (foreign->bytevector buffer n)))))))])
            (cond
              [text text]
              [(fx= n size) (loop (fx* size 2))]
              [else (failed 'host-read-link path errno)]))))))

  ;; A FUSE daemon that honours an interrupt answers the call with EINTR.
  (define (retrying call)
    (let retry ()
      (let-values ([(result errno) (call)])
        (if (and (fx< result 0) (fx= errno eintr))
            (retry)
            (values result errno)))))

  (define (regular-status? status)
    (fx= (fxand s-ifmt (ftype-ref stat (mode) (make-ftype-pointer stat status))) s-ifreg))

  ;; Only a socket or a device, which the path became since its stat, gives
  ;; these to this open.
  (define special-file-errnos (list enxio enodev eopnotsupp))

  ;; The stat keeps a FIFO or device from being opened at all, which would
  ;; release a writer waiting on the FIFO or run the device's driver; the
  ;; fstat refuses one swapped in after it.
  (define (host-open-regular-file path)
    (check-path 'host-open-regular-file path)
    (call-with-c-string path
      (lambda (p)
        (call-with-foreign (ftype-sizeof stat)
          (lambda (status)
            (let-values ([(result errno) (retrying (lambda () (c-stat p status)))])
              (unless (fx= result 0) (raise-path-error 'host-open-regular-file path errno)))
            (and (regular-status? status) (open-regular p path status)))))))

  ;; A raise from a timer that landed after the open would leave the
  ;; descriptor open, and a winder cannot close it once, since the raise can
  ;; land in the winder as well. Interrupts are held for a few steps of
  ;; Scheme only: a thread waiting in a call is beyond them anyway.
  (define (open-regular p path status)
    (let-values ([(port errno) (with-interrupts-disabled (open-descriptor p status))])
      (cond
        [errno (raise-path-error 'host-open-regular-file path errno)]
        [port (named port path)]
        [else #f])))

  ;; Chez names a port over a descriptor fd N, so a failed read or write
  ;; would name no file.
  (define (named port path)
    (set-port-name! port path)
    port)

  (define (open-descriptor p status)
    (let-values ([(fd errno) (retrying (lambda () (c-open p read-only-nonblocking)))])
      (cond
        [(fx>= fd 0) (descriptor-port fd status)]
        [(memv errno special-file-errnos) (values #f #f)]
        [else (values #f errno)])))

  ;; A port over a descriptor left non-blocking is a non-blocking port,
  ;; whose read may return no bytes before the end.
  (define (descriptor-port fd status)
    (define (closed errno)
      (c-close fd)
      (values #f errno))
    (let-values ([(result errno) (retrying (lambda () (c-fstat fd status)))])
      (cond
        [(not (fx= result 0)) (closed errno)]
        [(not (regular-status? status)) (closed #f)]
        [else
         (let-values ([(flags errno) (c-fcntl fd f-getfl)])
           (if (fx< flags 0)
               (closed errno)
               (let-values ([(result errno) (c-fcntl-int fd f-setfl (fxand flags (fxnot o-nonblock)))])
                 (if (fx= result 0)
                     (values (open-fd-input-port fd (buffer-mode block)) #f)
                     (closed errno)))))])))

  ;; With O_EXCL the open makes the file or fails, a link at the name
  ;; included, so no check of its kind follows. A raise from a timer between
  ;; the open and the port would leave the descriptor open.
  (define host-open-new-file
    (case-lambda
      [(path mode) (host-open-new-file path mode (buffer-mode block))]
      [(path mode b-mode)
       (check-path 'host-open-new-file path)
       (unless (and (fixnum? mode) (fx<= 0 mode #o7777))
         (assertion-violation 'host-open-new-file "not a file mode" mode))
       ;; open-fd-output-port would refuse it only once the file was made.
       (unless (buffer-mode? b-mode)
         (assertion-violation 'host-open-new-file "not a buffer mode" b-mode))
       (call-with-c-string path
         (lambda (p)
           (let-values ([(port errno)
                         (with-interrupts-disabled
                           (let-values ([(fd errno) (retrying (lambda () (c-open-new p write-only-new mode)))])
                             (if (fx>= fd 0)
                                 (values (open-fd-output-port fd b-mode) #f)
                                 (values #f errno))))])
             (cond
               [port (named port path)]
               [(fx= errno eexist) #f]
               [else (raise-path-error 'host-open-new-file path errno)]))))]))

  ;; A symbolic link is read as itself, so a folder that is a link to
  ;; another user's is not taken for the user's own.
  (define (path-status who path)
    (check-path who path)
    (call-with-c-string path
      (lambda (p)
        (call-with-foreign (ftype-sizeof stat)
          (lambda (buffer)
            (let-values ([(result errno) (c-lstat p buffer)])
              (if (fx= result 0)
                  (let ([s (make-ftype-pointer stat buffer)])
                    (values (cons (ftype-ref stat (uid) s) (ftype-ref stat (mode) s)) 0))
                  (values #f errno))))))))

  (define (host-path-owner-and-mode path)
    (let-values ([(found errno) (path-status 'host-path-owner-and-mode path)])
      found))

  (define (host-file-device-and-inode fd)
    (check-descriptor 'host-file-device-and-inode fd)
    (call-with-foreign (ftype-sizeof stat)
      (lambda (status)
        (let-values ([(result errno) (retrying (lambda () (c-fstat fd status)))])
          (and (fx= result 0)
               (let ([s (make-ftype-pointer stat status)])
                 (cons (ftype-ref stat (device) s) (ftype-ref stat (inode) s))))))))

  ;; Any other failure, such as a passing network error, leaves the path
  ;; taken to exist.
  (define (host-path-missing? path)
    (let-values ([(found errno) (path-status 'host-path-missing? path)])
      (fx= errno enoent)))

  (define (host-real-path path)
    (check-path 'host-real-path path)
    (call-with-c-string path
      (lambda (p)
        (let ([resolved (c-realpath p 0)])
          (and (not (eqv? resolved 0))
               (let ([text (c-string->string resolved)])
                 (c-free resolved)
                 text))))))

  ;; Of the path itself, as host-path-owner-and-mode reads it; the access
  ;; time is left as it is.
  (define (host-set-modified-time! path seconds)
    (check-path 'host-set-modified-time! path)
    (unless (and (integer? seconds) (exact? seconds))
      (assertion-violation 'host-set-modified-time! "not an exact integer" seconds))
    (call-with-c-string path
      (lambda (p)
        (call-with-foreign (fx* 2 (ftype-sizeof timespec))
          (lambda (times)
            (let ([access (make-ftype-pointer timespec times)]
                  [modified (make-ftype-pointer timespec (+ times (ftype-sizeof timespec)))])
              (ftype-set! timespec (seconds) access 0)
              (ftype-set! timespec (nanoseconds) access utime-omit)
              (ftype-set! timespec (seconds) modified seconds)
              (ftype-set! timespec (nanoseconds) modified 0))
            (let-values ([(result errno) (c-utimensat at-fdcwd p times at-symlink-nofollow)])
              (if (fx= result 0) 0 errno)))))))

  (define (check-descriptor who fd)
    (unless (and (fixnum? fd) (fx>= fd 0)) (assertion-violation who "not a file descriptor" fd)))

  (define (call-until-done call fd)
    (let retry ()
      (let-values ([(result errno) (call fd)])
        (cond
          [(fx= result 0) 0]
          [(fx= errno eintr) (retry)]
          [else errno]))))

  ;; A file system that cannot flush the drive, such as SMB, refuses
  ;; F_FULLFSYNC but still takes fsync.
  (define (full-sync fd)
    (let ([errno (call-until-done (lambda (fd) (c-fcntl fd f-fullfsync)) fd)])
      (if (fx= errno enotsup) (call-until-done c-fsync fd) errno)))

  (define (host-sync-file! fd)
    (check-descriptor 'host-sync-file! fd)
    (if f-fullfsync (full-sync fd) (call-until-done c-fsync fd)))

  ;; Where the drive's cache is flushed only by F_FULLFSYNC, nothing
  ;; cheaper flushes the data alone.
  (define (host-sync-file-data! fd)
    (check-descriptor 'host-sync-file-data! fd)
    (if f-fullfsync (full-sync fd) (call-until-done c-fdatasync fd)))

  (record-writer (record-type-descriptor file-system-space)
    (lambda (s p wr)
      (fprintf p "#<file-system-space ~a of ~a bytes available>"
        (file-system-space-available s) (file-system-space-total s)))))

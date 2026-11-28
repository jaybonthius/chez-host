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

(define (cpu-lines)
  (filter (lambda (line) (and (> (string-length line) 3) (string=? (substring line 0 3) "cpu")
                              (char-numeric? (string-ref line 3))))
          (let loop ([lines '()] [p (open-input-file "/proc/stat")])
            (let ([line (get-line p)])
              (if (eof-object? line) (begin (close-port p) lines) (loop (cons line lines) p))))))

(test "the clock rate, page size and processor count are the system's"
  (check-equal? 100 (host-clock-ticks))
  (check-equal? 4096 (host-page-size))
  (check-equal? (length (cpu-lines)) (host-cpu-count)))

(test "the host name is the kernel's"
  (check-equal? (car (words (command-output "cat /proc/sys/kernel/hostname"))) (host-name)))

(test "an account name is found by id, and an unknown id has none"
  (let ([uid (string->number (car (words (command-output "id -u"))))]
        [gid (string->number (car (words (command-output "id -g"))))])
    (check-equal? (car (words (command-output "id -un"))) (host-user-name uid))
    (check-equal? (car (words (command-output "id -gn"))) (host-group-name gid))
    (check-equal? #f (host-user-name 4294967294))
    (check-equal? #f (host-group-name 4294967294))
    (check-raises assertion-violation? (host-user-name -1))
    (check-raises assertion-violation? (host-user-name "jay"))))

(test "a file system's space is what stat -f reports, and its sizes are ordered"
  (let ([space (host-file-system-space "/")]
        [stat (map string->number (words (command-output "stat -f -c '%b %S %c %d' /")))])
    (check (>= (file-system-space-total space) (file-system-space-free space) (file-system-space-available space)))
    (check-equal? (* (car stat) (cadr stat)) (file-system-space-total space))
    (check-equal? (caddr stat) (file-system-space-files space))
    (check (<= (file-system-space-files-free space) (file-system-space-files space)))))

(test "a missing path's space raises a does-not-exist error naming the path"
  (check-raises i/o-file-does-not-exist-error? (host-file-system-space (in-folder "missing")))
  (check-equal? (list (in-folder "missing"))
    (guard (c [(i/o-filename-error? c) (list (i/o-error-filename c))])
      (host-file-system-space (in-folder "missing")))))

(test "a kernel file is read to its end, though its length is 0"
  (let ([text (host-read-file "/proc/self/stat")])
    (check (string? text))
    (check-equal? (number->string (get-process-id)) (car (words text))))
  (let ([big (host-read-file "/proc/self/maps")])
    (check (> (string-length big) 4096))))

(test "an absent file reads as #f, a refused one raises a protection error, and any other failure an error naming the path"
  (check-equal? #f (host-read-file (in-folder "missing")))
  (check-equal? #f (host-read-file "/proc/999999999/stat"))
  (check-raises i/o-file-protection-error? (host-read-file "/proc/1/io"))
  (check-raises i/o-filename-error? (host-read-file folder))
  (check-raises assertion-violation? (host-read-file 'path)))

(test "the errno mapping: a process gone, a missing file and a device with no value are absent; a refusal is denied; the rest are errors"
  (for-each (lambda (errno) (check-equal? (errno-kind absent) (host-errno-kind errno))) '(2 3 5 22 61))
  (check-equal? (errno-kind denied) (host-errno-kind 13))
  (for-each (lambda (errno) (check-equal? (errno-kind error) (host-errno-kind errno))) '(1 21 20 24)))

(test "a link's target is read, and a missing link is #f"
  (check-equal? (number->string (get-process-id)) (host-read-link "/proc/self"))
  (check-equal? #f (host-read-link (in-folder "missing"))))

(define c-mkfifo (foreign-procedure "mkfifo" (string int) int))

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

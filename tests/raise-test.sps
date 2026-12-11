(import (chezscheme) (test) (host))

;; Tuna's kernel delivers a quit as a continuable raise from a timer, which
;; lands wherever the timer finds the code. A guard with no clause for it,
;; inside one that has one, re-raises by re-entering the raise's dynamic
;; extent, so a winder inside runs twice.
(define armed #f)

(timer-interrupt-handler
  (lambda ()
    (when armed
      (set! armed #f)
      (raise-continuable 'quit))))

(define (raised-during k thunk)
  (guard (c [(symbol? c) #t])
    (guard (c [(string? c) #f])
      (set! armed #t)
      (set-timer (+ 1 (mod (* k 7919) 997)))
      (thunk)
      (set! armed #f)
      #f)))

(test "a raise that lands inside a call and is re-raised by a guard leaves the memory the call used whole"
  (let ([folder (or (getenv "TMPDIR") "/tmp")])
    (do ([k 0 (+ k 1)]) ((= k 2000))
      (raised-during k
        (lambda ()
          (do ([i 0 (+ i 1)]) ((= i 100))
            (host-real-path folder)
            (host-error-message 2)
            (host-user-name 0)))))
    (check (string? (host-real-path folder)))))

(define c-mkfifo (foreign-procedure "mkfifo" (string int) int))

(define (open-descriptors)
  (length (directory-list (if (file-directory? "/proc/self/fd") "/proc/self/fd" "/dev/fd"))))

(test "a raise that lands inside a read and is re-raised by a guard leaves no descriptor open"
  (let* ([folder (format "~a/chez-host-read-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))]
         [plain (string-append folder "/plain")]
         [wrong 0])
    (mkdir folder)
    (call-with-port (open-file-output-port plain) (lambda (p) (put-bytevector p (string->utf8 "plain\n"))))
    (collect (collect-maximum-generation))
    (let ([before (open-descriptors)])
      (do ([k 0 (+ k 1)]) ((= k 2000))
        (raised-during k
          (lambda ()
            (do ([i 0 (+ i 1)]) ((= i 100))
              (unless (equal? "plain\n" (host-read-file plain)) (set! wrong (+ wrong 1)))))))
      (collect (collect-maximum-generation))
      (check-equal? before (open-descriptors)))
    (check-equal? 0 wrong)
    (delete-file plain)
    (delete-directory folder)))

;; A port the test drops when a raise lands between its open and its close
;; is closed by the collector, so the count is taken after a collection.
(test "a raise that lands inside an open and is re-raised by a guard leaves no descriptor open and closes none twice"
  (let* ([folder (format "~a/chez-host-raise-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))]
         [plain (string-append folder "/plain")]
         [fifo (string-append folder "/fifo")]
         [bytes (string->utf8 "plain\n")])
    (mkdir folder)
    (call-with-port (open-file-output-port plain) (lambda (p) (put-bytevector p bytes)))
    (check-equal? 0 (c-mkfifo fifo #o600))
    (let ([earlier (open-file-input-port plain)] [wrong 0])
      (collect (collect-maximum-generation))
      (let ([before (open-descriptors)])
        (do ([k 0 (+ k 1)]) ((= k 2000))
          (raised-during k
            (lambda ()
              (do ([i 0 (+ i 1)]) ((= i 100))
                (let ([port (host-open-regular-file plain)])
                  (unless (equal? bytes (get-bytevector-all port)) (set! wrong (+ wrong 1)))
                  (close-port port))
                (host-open-regular-file fifo)))))
        (collect (collect-maximum-generation))
        (check-equal? before (open-descriptors)))
      (check-equal? 0 wrong)
      (check-equal? bytes (get-bytevector-all earlier))
      (close-port earlier))
    (delete-file plain)
    (delete-file fifo)
    (delete-directory folder)))

(test "a raise that lands inside a create and is re-raised by a guard leaves no descriptor open"
  (let* ([folder (format "~a/chez-host-create-~a" (or (getenv "TMPDIR") "/tmp") (get-process-id))]
         [path (string-append folder "/new")])
    (mkdir folder)
    (collect (collect-maximum-generation))
    (let ([before (open-descriptors)])
      (do ([k 0 (+ k 1)]) ((= k 2000))
        (raised-during k
          (lambda ()
            (do ([i 0 (+ i 1)]) ((= i 100))
              (delete-file path)
              (close-port (host-open-new-file path #o600))))))
      (collect (collect-maximum-generation))
      (check-equal? before (open-descriptors)))
    (delete-file path)
    (delete-directory folder)))

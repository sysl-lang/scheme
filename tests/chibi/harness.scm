;; What chibi-scheme's tests/r7rs-tests.scm (vendored beside this file, with chibi's COPYING, from
;; github.com/ashinn/chibi-scheme at 84def8060785de272ad7dbd31b03c7aad959869b) needs from (chibi test):
;; test-begin, test-end, test, test-assert, test-values and test-error, counting passes and failures
;; and writing one line per failure. Inexact numbers compare approximately, as (chibi test) does.
;; `import` is accepted and ignored: everything the suite imports is already defined.

(define-syntax import (syntax-rules () ((_ . libs) #f)))

(define *pass* 0)
(define *fail* 0)
(define *section* "")

(define (test-begin . o) (if (pair? o) (set! *section* (car o))))
(define (test-end . o) #f)

(define (%approx=? a b)
  (cond ((and (number? a) (number? b) (inexact? a) (inexact? b))
         (or (= a b)
             (and (nan? a) (nan? b))
             (< (abs (- a b)) (* 1e-6 (max 1 (abs a) (abs b))))))
        ((and (pair? a) (pair? b))
         (and (%approx=? (car a) (car b)) (%approx=? (cdr a) (cdr b))))
        ((and (vector? a) (vector? b) (= (vector-length a) (vector-length b)))
         (%approx=? (vector->list a) (vector->list b)))
        (else (equal? a b))))

(define (%report ok name expected got)
  (if ok
      (set! *pass* (+ *pass* 1))
      (begin
        (set! *fail* (+ *fail* 1))
        (display "FAIL [") (display *section*) (display "] ")
        (write name) (display ": expected ") (write expected)
        (display " got ") (write got) (newline))))

(define (%run-test name expected thunk)
  (call/cc
   (lambda (k)
     (with-exception-handler
      (lambda (e)
        (%report #f name expected
                 (list 'raised (if (error-object? e) (error-object-message e) e)))
        (k #f))
      (lambda ()
        (let ((got (thunk)))
          (%report (%approx=? expected got) name expected got)))))))

(define-syntax test
  (syntax-rules ()
    ((_ name expected expr) (%run-test name expected (lambda () expr)))
    ((_ expected expr) (%run-test 'expr expected (lambda () expr)))))

(define-syntax test-assert
  (syntax-rules ()
    ((_ name expr) (test name #t (and expr #t)))
    ((_ expr) (test #t (and expr #t)))))

(define-syntax test-values
  (syntax-rules ()
    ((_ expected expr)
     (test (call-with-values (lambda () expected) list)
           (call-with-values (lambda () expr) list)))))

(define (%run-error name thunk)
  (%report (call/cc
            (lambda (k)
              (with-exception-handler
               (lambda (e) (k #t))
               (lambda () (thunk) #f))))
           name 'an-error 'no-error))

(define-syntax test-error
  (syntax-rules ()
    ((_ expr) (%run-error 'expr (lambda () expr)))))

(define (%summary)
  (display "passed ") (display *pass*)
  (display ", failed ") (display *fail*) (newline))

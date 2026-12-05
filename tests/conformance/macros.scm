;; syntax-rules at work: a while loop, a stream library, a pattern-matching let, and hygiene in both
;; directions.

(define-syntax while
  (syntax-rules ()
    ((_ cond body ...) (let loop () (when cond body ... (loop))))))

(define i 0)
(while (< i 5) (display i) (set! i (+ i 1)))
(newline)

;; The user's `loop` is not the macro's.
(define (loop) 'user-loop)
(define j 0)
(while (< j 1) (set! j (+ j 1)))
(display (loop)) (newline)

(define-syntax cons-stream
  (syntax-rules () ((_ a b) (cons a (delay b)))))
(define (stream-cdr s) (force (cdr s)))
(define (integers-from n) (cons-stream n (integers-from (+ n 1))))
(define (stream-filter p s)
  (if (p (car s))
      (cons-stream (car s) (stream-filter p (stream-cdr s)))
      (stream-filter p (stream-cdr s))))
(define (sieve s)
  (cons-stream (car s)
               (sieve (stream-filter (lambda (x) (not (= 0 (remainder x (car s))))) (stream-cdr s)))))
(define (stream-take s n) (if (= n 0) '() (cons (car s) (stream-take (stream-cdr s) (- n 1)))))
(display (stream-take (sieve (integers-from 2)) 15)) (newline)

(define-syntax my-let
  (syntax-rules ()
    ((_ ((name val) ...) body1 body2 ...) ((lambda (name ...) body1 body2 ...) val ...))
    ((_ tag ((name val) ...) body1 body2 ...)
     ((letrec ((tag (lambda (name ...) body1 body2 ...))) tag) val ...))))
(display (my-let fact ((n 10)) (if (= n 0) 1 (* n (fact (- n 1)))))) (newline)

(define-syntax for
  (syntax-rules (in from to)
    ((_ x in lst body ...) (for-each (lambda (x) body ...) lst))
    ((_ x from a to b body ...) (do ((x a (+ x 1))) ((> x b)) body ...))))
(for x in '(a b c) (display x))
(for k from 1 to 3 (display k))
(newline)

;; A macro whose temporary is called `tmp`, used on a variable called `tmp`.
(define-syntax swap!
  (syntax-rules () ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))
(define tmp 'first)
(define other 'second)
(swap! tmp other)
(display (list tmp other)) (newline)

;; `if` rebound at the use site does not change the macro's `if`.
(define-syntax unless2
  (syntax-rules () ((_ c e) (if c #f e))))
(display (let ((if (lambda args 'hijacked))) (unless2 #f 'ok))) (newline)

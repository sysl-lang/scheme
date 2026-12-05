;; Cycles the collector must reclaim: a million closures each stored in its own environment, a
;; million circular lists, a million letrec rings of mutually recursive procedures. After each, a
;; collection must bring the heap back to what it held before.

(define (live) (let ((l (%collect))) (+ (car l) (cadr l))))

(define base (live))

;; A closure in its own environment: (define (self) self) inside a body.
(define (make-self n)
  (define (self) (if (> n 0) self #f))
  self)

(let loop ((i 0))
  (if (< i 1000000)
      (begin (make-self i) (loop (+ i 1)))))
(display (<= (- (live) base) 100)) (newline)

;; A list closed on itself with set-cdr!.
(define (ring n)
  (let ((l (list n (+ n 1) (+ n 2))))
    (set-cdr! (cddr l) l)
    l))

(let loop ((i 0))
  (if (< i 1000000)
      (begin (ring i) (loop (+ i 1)))))
(display (<= (- (live) base) 100)) (newline)

;; A letrec of procedures that call each other.
(define (parity n)
  (letrec ((ev? (lambda (k) (if (= k 0) #t (od? (- k 1)))))
           (od? (lambda (k) (if (= k 0) #f (ev? (- k 1))))))
    (ev? n)))

(let loop ((i 0) (evens 0))
  (if (< i 1000000)
      (loop (+ i 1) (if (parity (remainder i 10)) (+ evens 1) evens))
      (begin (display evens) (newline))))
(display (<= (- (live) base) 100)) (newline)

;; A vector holding itself, and a record whose field holds the record.
(define-record-type node (make-node next) node? (next node-next set-node-next!))
(let loop ((i 0))
  (if (< i 100000)
      (let ((v (make-vector 1 #f)) (n (make-node #f)))
        (vector-set! v 0 v)
        (set-node-next! n n)
        (loop (+ i 1)))))
(display (<= (- (live) base) 100)) (newline)

;; A continuation captured and dropped a hundred thousand times.
(let loop ((i 0))
  (if (< i 100000)
      (begin (call/cc (lambda (k) k)) (loop (+ i 1)))))
(display (<= (- (live) base) 100)) (newline)

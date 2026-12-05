;; Re-entrant continuations: a generator over a tree, cooperative threads with a queue of
;; continuations, backtracking with amb, and dynamic-wind seeing every entry and exit.

;; A tree walked by a generator, one leaf per call.
(define (tree-walker tree)
  (define caller #f)
  (define (walk t)
    (cond ((null? t) 'skip)
          ((pair? t) (walk (car t)) (walk (cdr t)))
          (else (call/cc (lambda (resume)
                           (set! next (lambda () (resume #f)))
                           (caller t))))))
  (define next (lambda () (walk tree) (caller 'done)))
  (lambda () (call/cc (lambda (c) (set! caller c) (next)))))

(define (same-fringe? a b)
  (let ((ga (tree-walker a)) (gb (tree-walker b)))
    (let loop ()
      (let ((x (ga)) (y (gb)))
        (cond ((not (eqv? x y)) #f)
              ((eq? x 'done) #t)
              (else (loop)))))))

(display (same-fringe? '(1 (2 3) ((4)) 5) '((1 2) 3 (4 (5))))) (newline)
(display (same-fringe? '(1 2 3) '(1 2 4))) (newline)

;; Cooperative threads.
(define queue '())
(define (enqueue! k) (set! queue (append queue (list k))))
(define (dequeue!) (let ((k (car queue))) (set! queue (cdr queue)) k))
(define (yield) (call/cc (lambda (k) (enqueue! k) ((dequeue!) #f))))
(define (spawn thunk) (enqueue! (lambda (ignore) (thunk) (scheduler-exit #f))))
(define scheduler-exit #f)
(define (run-all)
  (call/cc (lambda (k) (set! scheduler-exit (lambda (v) (if (null? queue) (k 'finished) ((dequeue!) #f))))))
  (if (pair? queue) ((dequeue!) #f)))

(spawn (lambda () (do ((i 0 (+ i 1))) ((= i 3)) (display (list 'a i)) (yield))))
(spawn (lambda () (do ((i 0 (+ i 1))) ((= i 3)) (display (list 'b i)) (yield))))
(run-all)
(newline)

;; amb: the first Pythagorean triple with sides up to 20, found by backtracking.
(define fail-stack '())
(define (fail) (if (null? fail-stack) (error "no more choices") ((car fail-stack) #f)))
(define (amb-list choices)
  (call/cc
   (lambda (k)
     (for-each
      (lambda (c)
        (call/cc
         (lambda (retry)
           (set! fail-stack (cons retry fail-stack))
           (k c)))
        ;; Retried: this choice is spent.
        (set! fail-stack (cdr fail-stack)))
      choices)
     (fail))))
(define (range a b) (if (> a b) '() (cons a (range (+ a 1) b))))
(let* ((a (amb-list (range 1 20)))
       (b (amb-list (range a 20)))
       (c (amb-list (range b 20))))
  (if (not (= (* c c) (+ (* a a) (* b b)))) (fail))
  (display (list a b c)) (newline))

;; dynamic-wind across escapes and re-entries.
(define trace '())
(define (note x) (set! trace (cons x trace)))
(define reenter #f)
(define count 0)
(dynamic-wind
  (lambda () (note 'in))
  (lambda () (call/cc (lambda (k) (set! reenter k))) (note 'body))
  (lambda () (note 'out)))
(set! count (+ count 1))
(if (< count 3) (reenter #f))
(display (reverse trace)) (newline)

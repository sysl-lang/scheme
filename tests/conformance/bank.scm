;; Records, closures with state, exceptions with guard and error objects, parameters, string ports,
;; association lists, and numbers that outgrow a fixnum.

(define-record-type account
  (make-account owner balance)
  account?
  (owner account-owner)
  (balance account-balance set-account-balance!))

(define (withdraw! acct amount)
  (if (> amount (account-balance acct))
      (raise (list 'insufficient (account-owner acct) amount))
      (set-account-balance! acct (- (account-balance acct) amount))))

(define accounts (map (lambda (p) (make-account (car p) (cdr p))) '((ann . 100) (bob . 20))))

(define (try thunk)
  (guard (e ((and (pair? e) (eq? (car e) 'insufficient)) (list 'refused (cadr e)))
            ((error-object? e) (list 'error (error-object-message e) (error-object-irritants e))))
    (thunk)
    'ok))

(for-each (lambda (a) (display (try (lambda () (withdraw! a 50)))) (newline)) accounts)
(display (try (lambda () (withdraw! 'not-an-account 1)))) (newline)
(display (map account-balance accounts)) (newline)

(define (make-counter)
  (let ((n 0)) (lambda () (set! n (+ n 1)) n)))
(define c1 (make-counter))
(define c2 (make-counter))
(c1) (c1) (c2)
(display (list (c1) (c2))) (newline)

(define indent (make-parameter 0))
(define (show-tree t)
  (let ((o (open-output-string)))
    (let walk ((t t))
      (do ((i 0 (+ i 1))) ((= i (indent))) (write-char #\space o))
      (write (if (pair? t) (car t) t) o)
      (newline o)
      (if (pair? t)
          (parameterize ((indent (+ (indent) 2)))
            (for-each walk (cdr t)))))
    (get-output-string o)))
(display (show-tree '(root (a leaf1 leaf2) (b (c leaf3)))))

(define (compound principal rate years)
  (if (= years 0) principal (compound (* principal (+ 1 rate)) rate (- years 1))))
(display (compound 1000 1/20 3)) (newline)
(display (exact->inexact (compound 1000 1/20 3))) (newline)
(display (expt 3 50)) (newline)
(display (* 99999999999 99999999999 99999999999)) (newline)

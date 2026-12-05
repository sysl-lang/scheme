;; The eight queens, every solution counted and the first one drawn.

(define (ok? row dist placed)
  (or (null? placed)
      (and (not (= (car placed) (+ row dist)))
           (not (= (car placed) (- row dist)))
           (not (= (car placed) row))
           (ok? row (+ dist 1) (cdr placed)))))

(define (queens board-size)
  (let place ((k 0) (placed '()))
    (if (= k board-size)
        (list (reverse placed))
        (let try ((row 0) (found '()))
          (if (= row board-size)
              found
              (try (+ row 1)
                   (if (ok? row 1 placed)
                       (append found (place (+ k 1) (cons row placed)))
                       found)))))))

(define solutions (queens 8))
(display (length solutions)) (newline)
(for-each
 (lambda (row)
   (do ((c 0 (+ c 1))) ((= c 8))
     (display (if (= c row) "Q " ". ")))
   (newline))
 (car solutions))

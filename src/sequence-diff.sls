(library (sequence-diff)
  (export vector-diff default-work-limit
          hunk? hunk-old-start hunk-old-end hunk-new-start hunk-new-end)
  (import (chezscheme))

  (define-record-type hunk
    (sealed #t)
    (fields old-start old-end new-start new-end))

  (define default-work-limit 4000000)

  (define vector-diff
    (case-lambda
      [(old new) (vector-diff old new equal? default-work-limit)]
      [(old new same?) (vector-diff old new same? default-work-limit)]
      [(old new same? limit)
       (unless (vector? old) (assertion-violation 'vector-diff "not a vector" old))
       (unless (vector? new) (assertion-violation 'vector-diff "not a vector" new))
       (unless (procedure? same?) (assertion-violation 'vector-diff "not a procedure" same?))
       (unless (or (not limit) (and (fixnum? limit) (fx>= limit 0)))
         (assertion-violation 'vector-diff "not a work limit" limit))
       (diff old new same? limit)]))

  (define (diff a b same? limit)
    (let* ([n (vector-length a)]
           [m (vector-length b)]
           [prefix (let loop ([i 0])
                     (if (and (fx< i n) (fx< i m) (same? (vector-ref a i) (vector-ref b i))) (loop (fx+ i 1)) i))]
           [suffix (let loop ([k 0])
                     (if (and (fx< (fx+ prefix k) n) (fx< (fx+ prefix k) m)
                              (same? (vector-ref a (fx- n (fx+ k 1))) (vector-ref b (fx- m (fx+ k 1)))))
                         (loop (fx+ k 1))
                         k))]
           [a-end (fx- n suffix)]
           [b-end (fx- m suffix)])
      (cond
        [(and (fx= prefix a-end) (fx= prefix b-end)) '()]
        [(or (fx= prefix a-end) (fx= prefix b-end)) (list (make-hunk prefix a-end prefix b-end))]
        [(matching-pairs a b same? prefix a-end prefix b-end limit)
         => (lambda (kept)
              (hunks-between (cons (cons (fx- prefix 1) (fx- prefix 1))
                                   (append kept (list (cons a-end b-end))))))]
        [else (list (make-hunk prefix a-end prefix b-end))])))

  ;; Each gap between two kept pairs that are not next to each other on
  ;; both sides is a hunk.
  (define (hunks-between kept)
    (let loop ([kept kept] [hunks '()])
      (if (null? (cdr kept))
          (reverse hunks)
          (let ([i (caar kept)] [j (cdar kept)] [i2 (caadr kept)] [j2 (cdadr kept)])
            (loop (cdr kept)
                  (if (and (fx= i2 (fx+ i 1)) (fx= j2 (fx+ j 1)))
                      hunks
                      (cons (make-hunk (fx+ i 1) i2 (fx+ j 1) j2) hunks)))))))

  ;; The pairs (i . j) of a[a0, a1) and b[b0, b1) that a shortest edit
  ;; script keeps, in order (Myers 1986, "An O(ND) difference algorithm and
  ;; its variations"), or #f once more than limit steps have been taken.
  ;; The trace keeps each step's frontier, so memory grows with the square
  ;; of the number of edits, which the limit bounds.
  (define (matching-pairs a b same? a0 a1 b0 b1 limit)
    (let* ([n (fx- a1 a0)]
           [m (fx- b1 b0)]
           [most (fx+ n m)]
           [v (make-vector (fx+ (fx* 2 most) 3) 0)])
      (define (at k) (fx+ k most 1))
      (define (frontier d) (vector-copy v (at (fx- d)) (fx+ (fx* 2 d) 1)))
      (let step ([d 0] [trace '()] [work 0])
        (let diagonal ([k (fx- d)] [work work])
          (cond
            [(and limit (fx> work limit)) #f]
            [(fx> k d) (step (fx+ d 1) (cons (frontier d) trace) work)]
            [else
             (let* ([x0 (if (or (fx= k (fx- d))
                                (and (fx< k d) (fx< (vector-ref v (at (fx- k 1))) (vector-ref v (at (fx+ k 1))))))
                            (vector-ref v (at (fx+ k 1)))
                            (fx+ (vector-ref v (at (fx- k 1))) 1))]
                    [x (let slide ([x x0])
                         (let ([y (fx- x k)])
                           (if (and (fx< x n) (fx< y m) (same? (vector-ref a (fx+ a0 x)) (vector-ref b (fx+ b0 y))))
                               (slide (fx+ x 1))
                               x)))])
               (vector-set! v (at k) x)
               (if (and (fx>= x n) (fx>= (fx- x k) m))
                   (map (lambda (pair) (cons (fx+ a0 (car pair)) (fx+ b0 (cdr pair))))
                        (backtrack (cons (frontier d) trace) d n m))
                   (diagonal (fx+ k 2) (fx+ work 1 (fx- x x0)))))])))))

  ;; Walks the trace back from the ends to the pairs kept. The step into
  ;; (x, y) on diagonal k came down (an insertion) or across (a deletion)
  ;; from the previous frontier, then along the diagonal.
  (define (backtrack trace d x y)
    (define (diagonal-pairs x y stop-x kept)
      (if (fx> x stop-x)
          (diagonal-pairs (fx- x 1) (fx- y 1) stop-x (cons (cons (fx- x 1) (fx- y 1)) kept))
          kept))
    (let loop ([d d] [trace trace] [x x] [y y] [kept '()])
      (if (fx= d 0)
          (diagonal-pairs x y 0 kept)
          (let* ([previous (cadr trace)]
                 [ref (lambda (k) (vector-ref previous (fx+ k (fx- d 1))))]
                 [k (fx- x y)]
                 [from-k (if (or (fx= k (fx- d)) (and (fx< k d) (fx< (ref (fx- k 1)) (ref (fx+ k 1)))))
                             (fx+ k 1)
                             (fx- k 1))]
                 [from-x (ref from-k)]
                 [from-y (fx- from-x from-k)]
                 [start-x (if (fx= from-k (fx+ k 1)) from-x (fx+ from-x 1))])
            (loop (fx- d 1) (cdr trace) from-x from-y (diagonal-pairs x y start-x kept))))))

  (record-writer (record-type-descriptor hunk)
    (lambda (h p wr)
      (fprintf p "#<hunk ~a-~a ~a-~a>" (hunk-old-start h) (hunk-old-end h) (hunk-new-start h) (hunk-new-end h)))))

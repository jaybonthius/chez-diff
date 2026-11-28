(import (chezscheme) (test) (sequence-diff))

(define (hunk->list h) (list (hunk-old-start h) (hunk-old-end h) (hunk-new-start h) (hunk-new-end h)))

(define (diff-lists old new . more) (map hunk->list (apply vector-diff (list->vector old) (list->vector new) more)))

;; Applying the hunks last first leaves the earlier ones' indexes valid.
(define (apply-hunks old new hunks)
  (fold-left
    (lambda (result h)
      (append (list-head result (hunk-old-start h))
              (vector->list (vector-copy new (hunk-new-start h) (- (hunk-new-end h) (hunk-new-start h))))
              (list-tail result (hunk-old-end h))))
    (vector->list old)
    (reverse hunks)))

(define (cost hunks)
  (fold-left (lambda (sum h) (+ sum (- (hunk-old-end h) (hunk-old-start h)) (- (hunk-new-end h) (hunk-new-start h))))
             0 hunks))

(define (lcs-length a b)
  (let* ([n (vector-length a)] [m (vector-length b)] [t (make-vector (* (+ n 1) (+ m 1)) 0)])
    (define (at i j) (+ (* i (+ m 1)) j))
    (do ([i (- n 1) (- i 1)]) ((< i 0))
      (do ([j (- m 1) (- j 1)]) ((< j 0))
        (vector-set! t (at i j)
          (if (equal? (vector-ref a i) (vector-ref b j))
              (+ 1 (vector-ref t (at (+ i 1) (+ j 1))))
              (max (vector-ref t (at (+ i 1) j)) (vector-ref t (at i (+ j 1))))))))
    (vector-ref t (at 0 0))))

(define (ordered? hunks)
  (or (null? hunks) (null? (cdr hunks))
      (and (< (hunk-old-end (car hunks)) (hunk-old-start (cadr hunks)))
           (< (hunk-new-end (car hunks)) (hunk-new-start (cadr hunks)))
           (ordered? (cdr hunks)))))

(test "equal sequences have no hunk; an insertion, a deletion and a change each have one"
  (check-equal? '() (diff-lists '(a b c) '(a b c)))
  (check-equal? '() (diff-lists '() '()))
  (check-equal? '((1 1 1 2)) (diff-lists '(a c) '(a b c)))
  (check-equal? '((1 2 1 1)) (diff-lists '(a b c) '(a c)))
  (check-equal? '((1 2 1 2)) (diff-lists '(a b c) '(a x c)))
  (check-equal? '((0 0 0 2)) (diff-lists '() '(a b)))
  (check-equal? '((0 2 0 0)) (diff-lists '(a b) '())))

(test "two changes far apart are two hunks, and what lies between them is kept"
  (let* ([old (list->vector (map (lambda (i) (format "line ~a\n" i)) (iota 600)))]
         [new (vector-copy old)])
    (vector-set! new 5 "changed 5\n")
    (vector-set! new 500 "changed 500\n")
    (check-equal? '((5 6 5 6) (500 501 500 501)) (map hunk->list (vector-diff old new)))))

(test "an appended line is one insertion at the end"
  (check-equal? '((3 3 3 4)) (diff-lists '(a b c) '(a b c d))))

(test "the comparison is the one given"
  (check-equal? '() (diff-lists '("A" "b") '("a" "B") string-ci=?))
  (check-equal? '((0 2 0 2)) (diff-lists '("A" "b") '("a" "B") string=?)))

(test "past the work limit the hunks become one, from the first difference to the last"
  (check-equal? '((1 5 1 5)) (diff-lists '(a b x c d e) '(a y b c z e) equal? 0))
  (check-equal? '((1 1 1 2) (2 3 3 3) (4 5 4 5)) (diff-lists '(a b x c d e) '(a y b c z e) equal? #f))
  (check-equal? (diff-lists '(a b x c d e) '(a y b c z e) equal? #f) (diff-lists '(a b x c d e) '(a y b c z e))))

(define (random-vector n symbols)
  (let ([v (make-vector n)])
    (do ([i 0 (+ i 1)]) ((= i n) v)
      (vector-set! v i (vector-ref symbols (random (vector-length symbols)))))))

(test "on random sequences the hunks turn the old into the new, in order and apart, at the least cost"
  (random-seed 20261128)
  (do ([trial 0 (+ trial 1)]) ((= trial 400))
    (let* ([old (random-vector (random 30) '#(a b c d))]
           [new (random-vector (random 30) '#(a b c d))]
           [hunks (vector-diff old new)])
      (check-equal? (vector->list new) (apply-hunks old new hunks))
      (check (ordered? hunks))
      (check-equal? (- (+ (vector-length old) (vector-length new)) (* 2 (lcs-length old new))) (cost hunks)))))

(test "bad arguments raise assertion violations naming vector-diff"
  (check-raises assertion-violation? (vector-diff '(a) '#(a)))
  (check-raises assertion-violation? (vector-diff '#(a) "a"))
  (check-raises assertion-violation? (vector-diff '#(a) '#(a) 'equal?))
  (check-raises assertion-violation? (vector-diff '#(a) '#(a) equal? -1))
  (check-equal? 'vector-diff (guard (c [(who-condition? c) (condition-who c)]) (vector-diff 1 '#()))))

#lang racket

(require "utils.rkt")

(day 3)
(testing #f)

;; Part One
(printf "Part one: ~a\n"
        (for*/fold ([squares 0])
                   ([i (range rows)]
                    [j (range cols)])
          (if (equal? #\# (2d-ref chars i j))
              (+ squares
                 (for/fold ([squares 0])
                           ([l (range 1 (min (- rows i) (- cols j)))])
                   (if (and (equal? #\# (2d-ref chars (+ i l) j))
                            (equal? #\# (2d-ref chars i (+ j l)))
                            (equal? #\# (2d-ref chars (+ i l) (+ j l))))
                       (add1 squares) squares)))
              squares)))

;; Part Two
(printf "Part two: ~a\n"
        (for*/fold ([squares 0])
                   ([i (range rows)]
                    [j (range cols)])
          (if (equal? #\# (2d-ref chars i j))
              (+ squares
                 (for*/fold ([squares 0])
                            ([i^ (range i rows)]
                             [j^ (range (add1 j) cols)])
                   (if (and (equal? #\# (2d-ref chars i^ j^))
                            (equal? #\# (2d-ref chars (+ i (- j^ j)) (+ j (- i i^))))
                            (equal? #\# (2d-ref chars (+ i^ (- j^ j)) (+ j^ (- i i^)))))
                       (begin
                         (add1 squares)) squares)))
              squares)))

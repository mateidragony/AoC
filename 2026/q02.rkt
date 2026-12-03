#lang racket

(require "utils.rkt")

(day 2)
(testing #f)

;;Part One
(define colors (list #\r #\o #\y #\g #\b #\v))
(define dists (dict-set* '() #\r 1 #\o 2 #\y 3 #\g 4 #\b 5 #\v 6))

(define (travel instrs (cur #\r))
  (match instrs
    ('() 0)
    ((cons i instrs)
     (define diff (- (dict-ref dists i) (dict-ref dists cur)))
     (+ (cond
          ((zero? diff) (length dists))
          ((< diff 0) (- (length dists) (abs diff)))
          (else diff))
        (travel instrs i)))))

(printf "Part one: ~a\n" (travel (string->list (first lines))))

;; Part Two
(define (order-best cur)
  (for/list ([i (range (length colors))])
    (list-ref colors (modulo (- (index-of colors cur) i) (length colors)))))

(define (next-best instrs cur)
  (for/fold ([best #f])
            ([option (order-best cur)])
    (cond
      (best best)
      ((member option instrs) option)
      (else #f))))

(define (get-best instrs (cur #\r))
  (match instrs
    ('() '())
    (instrs
     (define best (next-best instrs cur))
     (cons best (get-best (remove best instrs) best)))))

(printf "Part two: ~a\n" (travel (get-best (string->list (first lines)))))

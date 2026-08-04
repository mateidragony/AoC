#lang racket

(require "utils.rkt")

(day 20)
(testing #f)

(struct ips (s e p) #:transparent)

(define (parse-input lines)
  (for/list ([line lines])
    (match-let (((list _ sstr estr) (regexp-match #rx"([0-9]+)-([0-9]+)" line)))
      (define s (string->number sstr))
      (define e (string->number estr))
      (ips s e (λ (n) (or (< n s) (> n e)))))))

(define sorted (sort (parse-input lines) (λ (a b) (< (ips-s a) (ips-s b)))))

;; Part One
(define (find-lowest ss [cur 0])
  (match ss
    ('() cur)
    ((cons (ips _ _ p) ss) #:when (p cur) (find-lowest ss cur))
    ((cons (ips _ e _) ss) (find-lowest ss (add1 e)))))

(printf "Part one: ~a\n" (find-lowest sorted))

;; Part Two
(define (count-blocked ss [biggest -1])
  (match ss
    ('() 0)
    ((cons (ips _ e _) ss) #:when (>= biggest e) (count-blocked ss biggest))
    ((cons (ips s e _) ss) #:when (< biggest s)  (+ (add1 (- e s)) (count-blocked ss e)))
    ((cons (ips _ e _) ss) #:when (< biggest e)  (+ (- e biggest) (count-blocked ss e)))))

(printf "Part two: ~a\n" (- 4294967296 (count-blocked sorted)))

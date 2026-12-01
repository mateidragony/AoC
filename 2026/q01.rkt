#lang racket

(require "utils.rkt")

(day 1)
(testing #f)

;; Part One
(define (get-freqs lines)
  (match lines
    ('() '())
    ((cons line lines)
     (define freqs (get-freqs lines))
     (dict-set freqs line (add1 (if (dict-has-key? freqs line) (dict-ref freqs line) 0))))))

(define (part-one freqs)
  (define-values (k1 v1) (dict-max-k/v freqs >))
  (define-values (k2 v2) (dict-max-k/v (dict-remove freqs k1) >))
  (define-values (k3 v3) (dict-max-k/v (dict-remove (dict-remove freqs k1) k2) >))
  (* (string->number k1) (string->number k2) (string->number k3)))

(printf "Part one: ~a\n" (part-one (get-freqs lines)))

;; Part Two
(define (part-two freqs)
  (define-values (k1 v1) (dict-max-k/v freqs <))
  (define-values (k2 v2) (dict-max-k/v (dict-remove freqs k1) <))
  (define-values (k3 v3) (dict-max-k/v (dict-remove (dict-remove freqs k1) k2) <))
  (* (string->number k1) (string->number k2) (string->number k3)))

(printf "Part two: ~a\n" (part-two (get-freqs lines)))

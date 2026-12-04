#lang racket

(require "utils.rkt")

(day 4)
(testing #f)

;; Part One
(define (try-instr line instr (instr-idx 0))
  (match line
    ('() #t)
    ((cons c line)
     (define i (list-ref instr instr-idx))
     (define next-idx (modulo (add1 instr-idx) (length instr))) 
     (cond
       ((equal? c #\?) (try-instr line instr next-idx))
       ((equal? i #\?) (try-instr line (list-set instr instr-idx c) next-idx))
       ((equal? c i) (try-instr line instr next-idx))
       (else #f)))))

(define (shortest-instr line (instr (list (first line))))
  (if (try-instr line instr)
      instr
      (shortest-instr line (take line (add1 (length instr))))))

(printf "Part one: ~a\n" (for/sum ([line lines])
                           (length (shortest-instr (string->list line)))))

;; Part Two
(printf "Part two: ~a\n" (length (shortest-instr (for/fold ([barcode '()]) ([line lines])
                                                   (append barcode (string->list line))))))

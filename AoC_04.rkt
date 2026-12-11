;;;AoC_04.rkt
;;;2025-12-04
;;;Mike Quigley
#lang racket

;;Equal or wildcard
(define (=?? a b)
  (or (eq? a b) (eq? #\? b)))

;;Is a sequence of length n possible for str?
(define (possible-sequence? str n)
  (define (check-char c i)
    (cond ((>= i (string-length str)) true)
          ((not (=?? c (string-ref str i))) false)
          (else (check-char c (+ i n)))))
  (define (iter i)
    (cond ((>= i (string-length str)) true)
          ((and (not (eq? (string-ref str i) #\?))
                (not (check-char (string-ref str i) (+ i n))))
           false)
          (else (iter (+ i 1)))))
  (iter 0))

;;Find length of shortest sequence
(define (shortest-sequence str)
  (define (iter i)
    (if (possible-sequence? str i) i
        (iter (+ i 1))))
  (iter 1))

(display "Part 1: ")
(foldl + 0
       (map shortest-sequence (file->lines "Input04.txt")))
(display "Part 2: ")
(shortest-sequence
 (foldl (λ (a b) (string-append b a)) ""
        (file->lines "Input04.txt")))
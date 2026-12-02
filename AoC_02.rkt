;;;AoC_02.rkt
;;;2025-12-02
;;;Mike Quigley
#lang racket
(define (waypoint->number w)
  (cond ((eq? w #\r) 0)
        ((eq? w #\o) 1)
        ((eq? w #\y) 2)
        ((eq? w #\g) 3)
        ((eq? w #\b) 4)
        ((eq? w #\v) 5)))

(define (dist current next)
  (if (> next current) (- next current)
      (+ (- next current) 6)))

(define (run str)
  (define (iter current acc lst)
    (if (null? lst) acc
        (iter (car lst) (+ acc (dist current (car lst))) (cdr lst))))
  (iter 0 0 (map waypoint->number (string->list str))))

(display "Part 1: ")
(run (string-trim (file->string "Input02.txt")))

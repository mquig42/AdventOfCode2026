;;;AoC_02.rkt
;;;2025-12-02
;;;Mike Quigley

;;;Solves both parts, but I think it can be done without sorting.
;;;Try to make something that runs in O(n) time
#lang racket
(define (waypoint->number w)
  (cond ((eq? w #\r) 6)
        ((eq? w #\o) 1)
        ((eq? w #\y) 2)
        ((eq? w #\g) 3)
        ((eq? w #\b) 4)
        ((eq? w #\v) 5)))

(define (dist current next)
  (if (> next current) (- next current)
      (+ (- next current) 6)))

(define (run lst)
  (define (iter current acc lst)
    (if (null? lst) acc
        (iter (car lst) (+ acc (dist current (car lst))) (cdr lst))))
  (iter 6 0 lst))

(define input
  (map waypoint->number
       (string->list (string-trim (file->string "Input02.txt")))))

(display "Part 1: ")
(run input)
(display "Part 2: ")
(run (sort input >))

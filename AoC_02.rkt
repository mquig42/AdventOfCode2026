;;;AoC_02.rkt
;;;2025-12-02
;;;Mike Quigley

;;;Solves both parts, but I think it can be done without sorting.
;;;Try to make something that runs in O(n) time
;;;Update: Made something that runs on O(n) time
#lang racket
(define (waypoint->number w)
  (cond ((eq? w #\r) 0)
        ((eq? w #\o) 1)
        ((eq? w #\y) 2)
        ((eq? w #\g) 3)
        ((eq? w #\b) 4)
        ((eq? w #\v) 5)))

;;Number of steps for a single movement
(define (dist current next)
  (if (> next current) (- next current)
      (+ (- next current) 6)))

;;Find total distance from running the program in lst
(define (run lst)
  (define (iter current acc lst)
    (if (null? lst) acc
        (iter (car lst) (+ acc (dist current (car lst))) (cdr lst))))
  (iter 0 0 lst))

;;Same frequency counter as yesterday, except it just returns the hashtable
;;instead of converting it to a list and sorting it
(define (frequency-count lst)
  (foldl (λ (n acc) (hash-set acc n (+ 1 (hash-ref acc n 0))))
         (make-immutable-hash)
         lst))

;;A sorted program would run in order RVBGYO
;;Zeros counts the number of colours at the end of that sequence that are not
;;contained in the program
;;Since moving to the same colour takes 6 steps, answer is 6 * sum of counts
;;minus one for each movement from one colour to the next as that would
;;be 5 steps instead of 6
(define (solve2 counts)
  (define (iter n zeros acc)
    (cond ((= n 6) (+ acc (* 6 (hash-ref counts 0)) zeros -5))
          ((and (zero? acc) (not (hash-has-key? counts n)))
           (iter (+ n 1) (+ zeros 1) acc))
          (else
           (iter (+ n 1) zeros (+ acc (* 6 (hash-ref counts n 0)))))))
  (iter 1 0 0))

(define input
  (map waypoint->number
       (string->list (string-trim (file->string "Input02.txt")))))

(display "Part 1: ")
(run input)
(display "Part 2: ")
(solve2 (frequency-count input))

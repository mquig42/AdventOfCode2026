;;;AoC_01.rkt
;;;2025-12-01
;;;Mike Quigley

;;;Our first challenge: find the 3 most common and 3 least common elements of
;;;a list. To start, use a hash table to do a frequency count.
#lang racket

;;Read input from file
;;Returns the contents of the input file as a list of numbers
(define (read-input filename)
  (map string->number (file->lines filename)))

;;Counts the number of times each element appears in lst
;;Returns a list of pairs, each consisting of an element and its count
;;sorted from most to least frequent
(define (frequency-count lst)
  (sort
   (hash->list
    (foldl (λ (n acc) (hash-set acc n (+ 1 (hash-ref acc n 0))))
           (make-immutable-hash)
           lst))
   (λ (a b) (> (cdr a) (cdr b)))))

(define counts (frequency-count (read-input "Input01.txt")))

(display "Part 1: ")
(foldl * 1 (map car (take counts 3)))
(display "Part 2: ")
(foldl * 1 (map car (take-right counts 3)))

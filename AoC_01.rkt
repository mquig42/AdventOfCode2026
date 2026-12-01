;;;AoC_01.rkt
;;;2025-12-01
;;;Mike Quigley

;;;Our first challenge: find the 3 most common and 3 least common elements of
;;;a list. To start, use a hash table to do a frequency count.
#lang racket
(define (read-input filename)
  (map string->number (file->lines filename)))

(define (frequency-count lst)
  (hash->list
   (foldl (λ (n acc) (hash-set acc n (+ 1 (hash-ref acc n 0))))
          (make-immutable-hash)
          lst)))

(take (sort (frequency-count (read-input "Input01.txt"))
            (λ (a b) (> (cdr a) (cdr b))))
      3)
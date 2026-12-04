;;;AoC_03.rkt
;;;2025-12-03
;;;Mike Quigley
#lang racket

;;Use pairs to represent row, column coordinates
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))

;;Read puzzle input as a set of coords
(define (read-input filename)
  (define (read-line row line)
    (define (iter i acc)
      (cond ((>= i (string-length line)) acc)
            ((eq? #\# (string-ref line i))
             (iter (+ 1 i) (set-add acc (make-coord row i))))
            (else (iter (+ 1 i) acc))))
    (iter 0 (set)))
  (define (iter n lines acc)
    (if (null? lines) acc
        (iter (+ n 1) (cdr lines) (set-union acc (read-line n (car lines))))))
  (iter 0 (file->lines filename) (set)))

;;Is the given coord the top-left corner of a square of size n?
(define (square? forest coord n)
  (and (set-member? forest (make-coord (row coord) (+ n (col coord))))
       (set-member? forest (make-coord (+ n (row coord)) (col coord)))
       (set-member? forest (make-coord (+ n (row coord)) (+ n (col coord))))))

;;How many squares is coord the top-left corner of?
(define (count-square forest coord)
  (length (filter (λ (n) (square? forest coord n)) (range 1 256))))

(define (count-all-squares forest)
  (foldl + 0
         (map (λ (x) (count-square forest x)) (set->list forest))))

(display "Part 1: ")
(count-all-squares (read-input "Input03.txt"))
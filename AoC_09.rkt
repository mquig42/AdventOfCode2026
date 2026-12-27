;;;AoC_09.rkt
;;;2025-12-26
;;;Mike Quigley
#lang racket

;;Coord stuff
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))

(define (read-input lines)
  (define (read-line line row col acc)
    (if (>= col (string-length line)) acc
        (read-line line row (+ 1 col)
                   (hash-set acc (make-coord row col) (string-ref line col)))))
  (define (read-lines lines row acc)
    (if (null? lines) acc
        (read-lines (cdr lines)
                    (+ 1 row)
                    (read-line (car lines) row 0 acc))))
  (read-lines lines 0 (hash)))

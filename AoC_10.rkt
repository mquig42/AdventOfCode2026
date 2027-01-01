;;;AoC_10.rkt
;;;2025-12-31
;;;Mike Quigley
#lang racket

;;Coord stuff
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))
;May want to redo this one
(define (neighbour coord direction)
  (cond ((eq? direction 'U)
         (make-coord (- (row coord) 1) (col coord)))
        ((eq? direction 'R)
         (make-coord (row coord) (+ (col coord) 1)))
        ((eq? direction 'D)
         (make-coord (+ (row coord) 1) (col coord)))
        ((eq? direction 'L)
         (make-coord (row coord) (- (col coord) 1)))))

;;Read input into a list of lists. Each sub-list represents a region,
;;and contains: the set of all paths, a list of robot starting positions,
;;and the set of shelters
(define (read-input lines)
  (define (iter lines row col paths robots shelters acc)
    (cond ((null? lines) (cons (list paths robots shelters) acc))
          ((string=? "" (car lines))
           (iter (cdr lines) 0 0 (set) null (set)
                 (cons (list paths robots shelters) acc)))
          ((= col (string-length (car lines)))
           (iter (cdr lines) (+ 1 row) 0 paths robots shelters acc))
          ((eq? (string-ref (car lines) col) #\@)
           (iter lines row (+ 1 col) (set-add paths (make-coord row col))
                 (cons (make-coord row col) robots) shelters acc))
          ((eq? (string-ref (car lines) col) #\.)
           (iter lines row (+ 1 col)
                 (set-add paths (make-coord row col)) robots shelters acc))
          ((eq? (string-ref (car lines) col) #\S)
           (iter lines row (+ 1 col) paths robots
                 (set-add shelters (make-coord row col)) acc))
          (else
           (iter lines row (+ 1 col) paths robots shelters acc))))
  (iter lines 0 0 (set) null (set) null))
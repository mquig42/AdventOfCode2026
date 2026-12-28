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
(define (neighbour coord direction)
  (cond ((eq? direction 'U)
         (make-coord (- (row coord) 1) (col coord)))
        ((eq? direction 'R)
         (make-coord (row coord) (+ (col coord) 1)))
        ((eq? direction 'D)
         (make-coord (+ (row coord) 1) (col coord)))
        ((eq? direction 'L)
         (make-coord (row coord) (- (col coord) 1)))))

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

;;Predicates for which connections (up, down, left, or right) each trace has
(define (up? trace)
  (or (eq? trace #\|) (eq? trace #\L) (eq? trace #\J)))
(define (!up? trace)
  (or (eq? trace #\#) (eq? trace #\-) (eq? trace #\F) (eq? trace #\7)))
(define (down? trace)
  (or (eq? trace #\|) (eq? trace #\7) (eq? trace #\F)))
(define (!down? trace)
  (or (eq? trace #\#) (eq? trace #\-) (eq? trace #\L) (eq? trace #\J)))
(define (left? trace)
  (or (eq? trace #\-) (eq? trace #\7) (eq? trace #\J)))
(define (!left? trace)
  (or (eq? trace #\#) (eq? trace #\|) (eq? trace #\F) (eq? trace #\L)))
(define (right? trace)
  (or (eq? trace #\-) (eq? trace #\F) (eq? trace #\L)))
(define (!right? trace)
  (or (eq? trace #\#) (eq? trace #\|) (eq? trace #\7) (eq? trace #\J)))

;Deduce the correct type of a damaged trace from its neighbours
;If trace is not damaged, return its value
;If type can't be determined, return #\.
(define (deduce board coord)
  (cond ((not (eq? (hash-ref board coord) #\.)) (hash-ref board coord))
        ((or
          (and (down? (hash-ref board (neighbour coord 'U) #\#))
               (up? (hash-ref board (neighbour coord 'D) #\#)))
          (and (!right? (hash-ref board (neighbour coord 'L) #\#))
               (!left? (hash-ref board (neighbour coord 'R) #\#))))
         #\|)
        ((or
          (and (left? (hash-ref board (neighbour coord 'R) #\#))
               (right? (hash-ref board (neighbour coord 'L) #\#)))
          (and (!up? (hash-ref board (neighbour coord 'D) #\#))
               (!down? (hash-ref board (neighbour coord 'U) #\#))))
         #\-)
        ((or
          (and (left? (hash-ref board (neighbour coord 'R) #\#))
               (up? (hash-ref board (neighbour coord 'D) #\#)))
          (and (!right? (hash-ref board (neighbour coord 'L) #\#))
               (!down? (hash-ref board (neighbour coord 'U) #\#))))
         #\F)
        ((or
          (and (right? (hash-ref board (neighbour coord 'L) #\#))
               (up? (hash-ref board (neighbour coord 'D) #\#)))
          (and (!down? (hash-ref board (neighbour coord 'U) #\#))
               (!left? (hash-ref board (neighbour coord 'R) #\#))))
         #\7)
        ((or
          (and (down? (hash-ref board (neighbour coord 'U) #\#))
               (left? (hash-ref board (neighbour coord 'R) #\#)))
          (and (!right? (hash-ref board (neighbour coord 'L) #\#))
               (!up? (hash-ref board (neighbour coord 'D) #\#))))
         #\L)
        ((or
          (and (down? (hash-ref board (neighbour coord 'U) #\#))
               (right? (hash-ref board (neighbour coord 'L) #\#)))
          (and (!up? (hash-ref board (neighbour coord 'D) #\#))
               (!left? (hash-ref board (neighbour coord 'R) #\#))))
         #\J)
        (else #\.)))
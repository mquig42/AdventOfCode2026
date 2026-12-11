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

;;Returns true if coord a is the top-left and b the top-right corners of a
;;square, which can be rotated clockwise  by angle a, 0 <= a < 90
(define (diagonal-square? forest a b)
  (let ((rd (- (row b) (row a)))
        (cd (- (col b) (col a))))
    (cond ((or (< rd 0) (<= cd 0))
           false)
          ((not (set-member? forest (make-coord (+ (row b) cd)
                                                (- (col b) rd))))
           false)
          ((not (set-member? forest (make-coord (+ (row a) cd)
                                                (- (col a) rd))))
           false)
          (else true))))

;;Iterate through every pair of coords and count the number where
;;diagonal-square? is true
(define (count-diagonal-squares forest)
  (let ((fl (set->list forest)))
    (define (iter-i lst acc)
      (define (iter-j a lst acc)
        (cond ((null? lst) acc)
              ((diagonal-square? forest a (car lst))
               (iter-j a (cdr lst) (+ acc 1)))
              (else
               (iter-j a (cdr lst) acc))))
      (if (null? lst) acc
          (iter-i (cdr lst) (+ acc (iter-j (car lst) fl 0)))))
    (iter-i fl 0)))

(display "Part 1: ")
(count-all-squares (read-input "Input03.txt"))
(display "Part 2: ")
(count-diagonal-squares (read-input "Input03.txt"))
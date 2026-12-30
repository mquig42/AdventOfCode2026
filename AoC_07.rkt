;;;AoC_07.rkt
;;;2025-12-11
;;;Mike Quigley

;;;Part 1 seems simple enough apart from the parsing.
;;;Positions are defined recursively
;;;Part 2 is more complicated. People on the subreddit are solving it by
;;;converting the inputs to a matrix and then doing Gaussian elimination.
;;;Might have to do it twice, since we're using 2D coordinates.
#lang racket
(require math/matrix)

;;Coord stuff
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))

;;More coord stuff
(define (add-coords a b)
  (make-coord (+ (row a) (row b))
              (+ (col a) (col b))))
(define (halfway a b)
  (make-coord (/ (+ (row a) (row b)) 2)
              (/ (+ (col a) (col b)) 2)))

(define (parse-line str)
  (let ((spl (string-split (string-replace str "," " "))))
    (cond ((string-contains? str "at")
           (list 'at (make-coord (string->number (list-ref spl 1))
                                 (string->number (list-ref spl 2)))))
          ((string-contains? str "from")
           (list 'from
                 (list-ref spl 3)
                 (make-coord (string->number (list-ref spl 0))
                             (string->number (list-ref spl 1)))))
          ((string-contains? str "between")
           (list 'between (list-ref spl 1) (list-ref spl 3))))))

(define (parse-input lines)
  (define (iter lines acc)
    (if (null? lines) acc
        (let ((spl (string-split (car lines) " is ")))
          (iter (cdr lines)
                (hash-set acc (car spl) (parse-line (second spl)))))))
  (iter lines (hash)))

(define (resolve-location locations target)
  (let ((current (hash-ref locations target)))
    (cond ((eq? 'at (car current))
           (second current))
          ((eq? 'from (car current))
           (add-coords (resolve-location locations (second current))
                       (third current)))
          ((eq? 'between (car current))
           (halfway (resolve-location locations (second current))
                    (resolve-location locations (third current)))))))

;Generates a list of every point mentioned in the puzzle input
(define (list-points lines)
  (define (points-in-line line)
    (let ((spl (string-split line)))
      (cond ((string-contains? line "at")
             (set (list-ref spl 0)))
            ((string-contains? line "from")
             (set (list-ref spl 0) (list-ref spl 4)))
            ((string-contains? line "between")
             (set (list-ref spl 0) (list-ref spl 3) (list-ref spl 5))))))
  (set->list (foldl set-union (set) (map points-in-line lines))))

(define (read-matrix lines points axis)
  (define (read-matrix-line line)
    (let ((spl (string-split (string-replace line "," " ")))
          (base-row (build-list (+ 1 (length points)) (λ (x) 0))))
      (cond ((string-contains? line "at")
             (list-set
              (list-set base-row (length points) (string->number
                                                  (if (eq? axis 'R)
                                                      (fourth spl)
                                                      (fifth spl))))
              (index-of points (first spl)) 1))
            ((string-contains? line "from")
             (list-set
              (list-set
               (list-set base-row (length points) (string->number
                                                   (if (eq? axis 'R)
                                                       (third spl)
                                                       (fourth spl))))
               (index-of points (sixth spl)) -1)
              (index-of points (first spl)) 1))
            ((string-contains? line "between")
             (list-set
              (list-set
               (list-set base-row (index-of points (first spl)) 2)
               (index-of points (fourth spl)) -1)
              (index-of points (sixth spl)) -1)))))
  (map read-matrix-line lines))
      
  
(define target "X")
(define lines (file->lines "Input07.txt"))
;Make sure target is first item in points
(define points (cons target (remove target (list-points lines) string=?)))

(display "Part 1: ")
(resolve-location (parse-input lines) "SHOVEL")

(display "Part 2: ")
(define solution-row
  (matrix-row-echelon (list*->matrix (read-matrix lines points 'R)) #t #t))
(define solution-col
  (matrix-row-echelon (list*->matrix (read-matrix lines points 'C)) #t #t))
(make-coord (matrix-ref solution-row 0 (- (matrix-num-cols solution-row) 1))
            (matrix-ref solution-col 0 (- (matrix-num-cols solution-col) 1)))

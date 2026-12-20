;;;AoC_07.rkt
;;;2025-12-11
;;;Mike Quigley

;;;Part 1 seems simple enough apart from the parsing.
;;;Positions are defined recursively
#lang racket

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

(display "Part 1: ")
(resolve-location (parse-input (file->lines "Input07.txt")) "SHOVEL")
;;;AoC_10.rkt
;;;2025-12-31
;;;Mike Quigley
#lang racket
(require data/queue)

;;Coord stuff
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))
(define (enumerate-neighbours coord)
  (set (make-coord (- (row coord) 1) (col coord))
       (make-coord (row coord) (+ (col coord) 1))
       (make-coord (+ (row coord) 1) (col coord))
       (make-coord (row coord) (- (col coord) 1))))

;;Region getters
(define (paths region)
  (first region))
(define (robots region)
  (second region))
(define (shelters region)
  (third region))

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
           (iter lines row (+ 1 col)
                 (set-add paths (make-coord row col))
                 (cons (make-coord row col) robots) shelters acc))
          ((eq? (string-ref (car lines) col) #\.)
           (iter lines row (+ 1 col)
                 (set-add paths (make-coord row col)) robots shelters acc))
          ((eq? (string-ref (car lines) col) #\S)
           (iter lines row (+ 1 col)
                 (set-add paths (make-coord row col)) robots
                 (set-add shelters (make-coord row col)) acc))
          (else
           (iter lines row (+ 1 col) paths robots shelters acc))))
  (iter lines 0 0 (set) null (set) null))

;Bread first search from robot starting point to shelter
(define (bfs start region)
  (define (iter visited q)
    (let* ((current (dequeue! q))
           (pos (car current))
           (depth (cdr current))
           (neighbours (set-intersect (enumerate-neighbours pos)
                                      (paths region))))
      (set-for-each (set-subtract neighbours visited)
                    (λ (x) (enqueue! q (cons x (+ depth 1)))))
      (if (set-member? (shelters region) pos) depth
          (iter (set-union neighbours visited) q))))
  (let ((q (make-queue)))
    (enqueue! q (cons start 0))
    (iter (set start) q)))

(define (region-sum region)
  (foldl + 0 (map (λ (x) (bfs x region)) (robots region))))

(define regions (read-input (file->lines "Input10.txt")))

(display "Part 1: ")
(foldl * 1 (map region-sum regions))
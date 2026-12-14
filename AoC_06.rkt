;;;AoC_06.rkt
;;;2025-12-11
;;;Mike Quigley

;;;The first part of this, at least, seems like it needs a function for finding
;;;distance between 2 points in a graph. For data structures, how about a
;;;representing all connections in the graph using a hashmap of sets
;;;Part 1: Took a while to get my BFS working fast enough. Had to use data/queue
;;;which is mutable and requires a more imperative coding style.
;;;Part 2: Going to cheat. Instead of finding coordinates of every point,
;;;try to triangulate from the 3 known ones. First, get the distances from 1, 2,
;;;and 3 to 2026. Generate sets of all points at that distance from the known
;;;coords, and there should be one coord in all 3 sets
;;;Update: this cheat strategy works for the test data, but on the full input
;;;it finds 19 possible solutions
;;;Maybe it can work if I use more points. Can I identify the exact position of
;;;one of the corners? Actually, it doesn't have to be a corner. Try everything.
;;;Update update: My solve-2 function is able to find exact coords for 726 of
;;;the 1681 lights in my input (43%). Using a couple of those points, I was
;;;able to find 2026 manually. May come back later to fully automate it.
#lang racket
(require data/queue)

;;Coord stuff
(define (make-coord row col)
  (cons row col))
(define (row coord)
  (car coord))
(define (col coord)
  (cdr coord))

;;coord Manhattan distance
(define (manhattan-dist a b)
  (+ (abs (- (row a) (row b))) (abs (- (col a) (col b)))))

;;enumerate all coords in a square with sides of length n
(define (enumerate-square-coords n)
  (define (iter row col acc)
    (cond ((= row n) acc)
          ((= col n) (iter (+ row 1) 0 acc))
          (else (iter row (+ col 1) (cons (make-coord row col) acc)))))
  (iter 0 0 null))

;;Adds a connection between a and b to graph
(define (connect graph a b)
  (hash-set
   (hash-set graph a (set-add (hash-ref graph a (set)) b))
   b (set-add (hash-ref graph b (set)) a)))

;;Is a connected to b in graph?
(define (connected? graph a b)
  (set-member? (hash-ref graph a) b))

;;Reads a line of input and adds all connections to graph
(define (parse-line graph line)
  (let* ((first-split (string-split line "-"))
         (a (string->number (car first-split)))
         (b (map string->number (string-split (cadr first-split) ","))))
    (foldl (λ (x y) (connect y a x)) graph b)))

;;Read all input
(define (read-input filename)
  (foldl (λ (x y) (parse-line y x))
         (hash)
         (file->lines filename)))

;;Since the centre is a point equidistant from all 4 corners, we'll need to
;;find those corners. They'll have 2 connections
(define (find-corners graph)
  (filter (λ (x) (= (set-count (hash-ref graph x)) 2)) (hash-keys graph)))

;;To find the distance between nodes in an unweighted graph,
;;use a bread first search.
(define (distance graph a b)
  (define (iter explored q)
    (let* ((qn (dequeue! q))
           (gn (car qn))
           (depth (cdr qn)))
      (set-for-each (set-subtract (hash-ref graph gn) explored)
                    (λ (x) (enqueue! q (cons x (+ 1 depth)))))
      (if (set-member? (hash-ref graph gn) b) depth
          (iter (set-union (hash-ref graph gn) (set-add explored gn)) q))))
  (let ((q (make-queue)))
    (enqueue! q (cons a 1))
    (iter (set) q)))

;;Find centre, which is the point equidistant from all 4 corners
(define (find-centre graph)
  (let ((corners (find-corners graph)))
    (define (iter lights)
      (cond ((null? lights) "No solution found")
            ((= (distance graph (car lights) (first corners))
                (distance graph (car lights) (second corners))
                (distance graph (car lights) (third corners))
                (distance graph (car lights) (fourth corners)))
             (car lights))
            (else (iter (cdr lights)))))
    (iter (hash-keys graph))))

;;Try to find coordinates of light 2026 based on distances to known points
(define (solve-2 graph target)
  (let* ((all-coords (enumerate-square-coords 256))
         (d1 (distance graph 1 target))
         (d2 (distance graph 2 target))
         (d3 (distance graph 3 target))
         (coords1
          (filter (λ (x) (= (manhattan-dist x (make-coord 47 30)) d1))
                  all-coords))
         (coords2
          (filter (λ (x) (= (manhattan-dist x (make-coord 29 59)) d2))
                  all-coords))
         (coords3
          (filter (λ (x) (= (manhattan-dist x (make-coord 56 35)) d3))
                  all-coords)))
    (set-intersect (list->set coords1)
                   (list->set coords2)
                   (list->set coords3))))

;;Modified version for testing, uses coordinates for test data
(define (solve-2t graph)
  (let* ((all-coords (enumerate-square-coords 256))
         (d1 (distance graph 1 7))
         (d2 (distance graph 2 7))
         (d3 (distance graph 3 7))
         (coords1
          (filter (λ (x) (= (manhattan-dist x (make-coord 11 20)) d1))
                  all-coords))
         (coords2
          (filter (λ (x) (= (manhattan-dist x (make-coord 10 22)) d2))
                  all-coords))
         (coords3
          (filter (λ (x) (= (manhattan-dist x (make-coord 12 20)) d3))
                  all-coords)))
    (set-intersect (list->set coords1)
                   (list->set coords2)
                   (list->set coords3))))

(display "Part 1: ")
(find-centre (read-input "Input06.txt"))
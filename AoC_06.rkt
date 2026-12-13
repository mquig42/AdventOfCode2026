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
#lang racket
(require data/queue)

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

(display "Part 1: ")
(find-centre (read-input "Input06.txt"))
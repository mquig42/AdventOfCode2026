;;;AoC_06.rkt
;;;2025-12-11
;;;Mike Quigley

;;;The first part of this, at least, seems like it needs a function for finding
;;;distance between 2 points in a graph. For data structures, how about a
;;;representing all connections in the graph using a hashmap of sets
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

;;Find centre of graph
;;This is slow. Suggestions for speedup:
;;Instead of using filter, return as soon as a solution is found
;;Improve my BFS. Using a linked list as a queue is inefficient.
;;Also, test for goal before entering a value into the queue instead of after
;;taking it out. Not sure why reference implementations do it that way. Slow.
;;Further testing reveals the problem is the BFS. Needs major optimization.
(define (find-centre graph)
  (let ((corners (find-corners graph)))
    (filter (λ (x) (= (distance graph x (first corners))
                      (distance graph x (second corners))
                      (distance graph x (third corners))
                      (distance graph x (fourth corners))))
            (hash-keys graph))))
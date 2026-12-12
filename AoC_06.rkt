;;;AoC_06.rkt
;;;2025-12-11
;;;Mike Quigley

;;;The first part of this, at least, seems like it needs a function for finding
;;;distance between 2 points in a graph. For data structures, how about a
;;;representing all connections in the graph using a hashmap of sets
#lang racket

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
;;;AoC_05.rkt
;;;2025-12-05
;;;Mike Quigley
#lang racket

;;Convert decimal to octal
(define (dec->oct n)
  (define (iter n stack acc)
    (cond ((and (= n 0) (null? stack)) acc)
          ((= n 0) (iter n (cdr stack) (+ (* acc 10) (car stack))))
          (else (iter (quotient n 8) (cons (modulo n 8) stack) acc))))
  (iter n null 0))

(define (replace-digit n from to)
  (string->number (string-replace (number->string n) from to)))

;;Given a string representing a button, generate a corresponding function
;;All functions take one parameter, the current value on the screen
(define (button-function button)
  (cond ((string=? "bksp" button)
         (λ (x) (quotient x 10)))
        ((string=? "oct" button) dec->oct)
        ((string-contains? button "->")
         (let ((digits (string-split button "->")))
           (λ (x) (replace-digit x (first digits) (second digits)))))
        ((string-contains? button "/")
         (λ (x) (quotient x (string->number (substring button 1)))))
        ((string-contains? button "*")
         (λ (x) (* x (string->number (substring button 1)))))
        (else
         (λ (x) (+ (* x 10) (string->number button))))))

;;Basic input parser, extracts relevant substrings
;;Can probably do this with one regex operation, rather than split and regex
(define (parse-input str)
  (map (λ (x) (string-trim x #rx"\\s|\\[|\\]"))
       (string-split str)))

(define (find-all-numbers n depth)
  (if (= depth 0) (set n)
      (foldl set-union
             (set)
             (map (λ (x) (find-all-numbers (x n) (- depth 1))) buttons))))

(define buttons
  (map button-function
       (parse-input (string-trim (file->string "Input05.txt")))))

(display "Part 1: ")
(foldl + 0 (set->list (find-all-numbers 0 3)))
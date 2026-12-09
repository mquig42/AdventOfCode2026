;;;AoC_05.rkt
;;;2025-12-05
;;;Mike Quigley

;;;Interesting problem. Best part is dynamically generating all the button
;;;functions from the puzzle input. LISP.
#lang racket
(require memo)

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

;;Fun fact: "at most 3 button presses" and "exactly 3 button presses"
;;are equivalent, since several buttons do nothing if n is 0, so
;;you could reach 9 in one press, with [9], or 3, with [*9] [/2] [9]
;;Anyway, depth-first search using a set to find all possible values.
;;can be slow at high depths (several minutes for 10), but that's no doubt
;;caused by exploring duplicate pathways, and is easily fixed with
;;the power of memoization
(define/memoize (find-all-numbers n depth)
  (if (= depth 0) (set n)
      (foldl set-union
             (set)
             (map (λ (x) (find-all-numbers (cap-4 x n) (- depth 1)))
                  buttons))))

;;Return (proc n) if it's 4 digits or less, otherwise n
(define (cap-4 proc n)
  (let ((result (proc n)))
    (if (<= result 9999) result n)))

;;Increase the depth until count stops changing
(define (keep-trying depth count)
  (let ((new-count (foldl + 0 (set->list (find-all-numbers 0 depth)))))
    (if (= count new-count) count
        (keep-trying (+ depth 1) new-count))))

(define buttons
  (map button-function
       (parse-input (string-trim (file->string "Input05.txt")))))

(display "Part 1: ")
(foldl + 0 (set->list (find-all-numbers 0 3)))
(display "Part 2: ")
(keep-trying 0 -1)
;;;AoC_08.rkt
;;;2025-12-20
;;;Mike Quigley
#lang racket

(define (parse-input str)
  (let* ((token (second (string-split str ": ")))
         (number-token (string->number token)))
    (if (eq? number-token false) token
        number-token)))

(define (string-reverse str)
  (list->string (reverse (string->list str))))

(define (expand str n)
  (string-append str
                 (string-reverse
                  (substring str (- n 1) (+ n n -1)))))

(define (expand-to-goal str n goal)
  (if (>= (string-length str) goal) str
      (expand-to-goal (expand str n) (+ n 1) goal)))

(define input (map parse-input (file->lines "Input08.txt")))

(display "Part 1: ")
(substring (expand-to-goal (first input) 1 (+ (second input) (third input)))
           (- (second input) 1) (+ (second input) (third input) -1))
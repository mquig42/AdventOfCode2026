;;;AoC_08.rkt
;;;2025-12-20
;;;Mike Quigley

;;;My part 2 solution can also solve part 1, but I left them both in
;;;There's probably a formula for calculating what position in the seed string
;;;corresponds to some position in the expanded string. If I could figure out
;;;what it is, I could solve part 2 in constant time. Since I couldn't, I
;;;decided to use recursion instead. Consider only one round of expansion.
;;;In the example input, and using 1-based indexing:
;;;char 17 was copied from char 8 in round 5,
;;;char 8 was copied from char 2 in round 2
;;;char 2 is in the seed (it's d)
;;;This takes about 5 seconds to solve part 2
#lang racket

(define (parse-input str)
  (let* ((token (second (string-split str ": ")))
         (number-token (string->number token)))
    (if (eq? number-token false) token
        number-token)))

(define (string-reverse str)
  (list->string (reverse (string->list str))))

;;Perform one round of string expansion
(define (expand str n)
  (string-append str
                 (string-reverse
                  (substring str (- n 1) (+ n n -1)))))

;;Repeatedly expand string until length reaches goal
(define (expand-to-goal str n goal)
  (if (>= (string-length str) goal) str
      (expand-to-goal (expand str n) (+ n 1) goal)))

;;Find number of expansions needed to reach goal,
;;and total length of expanded string
(define (round-num str goal)
  (define (iter round len)
    (if (>= len goal) (list round len)
        (iter (+ round 1) (+ len round 1))))
  (iter 0 (string-length str)))

;;Lookup single character in expanded password string
;;(without actually expanding)
(define (pw-ref str n)
  (if (>= (string-length str) n) (string-ref str (- n 1))
      (let ((round (round-num str n)))
        (pw-ref str (+ (first round) (- (second round) n))))))

;;map pw-ref over a range to get a substring
(define (pw-substring str i length)
  (list->string (map (λ (x) (pw-ref str x)) (range i (+ i length)))))

(define input (map parse-input (file->lines "Input08.txt")))

(display "Part 1: ")
(substring (expand-to-goal (first input) 1 (+ (second input) (third input)))
           (- (second input) 1) (+ (second input) (third input) -1))
(display "Part 2: ")
(pw-substring (first input) (+ (second input) 100000000000000) (third input))
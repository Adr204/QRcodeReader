#lang racket

(define (mask-pattern-check i j)
  (cond [(= (modulo (+ i j) 2) 0) 000]
        [(= (modulo i 2) 0) 001]
        [(= (modulo j 3) 0) 010]
        [(= (modulo (+ i j) 3) 0) 011]
        [(= (modulo (+ (quotient i 2) (quotient j 3))) 0) 100]
        [(= (+ (modulo (* i j) 2) (modulo (* i j) 3)) 0) 101]
        [(= (modulo (+ (modulo (* i j) 2) (modulo (* i j) 3)) 2) 0) 110]
        [(= (modulo (+ (modulo (+ i j) 2) (modulo (* i j) 3)) 2) 0) 111]
        [else "error"]
        )
  )

(define (mask-process mask)
  (cond
    [(= mask '(0 0 0)) (lambda (value x y) (xor value (zero? (modulo (+ x y) 2))))]
    [(= mask '(0 0 1)) (lambda (value x y) (xor value (zero? (modulo x 2))))]
    [(= mask '(0 1 0)) (lambda (value x y) (xor value (zero? (modulo y 3))))]
    [(= mask '(0 1 1)) (lambda (value x y) (xor value (zero? (modulo (+ x y) 3))))]
    [(= mask '(1 0 0)) (lambda (value x y) (xor value (zero? (modulo (+ (quotient x 2) (quotient y 3))))))]
    [(= mask '(1 0 1)) (lambda (value x y) (xor value (zero? (+ (modulo (* x y) 2) (modulo (* x y) 3)))))]
    [(= mask '(1 1 0)) (lambda (value x y) (xor value (zero? (modulo (+ (modulo (* x y) 2) (modulo (* x y) 3)) 2))))]
    [(= mask '(1 1 1)) (lambda (value x y) (xor value (zero? (modulo (+ (modulo (+ x y) 2) (modulo (* x y) 3)) 2))))]
    [else "error"]
    )
  )

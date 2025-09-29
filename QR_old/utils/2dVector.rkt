#lang racket

; ============================== 
; 2dVectors
; ==============================

(define (make-vec2 size [v 0])
  (make-vector size (make-vector size v)))

(define (build-vec2 size proc)
  (build-vector size (lambda (i)
                       (build-vector size (lambda (j) (proc i j))))))

(define (vec2-ref vec2 i j)
  (vector-ref (vector-ref vec2 j) i))

(define (vec2-set! vec2 i j v)
  (vector-set! (vector-ref vec2 j) i v))

(define (list->vec2 list)
  (list->vector (map (lambda (l) (list->vector l)) list)))

(define (vec2->list vec2)
  (vector->list (vector-map (lambda (v) (vector->list v)) vec2)))

(provide make-vec2)
(provide build-vec2)
(provide vec2-ref)
(provide vec2-set!)
(provide vec2->list)
(provide list->vec2)

; ============================== 
; Additional 2dVector Functions
; ==============================

(define (vec2-reduce vec2 f init)
  (define (iter row i j res)
    (if (empty? row)
        res
        (iter (cdr row) i (add1 j) (f (car row) i j res))))
  (define (iter-lines column i res)
    (if (empty? column)
        res
        (iter-lines (cdr column) (add1 i) (iter (car column) i 0 res))))
  (iter-lines (vec2->list vec2) 0 init))

; @TODO 下二つを整理する

; f := (lambda (v x y) (comm))
; callback := (lambda (current prev) (comm))
(define (vec2-apply vec2 f)
  (define (iter-x row x y res)
    (if (empty? row)
        (reverse res)
        (iter-x (cdr row) (+ x 1) y
                (cons (f (car row) x y) res))))
  (define (iter-y column y res)
    (if (empty? column)
        (reverse res)
        (iter-y (cdr column) (+ y 1)
                (cons (iter-x (car column) 0 y '()) res))))
  (list->vec2
          (iter-y (vec2->list vec2) 0 '())))

; f := (lambda (a b) (comm))
; applyとまとめられるかもなので頑張る いずれ
(define (vec2-map f vec2 . vec2-list)
  (define (func a b) (vector-map f a b))
  (define (iter list res)
    (if (empty? list)
        res
        (iter (cdr list) (vector-map func res (car list)))))
  (iter vec2-list vec2))

(provide vec2-reduce)
(provide vec2-apply)
(provide vec2-map)



(module+ test
  (define V1 (make-vec2 21))
  (define V2 (build-vec2 21 (lambda (i j) (if (= 0 (modulo (+ i j) 2)) 0 1))))

  (vec2-set! V1 0 0 10)
  (printf "V1[0][0] := 10\n")
  (printf "V1[0][0] == ~a\n" (vec2-ref V1 0 0))
  
  (displayln "")

  (vec2-set! V1 1 9 5)
  (printf "V1[1][9] := 5\n")
  (printf "V1[1][9] == ~a\n" (vec2-ref V1 1 9))

  
  )

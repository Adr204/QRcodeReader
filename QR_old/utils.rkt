#lang racket

; ============================== 
; pos
; ============================== 
(define (make-pos x y)
    (cons x y))

(define (get-x p)
    (car p))

(define (get-y p)
    (cdr p))

(define (add-pos p q)
    (make-pos (+ (get-x p) (get-x q))
              (+ (get-y p) (get-y q))))

(provide make-pos)
(provide get-x)
(provide get-y)
(provide add-pos)

; ============================== 
; vector2
; ============================== 
(define (make-vec2 size [v 0])
  (build-vector size (lambda (_) (build-vector size (lambda (_) v)))))

; refかatかどっちかにしたい気持ちもある
(define (vec2-ref vec2 x y)
  (vector-ref (vector-ref vec2 y) x))

(define (vec2-at vec2 p)
  (vec2-ref vec2 (get-x p) (get-y p)))

(define (vec2-set! vec2 x y v)
  (vector-set! (vector-ref vec2 y) x v))

; f := (lambda (v x y prev) (comm))
(define (vec2-reduce vec2 f init)
  (define (iter-x row x y res)
    (if (empty? row)
        res
        (iter-x (cdr row) (+ x 1) y (f (car row) x y res))))
  (define (iter-y column y res)
    (if (empty? column)
        res
        (iter-y (cdr column) (+ y 1) (iter-x (car column) 0 y res))))
  (iter-y (vec2->list vec2) 0 init))

; f := (lambda (v x y) (comm))
; callback- := (lambda (current prev) (comm))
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

(define (list->vec2 list)
  (list->vector (map (lambda (l) (list->vector l)) list)))
(define (vec2->list vec2)
  (vector->list (vector-map (lambda (v) (vector->list v)) vec2)))

(provide make-vec2)
(provide vec2-ref)
(provide vec2-at)
(provide vec2-set!)
(provide vec2-reduce)
(provide vec2-apply)
(provide vec2-map)
(provide list->vec2)
(provide vec2->list)

; ============================== 
; bit->string
; ============================== 

;;stringのi番目までを出力する関数
(define (disp-string str i)
  (displayln (substring str 0 (min i (string-length str))))
  )
;;引数strを一文字ずつ追加して表示
(define (disp-loop str)
  (for ([x (in-range 1 (+ (string-length str) 1))])
    (disp-string str x)
    )
  )

;;与えられた8bitの二次元リストを文字列に変換
; @TODO try-catch文の追加

(define (8bit->str lst)
  (try-encode (list->bytes (bytes-lister lst))))
;;与えられた8bitを10進数に変換
(define (8bit-changer lst)
  (for/fold ([result 0])
            ([bit (in-list lst)])
    (+ (* result 2) bit)))
;;二次元リスト内の8bitを10進数の一次元リストに変換
(define (bytes-lister lst)
  (for/list ([i (in-list lst)])
    (8bit-changer i)
    )
  )

(define (try-encode bytes)
  (with-handlers ([exn:fail:contract? (lambda (e) (displayln e))])
    (bytes->string/utf-8 bytes)))


(provide 8bit->str)
(provide 8bit-changer)

; ============================== 
; A-to-B系 主にmap用
; ============================== 

(define (tf-to-num . v) (if (car v) 1 0))
(define (num-to-tf . v) (if (odd? (car v)) #t #f))

(provide tf-to-num)
(provide num-to-tf)

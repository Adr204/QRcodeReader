#lang racket
(require "utils.rkt")

; ==============================
; qr-data-check, convert-qr
; ==============================

(define (make-qr qr-data-raw version error-correct-lv mask-type)
  (let [(qr-data (list->vec2 qr-data-raw))
        (size (get-size version))]
    (list qr-data version size error-correct-lv mask-type)))

(provide make-qr)
; ==============================
; qr
; ==============================
(define (get-size version)
  (cond [(= version 1) 21]
        [(= version 2) 25]
        [(= version 6) 41]
        [(= version 7) 45]
        [(= version 14) 73]
        [(= version 21) 101]
        [(= version 40) 177]
        [else (displayln (list->string
                          '(version "is undefined version.")))]))

(define (qr-get-data qr)
  (car qr))
(define (qr-get-version qr)
  (cadr qr))
(define (qr-get-size qr)
  (caddr qr))
(define (qr-get-error-correct-lv qr)
  (cadddr qr))
(define (qr-get-mask-type qr)
  (cadddr (cdr qr)))

; prop: 'data 'size 'version 'lv 'mask
(define (qr-get qr prop)
  (cond [(eq? prop 'data) (qr-get-data qr)]
        [(eq? prop 'data-tf) (vec2-apply (qr-get-data qr) num-to-tf)]
        [(eq? prop 'version) (qr-get-version qr)]
        [(eq? prop 'size) (qr-get-size qr)]
        [(eq? prop 'lv) (qr-get-error-correct-lv qr)]
        [(eq? prop 'mask) (qr-get-mask-type qr)]))

; 残り四つは不変
(define (qr-set-data qr data)
  (cons (vec2-apply data (lambda (v x y)
                           (if (number? v)
                               v
                               (tf-to-num v))))
        (cdr qr)))

(define sample-data-raw
  '(
    (1 1 1 1 1 1 1 0 0 1 1 0 0 0 1 1 1 1 1 1 1)
    (1 0 0 0 0 0 1 0 1 1 0 1 1 0 1 0 0 0 0 0 1)
    (1 0 1 1 1 0 1 0 0 1 1 0 1 0 1 0 1 1 1 0 1)
    (1 0 1 1 1 0 1 0 0 0 1 1 1 0 1 0 1 1 1 0 1)
    (1 0 1 1 1 0 1 0 0 1 0 0 0 0 1 0 1 1 1 0 1)
    (1 0 0 0 0 0 1 0 1 1 1 1 1 0 1 0 0 0 0 0 1)
    (1 1 1 1 1 1 1 0 1 0 1 0 1 0 1 1 1 1 1 1 1)
    (0 0 0 0 0 0 0 0 1 0 0 1 1 0 0 0 0 0 0 0 0)
    (0 0 0 0 1 1 1 1 0 0 0 0 0 0 1 1 0 0 0 1 0)
    (0 1 1 1 0 0 0 1 0 1 0 0 1 1 1 0 0 1 1 0 0)
    (0 0 1 0 1 1 1 0 1 1 1 1 1 1 1 0 0 0 1 0 1)
    (1 1 0 1 0 0 0 1 0 1 0 0 0 0 1 1 0 1 0 1 1)
    (0 1 1 0 1 1 1 0 0 0 1 1 0 1 0 1 1 0 0 0 1)
    (0 0 0 0 0 0 0 0 1 0 0 1 1 0 1 1 0 0 1 1 1)
    (1 1 1 1 1 1 1 0 1 1 1 1 0 0 1 1 1 0 1 1 0)
    (1 0 0 0 0 0 1 0 1 1 1 1 0 0 1 0 1 1 0 0 1)
    (1 0 1 1 1 0 1 0 1 1 0 0 0 1 1 0 0 1 1 1 1)
    (1 0 1 1 1 0 1 0 0 1 1 1 1 1 1 0 0 1 1 1 1)
    (1 0 1 1 1 0 1 0 0 0 0 1 0 0 1 0 0 0 0 0 0)
    (1 0 0 0 0 0 1 0 0 1 0 0 1 1 1 1 0 1 0 1 0)
    (1 1 1 1 1 1 1 0 0 0 1 1 0 0 1 1 1 0 1 1 1)
    ))

(define sample-data-num
  #(
    #(1 1 1 1 1 1 1 0 0 1 1 0 0 0 1 1 1 1 1 1 1)
    #(1 0 0 0 0 0 1 0 1 1 0 1 1 0 1 0 0 0 0 0 1)
    #(1 0 1 1 1 0 1 0 0 1 1 0 1 0 1 0 1 1 1 0 1)
    #(1 0 1 1 1 0 1 0 0 0 1 1 1 0 1 0 1 1 1 0 1)
    #(1 0 1 1 1 0 1 0 0 1 0 0 0 0 1 0 1 1 1 0 1)
    #(1 0 0 0 0 0 1 0 1 1 1 1 1 0 1 0 0 0 0 0 1)
    #(1 1 1 1 1 1 1 0 1 0 1 0 1 0 1 1 1 1 1 1 1)
    #(0 0 0 0 0 0 0 0 1 0 0 1 1 0 0 0 0 0 0 0 0)
    #(0 0 0 0 1 1 1 1 0 0 0 0 0 0 1 1 0 0 0 1 0)
    #(0 1 1 1 0 0 0 1 0 1 0 0 1 1 1 0 0 1 1 0 0)
    #(0 0 1 0 1 1 1 0 1 1 1 1 1 1 1 0 0 0 1 0 1)
    #(1 1 0 1 0 0 0 1 0 1 0 0 0 0 1 1 0 1 0 1 1)
    #(0 1 1 0 1 1 1 0 0 0 1 1 0 1 0 1 1 0 0 0 1)
    #(0 0 0 0 0 0 0 0 1 0 0 1 1 0 1 1 0 0 1 1 1)
    #(1 1 1 1 1 1 1 0 1 1 1 1 0 0 1 1 1 0 1 1 0)
    #(1 0 0 0 0 0 1 0 1 1 1 1 0 0 1 0 1 1 0 0 1)
    #(1 0 1 1 1 0 1 0 1 1 0 0 0 1 1 0 0 1 1 1 1)
    #(1 0 1 1 1 0 1 0 0 1 1 1 1 1 1 0 0 1 1 1 1)
    #(1 0 1 1 1 0 1 0 0 0 0 1 0 0 1 0 0 0 0 0 0)
    #(1 0 0 0 0 0 1 0 0 1 0 0 1 1 1 1 0 1 0 1 0)
    #(1 1 1 1 1 1 1 0 0 0 1 1 0 0 1 1 1 0 1 1 1)
    ))
(define sample-data-tf
  #(
    #(#f #f #f #f #f #f #f #t #t #f #f #t #t #t #f #f #f #f #f #f #f)
    #(#f #t #t #t #t #t #f #t #f #f #t #f #f #t #f #t #t #t #t #t #f)
    #(#f #t #f #f #f #t #f #t #t #f #f #t #f #t #f #t #f #f #f #t #f)
    #(#f #t #f #f #f #t #f #t #t #t #f #f #f #t #f #t #f #f #f #t #f)
    #(#f #t #f #f #f #t #f #t #t #f #t #t #t #t #f #t #f #f #f #t #f)
    #(#f #t #t #t #t #t #f #t #f #f #f #f #f #t #f #t #t #t #t #t #f)
    #(#f #f #f #f #f #f #f #t #f #t #f #t #f #t #f #f #f #f #f #f #f)
    #(#t #t #t #t #t #t #t #t #f #t #t #f #f #t #t #t #t #t #t #t #t)
    #(#t #t #t #t #f #f #f #f #t #t #t #t #t #t #f #f #t #t #t #f #t)
    #(#t #f #f #f #t #t #t #f #t #f #t #t #f #f #f #t #t #f #f #t #t)
    #(#t #t #f #t #f #f #f #t #f #f #f #f #f #f #f #t #t #t #f #t #f)
    #(#f #f #t #f #t #t #t #f #t #f #t #t #t #t #f #f #t #f #t #f #f)
    #(#t #f #f #t #f #f #f #t #t #t #f #f #t #f #t #f #f #t #t #t #f)
    #(#t #t #t #t #t #t #t #t #f #t #t #f #f #t #f #f #t #t #f #f #f)
    #(#f #f #f #f #f #f #f #t #f #f #f #f #t #t #f #f #f #t #f #f #t)
    #(#f #t #t #t #t #t #f #t #f #f #f #f #t #t #f #t #f #f #t #t #f)
    #(#f #t #f #f #f #t #f #t #f #f #t #t #t #f #f #t #t #f #f #f #f)
    #(#f #t #f #f #f #t #f #t #t #f #f #f #f #f #f #t #t #f #f #f #f)
    #(#f #t #f #f #f #t #f #t #t #t #t #f #t #t #f #t #t #t #t #t #t)
    #(#f #t #t #t #t #t #f #t #t #f #t #t #f #f #f #f #t #f #t #f #t)
    #(#f #f #f #f #f #f #f #t #t #t #f #f #t #t #f #f #f #t #f #f #f)
    ))

(provide sample-data-raw)
(provide sample-data-num)
(provide sample-data-tf)
(provide qr-get)
(provide qr-set-data)
; ==============================
; filter(mask未適用エリア)
; ==============================
(define (make-filter qr)
  (vec2-map (lambda (a b) (or a b))
            (timing-pattern    qr)
            (finder-pattern    qr)
            (alignment-pattern qr)))

(define (is-timing-pattern x y size) (or (and (= x 6) (<= 9 y) (<= y (- size 9)))
                                         (and (= y 6) (<= 9 x) (<= x (- size 9)))))
(define (timing-pattern qr)
  (let [(size (qr-get qr 'size))]
    (define (iter-x x y)
      (if (not (< x size))
          '()
          (cons (is-timing-pattern x y size)
                (iter-x (+ x 1) y))))
  (define (iter-y y)
    (if (not (< y size))
        '()
        (cons (iter-x 0 y) (iter-y (+ y 1)))))
  (list->vec2 (iter-y 0))))

;    N
; W  +  E
;    S
(define (is-NW-finder-pattern x y size) (and (< x 9) (< y 9)))
(define (is-NE-finder-pattern x y size) (and (< (- size 9) x) (< y 9)))
(define (is-SE-finder-pattern x y size) (and (< x 9) (< (- size 9) y)))
(define (is-finder-pattern x y size)
  (or (is-NW-finder-pattern x y size)
      (is-NE-finder-pattern x y size)
      (is-SE-finder-pattern x y size)))
(define (finder-pattern qr)
  (let [(size (qr-get qr 'size))]
    (define (iter-x x y)
      (if (not (< x size))
        '()
        (cons (is-finder-pattern x y size)
              (iter-x (+ x 1) y))))
    (define (iter-y y)
      (if (not (< y size))
          '()
          (cons (iter-x 0 y) (iter-y (+ y 1)))))
    (list->vec2 (iter-y 0))))

; @TODO アライメントパターン列挙, 名称変更
(define (alignment-patterns version)
  (cond [(= version 1) '()]
        [(= version 2) (list (make-pos 18 18))]
        [(= version 6) (list (make-pos 34 34))]
        [(= version 7) '()]
        [(= version 14) '()]
        [(= version 21) '()]
        [(= version 40) '()]))
; できれば代入は避けたい
(define (alignment-pattern qr)
  (let [(pattern-list (alignment-patterns (qr-get qr 'version)))
        (res (make-vec2 (qr-get qr 'size) #f))]
    (define (iter list)
      (if (empty? list)
          res
          (begin
            (for ([x '(-2 -1 0 1 2)])
              (for ([y '(-2 -1 0 1 2)])
                (vec2-set! res
                           (+ (get-x (car list)) x)
                           (+ (get-y (car list)) y)
                           #t)))
            (iter (cdr list)))))
    (iter pattern-list)))

; (provide make-filter)
; ==============================
; read-RS-Block
; ==============================
(define (readwithskip res size hol ver d pd)
  (cond
    [(or (< hol -1) (< ver -1)) #f]
    [(or (> hol size) (> ver size)) #f]
    [(and (= hol 0) (= ver 0)) (cons (make-pos hol ver) res)]
    
    [(= hol 6) (readwithskip res size (- hol 1) ver d pd)]
    ;out
    [(and (equal? d 'up) (and (equal? pd 'x) (and (= ver 0))))
     (readwithskip
      (cons (make-pos hol ver) res) size (- hol 1) ver 'down 'y)]
    ;in    
    [(and (equal? d 'up) (> ver -1))
     (if (equal? pd 'x)
         (readwithskip
          (cons (make-pos hol ver) res) size (+ hol 1) (- ver 1) 'up 'y)
         (readwithskip
          (cons (make-pos hol ver) res) size (- hol 1) ver 'up 'x))]
    ;out   
    [(and (equal? d 'down) (and (equal? pd 'x) (and (= ver (- size 1)))))
     (readwithskip
      (cons (make-pos hol ver) res) size (- hol 1) ver 'up 'y)]
    ;in    
    [(and (equal? d 'down) (< ver size))
     (if (equal? pd 'x)
         (readwithskip
          (cons (make-pos hol ver) res) size (+ hol 1) (+ ver 1) 'down 'y)
         (readwithskip
          (cons (make-pos hol ver) res) size (- hol 1) ver 'down 'x))]))

(define (get-steps qr)
  (let [(skip (make-filter qr))
        (size (qr-get qr 'size))]
    (define (iter list res)
      (if (empty? list)
          res
          (if (vec2-at skip (car list))
              (iter (cdr list) res)
              (iter (cdr list) (cons (car list) res)))))
    (iter (readwithskip '() size (- size 1) (- size 1) 'up 'y) '())))

(provide get-steps)
; ==============================
; mask
; ==============================
(define (apply-mask qr mask-type)
  (let [(qr-data (qr-get qr 'data-tf))
        (skip (make-filter qr))
        (and (lambda (a b) (and a b)))
        (or (lambda (a b) (or a b)))
        (not (lambda (v x y) (not v)))
        (mask (mask-process mask-type))]
    (qr-set-data qr
                 (vec2-map or
                           (vec2-map and qr-data skip)
                           (vec2-map and
                                     (vec2-apply skip not)
                                     (vec2-apply qr-data mask))))))
  
(define (mask-000 v x y) (xor v (zero? (modulo (+ x y) 2))))
(define (mask-001 v x y) (xor v (zero? (modulo y 2))))
(define (mask-010 v x y) (xor v (zero? (modulo x 3))))
(define (mask-011 v x y) (xor v (zero? (modulo (+ x y) 3))))
(define (mask-100 v x y)
  (xor v (zero? (modulo (+ (quotient y 2) (quotient x 3)) 2))))
(define (mask-101 v x y)
  (xor v (zero? (modulo (+ (modulo (* x y) 2) (modulo (* x y) 3)) 3))))
(define (mask-110 v x y)
  (xor v (zero? (modulo (+ (modulo (* x y) 2) (modulo (* x y) 3)) 2))))
(define (mask-111 v x y)
  (xor v (zero? (modulo (+ (modulo (+ x y) 2) (modulo (* x y) 3)) 2))))

(define (mask-process mask-type)
  (cond
    [(equal? mask-type '(0 0 0)) mask-000]
    [(equal? mask-type '(0 0 1)) mask-001]
    [(equal? mask-type '(0 1 0)) mask-010]
    [(equal? mask-type '(0 1 1)) mask-011]
    [(equal? mask-type '(1 0 0)) mask-100]
    [(equal? mask-type '(1 0 1)) mask-101]
    [(equal? mask-type '(1 1 0)) mask-110]
    [(equal? mask-type '(1 1 1)) mask-111]
    [else "error"]))

(provide apply-mask)

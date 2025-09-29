#lang racket
(require simple-polynomial)
(require "./gf256.rkt")

(define sample_text "Hello, World!!")
(define (string->bytes/utf-8->list input)
  (bytes->list (string->bytes/utf-8 input)))

(define sample_text_bytes (string->bytes/utf-8->list sample_text))

(define (list->poly list)
  (polynomial list))

(define sample_text_poly (list->poly sample_text_bytes))
(poly->string sample_text_poly)

(define poly-zero (string->poly "0"))
(define poly-one (string->poly "1"))
(define x (string->poly "x"))

(define (x^n n)
  (for/fold [(res poly-one)]
            [(i (in-range n))]
            (poly* res x)))

(define (pick-coefficient poly)
  (define (poly->number poly) (string->number
                               (car (regexp-match "[0-9]+" (poly->string poly)))))
  (define (iter poly res)
    (define-values (q r) (poly-quotient/remainder poly x))
    (if (poly= q poly-zero)
        (cons (poly->number r) res)
        (iter q (cons (poly->number r) res))))
  (iter poly '()))

(pick-coefficient sample_text_poly)

(define (coe-mod poly)
  (polynomial (map (lambda (n) (modulo n 256)) (pick-coefficient poly))))

(define g10 '(1 216 199 159 111 199 94 95 113 157 193))

(define g10-coe-power '(0 251 67 46 61 118 70 64 94 32 45))
(define (poly-mod a b)
  (define (iter p)
    (let* [(p-coe (pick-coefficient p))
           (len (length p-coe))
           (α-power (alpha^n-reverse (car p-coe)))
           (gx-coe-power (polynomial (map (lambda (v) (alpha^n (+ v α-power))) b)))
           (*gx-coe (pick-coefficient (poly* gx-coe-power (x^n (- len (length b))))))]
      (display len)
      (display " - ")
      (display (length b))
      (displayln " ------------------------------------")
      (displayln p)
;      (define q (pick-coefficient
;                      (poly* (polynomial (map (lambda (v)
;                                    (alpha^n (+ v
;                                                (alpha^n-reverse (car p-coe)))))
;                                  b))
;                             (x^n (- len (length b))))))
      (displayln (polynomial *gx-coe))
      (if (< len (length b))
          p
          (iter (polynomial (map bitwise-xor p-coe *gx-coe))))))
  (iter a))

; Rx 誤り訂正
; Rx-coe その係数
(define Rx (poly-mod sample_text_poly g10-coe-power))
(define Rx-coe (pick-coefficient Rx))

(define (num-list->bytes list)
  (define (num->bytes num)
    (define (iter num i res)
      (if (= i 8)
          res
          (iter (quotient num 2) (+ i 1) (cons (remainder num 2) res))))
    (iter num 0 '()))
  (define (iter list res)
    (if (empty? list)
        res
        (iter (cdr list) (cons (num->bytes (car list)) res))))
  (iter list '()))



; -----------------------------------------------------------
; 以下未使用コード
; -----------------------------------------------------------
; サイト側が間違ってる可能性あり
(module+ sample_by_net
  (define fx (poly* (polynomial '(32 65 205 69 41 220 46 128 236)) (x^n 17)))
  ; 0 43 139 206 78 43 239 123 206 214 147 24 99 150 39 243 163 136
  (define gx17-coe-power '(0 43 139 206 78 43 239 123 206 214 147 24 99 150 39 243 163 136))
  (define gx-coe*α^5 (map (lambda (v) (+ v 5)) gx17-coe-power))
  (define gx*α^5 (map alpha^n gx-coe*α^5))
  (define gx*α^5*x^8 (poly* (polynomial gx*α^5) (x^n 8)))
)

; AI no yatu
(define irreducible-poly 283)

(define (gf2^8-add a b)
  (bitwise-xor a b))
(define (gf2^8-mul a b)
  (define result 0)
  (define temp a)
  (for ([i (in-range 8)])
    (when (bitwise-bit-set? b i)
      (set! result (bitwise-xor result temp)))
    (set! temp (arithmetic-shift temp 1))
    (when (>= temp 256)
      (set! temp (bitwise-xor temp irreducible-poly))))
  result)


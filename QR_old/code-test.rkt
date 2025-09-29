#lang racket

(define (utf8-bytes->string lst)
  (bytes->string/utf-8 (list->bytes lst)))

(utf8-bytes->string '(81 82 227 130 179 227 131 188 227 131 179))

(define (8bit-changer lst)
  (for/fold ([result 0])
            ([bit (in-list lst)])
    (+ (* result 2) bit)
    )
  )

(8bit-changer '(0 1 0 0 1 0 0 1))

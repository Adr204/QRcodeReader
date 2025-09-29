#lang racket

; ============================== 
; UTF-8
; ==============================

(define (try-encode bytes)
  (with-handlers ([exn:fail:contract? (lambda (e) (displayln e))])
    (bytes->string/utf-8 bytes)))

(provide try-encode)

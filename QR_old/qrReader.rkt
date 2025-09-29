#lang br/quicklang

(define (read-syntax path port)
  ; src-lines 入力ファイルの中身を改行で区切ってlist形式で保存している
  (define src-lines (port->lines port))
  ; src-datums qr-reader.rktファイルの、sample-qrがこれに該当します
  (define src-datums (format-datums '~a src-lines))
  ; module-datum 返り値の一部
  ;              結局lister側で可変長引数として受け取ってるので
  ;              src-datumsのまま(,@でバラさないまま)渡した方がいいかもです.
  (define module-datum `(module QRcodeEditer-mod "QRcodeEditer_ver0.1_.rkt"
                          (lister ,@src-datums)
                          )
    )
  (datum->syntax #f module-datum))
(provide read-syntax)

(define-macro (QRcodeEditer-module-begin TEXT-EXPR)
  #'(#%module-begin
     (display TEXT-EXPR)
     )
  )
(provide (rename-out [QRcodeEditer-module-begin #%module-begin]))

; こっちも (listner texts)に
(define (lister . texts)
  (for/fold ([stack-text empty])
            ([text (in-list texts)]
             #:unless (string? texts))
    (append stack-text text)
    )
  )
(provide lister)

#lang br/quicklang

(require "scene.rkt")
(require "qr.rkt")

(define (read-syntax path port)
  (define src-lines (port->lines port))
  (define module-datum `(module QRcodeReader-mod "QRcodeReader_ver0.5_.rkt"
                          (main ,@src-lines)
                          )
    )
  (datum->syntax #f module-datum))
(provide read-syntax)

(define-macro (QRcodeReader-module-begin TEXT-EXPR)
  #'(#%module-begin
     (display TEXT-EXPR)
     )
  )
(provide (rename-out [QRcodeReader-module-begin #%module-begin]))

;;main関数
(define (main . text-list)
  (define lst (lister text-list))  ;;QRコードを(0,1)に変換したリスト
  (define ver (ver-check lst))     ;;QRコードのバージョン
  (define correct-lvl (lvl-change (take (format-info-check lst) 2)))  ;;誤り訂正レベル
  (define mask-pattern (take (drop (format-info-check lst) 2) 3))     ;;マスクパターン
  (cond [(= ver -1) "!!Error:BadSyntax!!"]
        [else
         (begin (displayln (list "Version:\t" ver))
                (displayln (list "ErrorCorrect Level:\t" correct-lvl))
                (displayln (list "mask-pattern: " mask-pattern))
                (start lst (make-qr lst ver correct-lvl mask-pattern)))
         ]
        )
  ) 

;;stringからinteger-listへ変換関数
(define (lister text-list)
    (for/list ([text (in-list text-list)]
             #:unless (not (non-empty-string? text)))
    (string-to-num text)
    )
  )
(define (string-to-num text-list)
  (for/list ([text (in-list (string-split text-list))])
    (string->number text)
    )
  
  )

;;読み込んだQRcodeが正しい形式か確認 ;;形式通りなら#t、形式外なら#fを返す関数
(define (scan lst)
  (if (and (scan-01 lst) (scan-square lst))
      (length lst)
      0
      )
  )
(define (scan-01 2D-list)
  (for/and ([lst (in-list 2D-list)])
    (for/and ([num (in-list lst)])
      (or (= num 0) (= num 1))
      )
    )
  )
(define (scan-square 2D-list)
  (define size (length 2D-list))
  (for/and ([lst (in-list 2D-list)])
         (= (length lst) size)
    )
  )

;;形式通りなら型番を、形式外なら-1を返す関数
(define (ver-check lst)
  (define x (scan lst))
  (cond [(= x 21) 1]
        [(= x 25) 2]
        [(= x 41) 6]
        [(= x 45) 7]
        [(= x 73) 14]
        [(= x 101) 21]
        [(= x 177) 40]
        [else -1]
        )
  )

;;二次元リストlstの(x,y)にある数を返す関数
(define (s lst x y)
  (if (and (< x (length lst))
           (< y (length lst)))
      (list-ref (list-ref lst y) x)
      '()
      )
  )

;;二次元リストlstの(x,y-str)から(x,y-fin)までをリスト化して返す関数（y軸で取る）
(define (take-y lst x y-str y-fin)
  (for/fold ([result empty])
            ([i (in-range y-str (+ y-fin 1))])
    (append result (list (s lst x i)))
            )
  )

;;二次元リストlstの(x-str,y)から(x-fin,y)までをリスト化して返す関数（x軸で取る）
(define (take-x lst x-str x-fin y)
  (for/fold ([result empty])
            ([i (in-range x-str (+ x-fin 1))])
    (append result (list (s lst i y)))
            )
  )

;;受け取ったリストlstのn番目を排除したremoved-lstを返す関数
(define (remove-lst lst n)
  (for/list ([removed-lst lst]
             [i (in-naturals 0)]
             #:unless (= i n))
    removed-lst
    )
  )

;;形式情報リストlstに対してマスクをかける関数
(define (format-mask lst)
  (define mask '(1 0 1 0 1 0 0 0 0 0 1 0 0 1 0))
  (map (lambda (a b)
         (if (equal? a b)
             (if (= a 0)
                 1
                 0
                 )
             a
             )
         )
       lst mask
       )
  )

;;QRcodeの形式情報をマスクした上で返す関数
(define (format-info-check lst)
  (define size (- (length lst) 1))
  (define format-info-1
    (append (remove-lst (take-y lst 8 0 7) 6) (reverse (remove-lst (take-x lst 0 8 8) 6)))
    )
  (define format-info-2
    (append (reverse (take-x lst (- size 7) size 8)) (take-y lst 8 (- size 6) size))
    )
  (cond [(not (equal? format-info-1 format-info-2))
         "not-equal" 
         ]
        [else
         (format-mask format-info-1)
         ]
        )
  )

;;誤り訂正レベルを2進数指示子からシンボルに変換
(define (lvl-change lst)
  (cond [(equal? lst '(0 1)) 'L]
        [(equal? lst '(0 0)) 'M]
        [(equal? lst '(1 1)) 'Q]
        [(equal? lst '(1 0)) 'H])
  )

(provide main)

#lang racket

(define test "ThisIsAnApple")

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

(disp-loop test)


(define test-lst '((0 1 0 1 0 0 0 1) (0 1 0 1 0 0 1 0)))

;;与えられた8bitの二次元リストを文字列に変換
(define (8bit->str lst)
  (bytes->string/utf-8 (list->bytes (bytes-lister lst))))
;;与えられた8bitを10進数に変換
(define (8bit-changer lst)
  (for/fold ([result 0])
            ([bit (in-list lst)])
    (+ (* result 2) bit)
    )
  )
;;二次元リスト内の8bitを10進数の一次元リストに変換
(define (bytes-lister lst)
  (for/list ([i (in-list lst)])
    (8bit-changer i)
    )
  )


(8bit->str test-lst)
(disp-loop (8bit->str test-lst))

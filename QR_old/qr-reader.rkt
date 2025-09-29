#lang racket

; 21×21の数字パターンを想定

; (岡野)
; 入力を受け取る

; データが01のみで構成されていることをチェックする
; データが正方形である事をチェックする
; 二次元配列として格納する

;; 以降の処理に,二次元配列が渡される想定

; (加来)
; パターンがQRコードの形式にマッチしているか確認する(左下, 左上, 右上など)
; セグメントの位置を指定する(読みだす順にlistに座標を宣言)

; ----------前処理終了----------

; (佐藤)
; while(最後まで) {
;   指定された座標まで移動する
;   移動したセグメントのデータをリストに格納
;   (+α) 変換の工程を表示する
;   リストに格納したデータを変換する
;}

; データを結合して出力

; --------------------------------------------------

; 制作メモ
; ウィンドウ上の操作
; Esc 動作の終了
; Enter 動作を進める
; ステップ: セクションごとの01変換など複数回実行される処理部分
; RightArrow ステップを進める
; LeftArrow  ステップを戻す
; Space アニメーションを再開/停止する

(define (list-at list i)
  (cond [(or (empty? list) (< i 0)) '()]
        [(= i 0) (car list)]
        [else (list-at (cdr list) (- i 1))]))
(define (get-x pos)
  (first pos))
(define (get-y pos)
  (second pos))

(define (get-value vec2 pos)
  (list-at (list-at list (get-y pos)) (get-x pos)))

; vec2: list<list<int>>
; seg : list<pair(x, y)>
(define (get-segment vec2 seg)
  (define(iter seg res)
    (if (empty? seg)
        res
        (iter (cons (get-value (car seg)) res))))
  (iter seg '()))

(define (number-to-color number)
  (cond [(= number 0) 'white]
        [(= number 1) 'black]
        [(= number 2) 'lightgray]
        [(= number 3 ) 'gray]
        [else 'red]))
(define (color-to-number color)
  (cond [(eq? color 'white)     0]
        [(eq? color 'black)     1]
        [(eq? color 'lightgray) 2]
        [(eq? color 'gray)      3]
        [else -1]))

(define (map-vec2 vec2 f)
  (map (lambda (l) (map f l)) vec2))

(define (gen-iter version)
  (define (iter)
    ; 呼び出すと、次に読むべき座標を返す
    ; とりあえずここにセグメントの情報を埋め込んで動作確認をする.
    'something
    )
  iter)

; versionで指定かsizeで指定か悩み
(define (gen-skipArea [size 21] [version 1])
  (define (iter-x x y)
    (if (not (< x size))
        '()
        (cons
         (cond [(or (= x 6) (= y 6)) true]
               [(and (< x 9) (< y 9)) true]
               [(and (< x 9) (< (- size 9) y)) true]
               [(and (< (- size 9) x) (< y 9)) true]
               [else false])
         (iter-x (+ x 1) y))))
  (define (iter-y y)
    (if (not (< y size))
        '()
        (cons (iter-x 0 y) (iter-y (+ y 1)))))
  (iter-y 0))

(define sample-qr
  (list
   (list 1 1 1 1 1 1 1 0 0 1 1 0 0 0 1 1 1 1 1 1 1)
   (list 1 0 0 0 0 0 1 0 1 1 0 1 1 0 1 0 0 0 0 0 1)
   (list 1 0 1 1 1 0 1 0 0 1 1 0 1 0 1 0 1 1 1 0 1)
   (list 1 0 1 1 1 0 1 0 0 0 1 1 1 0 1 0 1 1 1 0 1)
   (list 1 0 1 1 1 0 1 0 0 1 0 0 0 0 1 0 1 1 1 0 1)
   (list 1 0 0 0 0 0 1 0 1 1 1 1 1 0 1 0 0 0 0 0 1)
   (list 1 1 1 1 1 1 1 0 1 0 1 0 1 0 1 1 1 1 1 1 1)
   (list 0 0 0 0 0 0 0 0 1 0 0 1 1 0 0 0 0 0 0 0 0)
   (list 0 0 0 0 1 1 1 1 0 0 0 0 0 0 1 1 0 0 0 1 0)
   (list 0 1 1 1 0 0 0 1 0 1 0 0 1 1 1 0 0 1 1 0 0)
   (list 0 0 1 0 1 1 1 0 1 1 1 1 1 1 1 0 0 0 1 0 1)
   (list 1 1 0 1 0 0 0 1 0 1 0 0 0 0 1 1 0 1 0 1 1)
   (list 0 1 1 0 1 1 1 0 0 0 1 1 0 1 0 1 1 0 0 0 1)
   (list 0 0 0 0 0 0 0 0 1 0 0 1 1 0 1 1 0 0 1 1 1)
   (list 1 1 1 1 1 1 1 0 1 1 1 1 0 0 1 1 1 0 1 1 0)
   (list 1 0 0 0 0 0 1 0 1 1 1 1 0 0 1 1 1 0 1 1 0)
   (list 1 0 1 1 1 0 1 0 1 1 1 1 0 0 1 0 1 1 0 0 1)
   (list 1 0 1 1 1 0 1 0 1 1 0 0 0 1 1 0 0 1 1 1 1)
   (list 1 0 1 1 1 0 1 0 0 0 0 1 0 0 1 0 0 0 0 0 0)
   (list 1 0 0 0 0 0 1 0 0 1 0 0 1 1 1 1 0 1 0 1 0)
   (list 1 1 1 1 1 1 1 0 0 0 1 1 0 0 1 1 1 0 1 1 1)
   ))

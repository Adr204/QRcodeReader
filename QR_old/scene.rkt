#lang racket
(require 2htdp/image)
(require 2htdp/universe)
(require "utils.rkt")
(require "qr.rkt")

; ==============================
; world (get, set)
; ==============================
(define (w-get-qr-raw w)
  (car w))
(define (w-get-qr w)
  (cadr w))
(define (w-get-cursor w)
  (caddr w))
(define (w-get-phase w)
  (cadddr w))
(define (w-get-step w)
  (cadddr (cdr w)))
(define (w-get w prop)
  (cond [(eq? prop 'qr-raw) (w-get-qr-raw w)]
        [(eq? prop 'qr) (w-get-qr w)]
        [(eq? prop 'cursor) (w-get-cursor w)]
        [(eq? prop 'phase) (w-get-phase w)]
        [(eq? prop 'step) (w-get-step w)]
        ))

(define (w-set w prop value)
  (world (if (eq? prop 'qr-raw)
             value
             (w-get-qr-raw w))
         (if (eq? prop 'qr)
             value
             (w-get-qr w))
         (if (eq? prop 'cursor)
             value
             (w-get-cursor w))
         (if (eq? prop 'phase)
             value
             (w-get-phase w))
         (if (eq? prop 'step)
             value
             (w-get-step w))))

; step周りのデータ保存形式は要調整
; phaseが変化する度に関数再生成でも実用に耐えるか調査
; もし重いようならstep == -1の時にローディング表示でもいい
(define (world qr-data-raw qr cursor phase step)
  (list qr-data-raw qr cursor phase step))

; ============================== 
; cursor, key-config
; ============================== 
(define (apply-op p op)
  (cond [(eq? op 'up)    (add-pos p (make-pos 0 -1))]
        [(eq? op 'left)  (add-pos p (make-pos -1 0))]
        [(eq? op 'down)  (add-pos p (make-pos 0 1))]
        [(eq? op 'right) (add-pos p (make-pos 1 0))]
        [else (displayln (list->string `(,op ": is undefined op.")))p]))

(define (move-cursor w dir)
  (let [(cursor (w-get-cursor w))]
    (w-set w 'cursor (cond [(or (string=? dir "w"))
                            (apply-op cursor 'up)]
                           [(or (string=? dir "a"))
                            (apply-op cursor 'left)]
                           [(or (string=? dir "s"))
                            (apply-op cursor 'down)]
                           [(or (string=? dir "d"))
                            (apply-op cursor 'right)]
                           [else (begin (displayln "Unbounding key pressed.")
                                        (w-get-cursor w))]))))

(define (key-control w k)
  (cond [(key=? k "escape") w]
        [(key=? k " ") (displayln (get-qr-mode w))
                       (displayln (get-qr-data-length w))
                       w]
        [(key=? k "\r") (displayln "Enter") (flip w)]
        
        [(key=? k "down")  (let [(new (step-prev w))]
                             (displayln (get-qr-segment-data new 24)) new)]
        [(key=? k "up") (let [(new (step-next w))]
                             (displayln (get-qr-segment-data new 24)) new)]
        
        [(key=? k "left")  (let [(new (step-prev w))]
                             (displayln (get-qr-segment-data new)) new)]
        [(key=? k "right") (let [(new (step-next w))]
                             (displayln (get-qr-segment-data new)) new)]
        [(key=? k "0") (w-set w 'qr (apply-mask (w-get-qr w) '(0 0 0)))]
        [(key=? k "1") (w-set w 'qr (apply-mask (w-get-qr w) '(0 0 1)))]
        [(key=? k "2") (w-set w 'qr (apply-mask (w-get-qr w) '(0 1 0)))]
        [(key=? k "3") (w-set w 'qr (apply-mask (w-get-qr w) '(0 1 1)))]
        [(key=? k "4") (w-set w 'qr (apply-mask (w-get-qr w) '(1 0 0)))]
        [(key=? k "5") (w-set w 'qr (apply-mask (w-get-qr w) '(1 0 1)))]
        [(key=? k "6") (w-set w 'qr (apply-mask (w-get-qr w) '(1 1 0)))]
        [(key=? k "7") (w-set w 'qr (apply-mask (w-get-qr w) '(1 1 1)))]
        [else (move-cursor w k)]))

; 仮置き
(define (flip w)
  (let [(cursor (w-get w 'cursor))
        (qr (w-get w 'qr))]
    (let [(qr-data (qr-get qr 'data))]
      (let [(v (vec2-at qr-data cursor))]
        (vec2-set! (qr-get (w-get w 'qr) 'data)
                   (get-x cursor)
                   (get-y cursor)
                   (if (= v 0) 1 0))
        w))))


(define (high-light w positions)
  (let [(qr (w-get w 'qr))]
    (let [(qr-data (qr-get qr 'data))]
      (define (iter ps)
        (if (empty? ps)
            0
            (begin (vec2-set! (qr-get (w-get w 'qr) 'data)
                              (get-x (car ps))
                              (get-y (car ps))
                              (+ (vec2-at qr-data (car ps)) 2))
                   (iter (cdr ps)))))
      (iter positions)
      w)))

; ==============================
; step, display系
; ==============================
; fs : 適用する関数のlist
; 今はpositions(座標のリスト)
(define (make-step fs)
  ; (displayln (list -1 (length fs) fs))
  (list 0 fs))

(define (step-get-current step) (car step))
(define (step-get-positions step) (cadr step))
(define (step-set step n)
  (cons n (cdr step)))

; 最初に全部発行しちゃって最大値と現在値で管理
;(define (apply-step step)
;  (let [(fs (step-get-functions step))
;        (at (step-get-current   step))]
;    (define (iter fs at)
;      (if (or (empty? fs) (<= at 0))
;          
;          ((car fs) (iter (cdr fs) (- at 1))))
;      )
;    (iter fs at)))

; モード指示子
(define (get-qr-mode w)
  (let [(mode (list-ref (get-segment w 0 4) 0))]
    (cond [(equal? mode '(0 0 0 1)) '数字モード]
          [(equal? mode '(0 0 1 0)) '英数字モード]
          [(equal? mode '(0 1 0 0)) '8bitモード]
          [(equal? mode '(1 0 0 0)) '漢字モード]
          [else 'undefined-mode])))

; 文字数指示子(max-step)
(define (get-qr-data-length w)
  (8bit-changer (list-ref (get-segment w 4 8) 0)))
  
; 文字データ取得
(define (get-qr-segment-data w [read-size 8])
  (let [(ps (get-positions w 12 read-size (min (get-qr-data-length w)
                                               (step-get-current (w-get w 'step)))))]
    (high-light w (last ps))
    (displayln ps)
    (let [(segments (get-value-by-positions w ps))]
      (displayln segments)
      ; (displayln (list (last segments)
      ;                 " -> "
      ;                 (8bit->str (list (last segments)))))
      (8bit->str segments))))

; from-to の値を取得.
(define (get-segment w from n [repeat 1])
  (get-value-by-positions w (get-positions w from n repeat)))

(define (get-value-by-positions w ps)
  (let [(qr-data (qr-get (w-get w 'qr) 'data))]
    (define (iter ps res)
      (if (empty? ps)
          (reverse res)
          (iter (cdr ps) (cons (if (even? (vec2-at qr-data (car ps))) 0 1) res))))
    (define (iter-seg pss res)
      (if (empty? pss)
          (reverse res)
          (iter-seg (cdr pss) (cons (iter (car pss) '()) res))))
  (iter-seg ps '())))

(define (get-positions w from n repeat)
  (let [(qr (w-get w 'qr))
        (step (w-get w 'step))]
    (let [(qr-data (qr-get qr 'data))
          (positions (step-get-positions step))]
      (define (iter ps res)
        (if (empty? ps)
            (reverse res)
            (iter (cdr ps)
                  (cons (car ps) res))))
      (define (iter-seg ps i res)
        (if (or (empty? ps) (= i 0))
            (reverse res)
            (iter-seg (drop ps n) (- i 1)
                      (cons (iter (take ps n) '()) res))))
      (iter-seg (drop positions from) repeat '()))))

; すごい
; (define (step-apply-op ) 0)

; 最大最小チェックが出来てない -> dekita
(define (step-add w n)
  (let [(step (w-get w 'step))]
    (w-set w 'step (step-set step
                             (max 1 (+ (step-get-current step) n))))))
(define (step-next w)
  (step-add w 1))
(define (step-prev w)
  (step-add w -1))

; ==============================
; 描画
; ==============================
; 描画の最小単位
(define (pixel size color [style "solid"])
  (rectangle size size style color))

(define DEFAULT-SIZE 20)
(define (draw-scene w)
  (draw-cursor w (draw-qr w SCENE)))

(define (draw-pixel x y color scene)
  (let [(pad (/ DEFAULT-SIZE 2))]
    (place-image (pixel DEFAULT-SIZE color)
                 (+ (* x DEFAULT-SIZE) pad)
                 (+ (* y DEFAULT-SIZE) pad)
                 scene)))
(define (draw-cursor w scene)
  (let [(cursor (w-get-cursor w))]
    (draw-pixel (get-x cursor)
                (get-y cursor)
                "aqua" scene)))

(define (draw-qr w scene)
  (let [(qr-data (qr-get (w-get w 'qr) 'data))
        (f (lambda (v x y prev-scene)
             (draw-pixel x y (choose-color v) prev-scene)))]
    (vec2-reduce qr-data f scene)))

(define (choose-color v)
  (cond [(= v 0) "white"]
        [(= v 1) "black"]
        [(= v 2) "gray"]
        [(= v 3) "lightgray"]
        [else "red"]))
  
(define SCENE (empty-scene 10 10 "red"))
(define (scene-resize size)
  (set! SCENE
        (empty-scene (* size DEFAULT-SIZE) (* size DEFAULT-SIZE) "black")))
; (scene-resize 21)

; phase案
; 0 自由にデータ変更可能(qr-rawの変更)
; 1~ 自動○○系
; 1 形式識別
; 2 マスク処理
; 3 誤り検出
; 4 step毎の変換処理,出力

; 形式チェック後が受け渡される
; リロード用に形式チェックとかを関数として分けておきたい
(define (start qr-data-raw qr)
  ;(displayln qr-data-raw)
  ;(displayln qr)
  (scene-resize (qr-get qr 'size))
  (big-bang
   (world qr-data-raw qr (make-pos 0 0) 0 (make-step (get-steps qr)))
   (to-draw draw-scene)
   (on-key key-control)))

(provide start)
;           ; step別の処理部分(今は座標表示だけ)
;          (cons (lambda (v) (begin (displayln "") v))
;                (map (lambda (p) (lambda (v) (begin (display p) v)))
;                     (get-steps version))))

(define (show-mask-pattern)
  (let [(dummy (vec2->list (make-vec2 21 0)))]
    (start dummy (make-qr dummy 1 'L '(0 0 0)))))

; @TODO
; do, undo処理の試用を固める -> 最大何個の操作を保持するか, phaseを跨いでも良いかなど
; readerとの連携を取る -> 入力をどうするか(手打ちか,モードを指定して文字入力を許可するか)
; animationの為のphase変更処理を作成する
; 全体的なリファクタリングをする

; 全体的な流れ
; 入力受け取り
; 形式チェック
; qr化(#t #fに変換, version/size情報付加)
; start関数へ

; 以降データ処理へ

; 1. edit
; cursorを操作して入力データを変更する
; debug用にマスク適用前後の確認, 各パターンの位置を強調表示する等の機能も盛り込めたらなと

; 2. check&apply-mask
; データ欠損部を確定させ,型チェック等の処理へ入る
; その後マスクを適用させる

; 3. read
; RS-block毎にデータを読み出し,REPLへ出力していく
; アニメーションする
; 色々未実装

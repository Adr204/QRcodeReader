#lang br/quicklang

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

(define (checkall matrix size)
  (define template '((1 1 1 1 1 1 1)
                     (1 0 0 0 0 0 1)
                     (1 0 1 1 1 0 1)
                     (1 0 1 1 1 0 1)
                     (1 0 1 1 1 0 1)
                     (1 0 0 0 0 0 1)
                     (1 1 1 1 1 1 1)))

  (define (check x y)
  (define loop-count 7)
  (for/and ([i loop-count])
    (displayln "")
    (for/and ([j loop-count])
      (display (list-ref (list-ref matrix (+ i x)) (+ j y)))
      (display " ")
      (equal? (list-ref (list-ref matrix (+ i x)) (+ j y))
              (list-ref (list-ref template i) j)))))

  (and (check 0 0)
  (check 0 (- size 7))
  (check (- size 7) 0))
   
)

(define (readrectup matrix x y)

  (define (getpointup x y)
    (for/fold ([result '()])
              ([i (in-range 0 4)])
     (append result (list
                     (list x (- y i))
                     (list (- x 1) (- y i))
                     ))))
  
  (for/fold ([result '()])
            ([i (getpointup x y)])
    (append result (list (list-ref
                          (list-ref matrix (list-ref i 1))
                                            (list-ref i 0))))
    )
  ;(display (getpointup x y))
  )

(define (readrectdown matrix x y)

 (define (getpointdown x y)
   (for/fold ([result '()])
             ([i (in-range 0 4)])
     (append result (list
                     (list x (+ y i))
                     (list (- x 1) (+ y i))
                     ))))
  
  (for/fold ([result '()])
            ([i (getpointdown x y)])
    (append result (list (list-ref
                          (list-ref matrix (list-ref i 1))
                          (list-ref i 0)))))
  
  ;(display (getpointdown x y))
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (readwithskip matrix x y)

  (define (getpointup x y)
    (for/fold ([result '()])
              ([i (in-range 0 4)])
     (append result (list
                     (list x (- y i))
                     (list (- x 1) (- y i))
                     ))))
  
  (for/fold ([result '()])
            ([i (getpointup x y)])
    (append result (list (list-ref
                          (list-ref matrix (list-ref i 1))
                                            (list-ref i 0))))
    )
  ;(display (getpointup x y))
  )

;;(checkall sample-qr 21)
(readrectup sample-qr 20 20)
;(displayln "")
(readrectdown sample-qr 20 17)


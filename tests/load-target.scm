; load 先のファイル

(define loaded-value 41)

(define (loaded-inc x)
  (+ x loaded-value))

loaded-value

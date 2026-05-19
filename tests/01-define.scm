; define と参照

(define x 10)
(case "variable define" x 10)

(define (add2 n) (+ n 2))
(case "function define" (add2 3) 5)

(define y (+ x 5))
(case "define with expression" y 15)

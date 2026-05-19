; lambda とクロージャ

(define make-adder
  (lambda (x)
    (lambda (y) (+ x y))))

(case "lambda closure" ((make-adder 3) 4) 7)
(case "higher order" ((lambda (f) (f 5)) (lambda (n) (+ n 1))) 6)
(case "variadic lambda" ((lambda xs (length xs)) 1 2 3) 3)

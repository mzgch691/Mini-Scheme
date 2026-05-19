; let / let* / letrec / named let

(case "let" (let ([x 1] [y 2]) (+ x y)) 3)
(case "let*" (let* ([x 1] [y (+ x 2)]) y) 3)

(case "named let"
      (let loop ([n 5] [acc 0])
        (if (= n 0)
            acc
            (loop (- n 1) (+ acc n))))
      15)

(case "letrec mutual recursion"
      (letrec ([even?
                (lambda (n)
                  (if (= n 0)
                      #t
                      (odd? (- n 1))))]
               [odd?
                (lambda (n)
                  (if (= n 0)
                      #f
                      (even? (- n 1))))])
        (even? 10))
      #t)

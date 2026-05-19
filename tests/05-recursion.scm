; 再帰

(define (fact n)
  (if (= n 0)
      1
      (* n (fact (- n 1)))))

(case "factorial" (fact 5) 120)

(define (fib n)
  (if (< n 2)
      n
      (+ (fib (- n 1))
         (fib (- n 2)))))

(case "fibonacci" (fib 6) 8)

; begin と set!

(define counter 0)

(case "begin sequencing"
      (begin
        (set! counter (+ counter 1))
        (set! counter (+ counter 2))
        counter)
      3)

(case "set persists" counter 3)

(define lst (list 1 2 3))
(set-car! lst 9)
(case "set-car-simple" lst (list 9 2 3))

(define lst2 (list 4 5 6))
(set-cdr! lst2 (list 7))
(case "set-cdr-replace-tail" lst2 (list 4 7))

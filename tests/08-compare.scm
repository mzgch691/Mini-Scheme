; 比較

(case "eq? symbols" (eq? 'a 'a) #t)
(case "neq?" (neq? 'a 'b) #t)
(case "equal? lists" (equal? '(1 2) '(1 2)) #t)
(case "boolean? true" (boolean? #t) #t)
(case "boolean? list" (boolean? '(1 2)) #f)

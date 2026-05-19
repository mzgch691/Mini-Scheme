; リスト操作

(case "cons/car" (car (cons 1 2)) 1)
(case "cdr" (cdr (cons 1 2)) 2)
(case "list" (list 1 2 3) (1 2 3))
(case "append" (append '(1 2) '(3 4)) (1 2 3 4))
(case "length" (length '(1 2 3 4)) 4)
(case "null?" (null? '()) #t)
(case "pair?" (pair? (cons 1 2)) #t)
(case "list?" (list? (cons 1 2)) #f)
(case "memq" (memq 'b '(a b c)) (b c))
(case "last" (last '(a b c)) c)

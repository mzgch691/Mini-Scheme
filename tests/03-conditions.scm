; 条件分岐

(case "if true" (if #t 1 2) 1)
(case "if false" (if #f 1 2) 2)
(case "cond branch" (cond [(> 2 1) 10] [else 20]) 10)
(case "cond with multiple body" (cond [(> 2 1) 1 2] [else 3]) 2)
(case "and all true" (and #t 1 2) 2)
(case "or returns first truthy" (or #f 0 3) 0)
(case "or all false" (or #f #f) #f)

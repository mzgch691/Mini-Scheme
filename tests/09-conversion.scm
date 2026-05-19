; 文字列・記号・数値変換

(case "symbol->string" (symbol->string 'alpha) "alpha")
(case "string->symbol" (string->symbol "beta") beta)
(case "string->number" (string->number "123") 123)
(case "number->string" (number->string 456) "456")
(case "procedure? primitive" (procedure? +) #t)

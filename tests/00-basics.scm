; 基本値の確認

(case "number literal" 42 42)
(case "boolean true" #t #t)
(case "boolean false" #f #f)
(case "string literal" "abc" "abc")
(case "symbol literal" 'hello hello)
(case "empty list" '() ())
(case "quoted list" '(1 2 3) (1 2 3))

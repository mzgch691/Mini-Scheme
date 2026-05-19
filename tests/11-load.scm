; load

(case "load file" (load "tests/load-target.scm") 41)
(case "loaded variable" loaded-value 41)
(case "loaded function" (loaded-inc 1) 42)

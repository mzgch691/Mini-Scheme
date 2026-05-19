; quote

(case "quote symbol" (quote x) x)
(case "quote list" (quote (1 2 3)) (1 2 3))
(case "nested quote" (quote (a (b c) d)) (a (b c) d))

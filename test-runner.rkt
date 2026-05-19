#lang racket

(provide test
         test-all)

(require racket/file
         racket/port
         racket/match
         racket/list
         "eval5-a.rkt")

(define (printfln fmt . args)
  (apply printf (string-append fmt "\n") args))

(define (fmt-result idx name ok expected got)
  (if ok
      (printfln "case ~a ~a success" idx name)
      (printfln "case ~a ~a FAIL: expected ~v got ~v" idx name expected got)))

(define (resolve-test-path filepath)
  (define direct (build-path (current-directory) filepath))
  (if (file-exists? direct)
      direct
      (let ([nested (build-path (current-directory) "tests" filepath)])
        (if (file-exists? nested)
            nested
            direct))))

(define (normalize-value v)
  (cond
    [(mpair? v)
     (cons (normalize-value (mcar v))
           (normalize-value (mcdr v)))]
    [(pair? v)
     (cons (normalize-value (car v))
           (normalize-value (cdr v)))]
    [else v]))

(define (test-equal? got expected)
  (equal? (normalize-value got)
          (normalize-value expected)))

(define (run-top-form env form)
  (eval-top form env))

(define ordered-test-files
  '("tests/00-basics.scm"
    "tests/01-define.scm"
    "tests/02-lambda.scm"
    "tests/03-conditions.scm"
    "tests/04-let.scm"
    "tests/05-recursion.scm"
    "tests/06-begin-set.scm"
    "tests/07-list.scm"
    "tests/08-compare.scm"
    "tests/09-conversion.scm"
    "tests/10-quote.scm"
    "tests/11-load.scm"))

(define (test filepath)
  ;; The test file should contain Mini-Scheme top-level forms and case forms.
  ;;   (define x 1)
  ;;   (case "name" (+ x 2) 3)
  (let* ([env (make-genv)]
         [full (resolve-test-path filepath)])

    (with-handlers ([exn:fail? (lambda (e)
                                  (printfln "ERROR opening ~a: ~a" filepath (exn-message e)))])
      (call-with-input-file full
        (lambda (in)
          (let loop ([idx 0] [case-idx 0])
            (define form (read in))
            (cond
              [(eof-object? form)
               (printfln "Done.")]
              [else
               (match form
                 [(list 'case name expr expected)
                  (with-handlers ([exn:fail? (lambda (e)
                                               (printfln "case ~a ~a ERROR: ~a"
                                                         (add1 case-idx)
                                                         name
                                                         (exn-message e)))])
                    (let ([got (run-top-form env expr)])
                      (fmt-result (add1 case-idx)
                                  name
                                  (test-equal? got expected)
                                  expected
                                  got)))
                  (loop (add1 idx) (add1 case-idx))]
                 [_
                  (with-handlers ([exn:fail? (lambda (e)
                                               (printfln "top-level ~a ERROR: ~a"
                                                         (add1 idx)
                                                         (exn-message e)))])
                    (run-top-form env form))
                  (loop (add1 idx) case-idx)])])))))))

(define (test-all)
  (for ([filepath ordered-test-files])
    (printfln "=== ~a ===" filepath)
    (test filepath)))

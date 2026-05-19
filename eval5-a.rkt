#lang racket

;;テスト用
(provide eval-top
         make-genv
         genv
         repl)

(struct closure (arg body env))

(struct primitive (name proc arity))

(define (eval-top exp env)
  (match exp
    [`(load ,path)
     (unless (string? path)
       (error "load path must be string" path))
     (call-with-input-file path
       (lambda (in)
         (let loop ([last-val (void)])
           (define top-form (read in))
           (if (eof-object? top-form)
               last-val
               (loop (eval-top top-form env))))))]
    [`(define ,@_) (eval-define exp env)]
    [_ (eval-exp exp env)]))

(define (eval-define exp env)
  (match exp
    [`(define (,fun ,@var*) ,@body)
        (unless (symbol? fun)
          (error "function name must be symbol" fun))
        (when (null? body)
          (error "function body needs at least one expression" exp))
        (hash-set! (car env) fun (closure var* body env))]
    [`(define ,var ,exp)
        (unless (symbol? var)
          (error "define variable must be symbol" var))
        (hash-set! (car env) var (eval-exp exp env))]
    [_ (error "invalid define exp" exp)]))

(define (eval-exp exp env)
  (match exp
    [v #:when (const? v) v]
    [x #:when (symbol? x) (lookup-env env x)]
    [`(lambda ,arg ,@body) (closure arg body env)]
    [`(quote ,s-exp) s-exp]
    [`(set! ,var ,exp) (set-var! env var (eval-exp exp env))]
    [`(let ,var ,bindings ,@body) #:when (symbol? var) (eval-named-let var bindings body env)]
    [`(let ,bindings ,@body) (eval-let bindings body env)]
    [`(let* ,bindings ,@body) (eval-let* bindings body env)]
    [`(letrec ,bindings ,@body) (eval-letrec bindings body env)]
    [`(if ,exp1 ,exp2 ,exp3)
        (if (eval-exp exp1 env)
            (eval-exp exp2 env)
            (eval-exp exp3 env))]
    [`(if ,exp1 ,exp2)
        (if (eval-exp exp1 env)
            (eval-exp exp2 env)
            (void))]
    [`(cond ,@exp+*) (eval-cond exp+* env)]
    [`(and ,@exp*) (eval-and exp* env)]
    [`(or ,@exp*) (eval-or exp* env)]
    [`(begin ,@exp*) (eval-begin exp* env)]
    [`(do ,bindings ,exit ,@body) (eval-do bindings exit body env)]
    [`(,_ ,@_)
     (match (eval-exp* exp env)
       [`(,fun ,@args) (apply-fun fun args)]
       [_ (error "invalid function call" exp)])]
    [_ (error "invalid expression" exp)]))

(define (eval-body body env)
  (when (null? body)
    (error "body needs at least one expression"))
  (match (car body)
    [`(define ,@_)
        (eval-define (car body) env)
        (eval-body (cdr body) env)]
    [_ (eval-begin body env)]))

(define (const? x)
  (or (number? x) (boolean? x) (string? x) (null? x)))

(define (lookup-env env var)
  (let loop ((es env))
    (cond
      ((null? es) (error "undefined variable" var))
      (else
       (let ((h (car es)))
         (if (hash-has-key? h var)
             (hash-ref h var)
             (loop (cdr es))))))))

(define (set-var! env var val)
  (let loop ((es env))
    (cond
      ((null? es) (error "undefined variable" var))
      (else
       (let ((h (car es)))
         (if (hash-has-key? h var)
             (begin (hash-set! h var val) (void))
             (loop (cdr es))))))))

(define (check-bindings bindings)
  (unless (and (list? bindings)
               (for/and ((b bindings)) (and (list? b) (= (length b) 2))))
    (error "invalid bindings" bindings)))

(define (extract-bindings bindings)
  (values (map car bindings) (map cadr bindings)))

(define (eval-let bindings body env)
  (check-bindings bindings)
  (let-values (((vars exps) (extract-bindings bindings)))
    (let ((vals (eval-exp* exps env)))
      (eval-body body (extend-env env vars vals)))))
  
(define (eval-named-let name bindings body env)
  (check-bindings bindings)
  (let-values (((vars exps) (extract-bindings bindings)))
    (let ((vals (eval-exp* exps env)))
      (let ((env* (extend-env env (cons name vars) (cons #f vals))))
        (let ((loop-closure (closure vars body env*)))
          (set-var! env* name loop-closure)
          (eval-body body env*))))))

(define (eval-let* bindings body env)
  (check-bindings bindings)
  (let loop ([remaining bindings] [env* env])
    (cond [(null? remaining)
           (eval-body body env*)]
          [else
           (let* ([binding (car remaining)]
                  [var (car binding)]
                  [exp (cadr binding)]
                  [val (eval-exp exp env*)])
             (loop (cdr remaining) (extend-env env* (list var) (list val))))])))

(define (eval-letrec bindings body env)
  (check-bindings bindings)
  (let-values (((vars exps) (extract-bindings bindings)))
    (let ((env* (extend-env env vars (make-list (length vars) #f))))
      (for ([var vars] [exp exps])
        (set-var! env* var (eval-exp exp env*)))
      (eval-body body env*))))

(define (eval-cond exp+* env)
  (cond [(null? exp+*) (error "no expression")]
        [else
          (match (car exp+*)
            [`(else ,@exp+)
              (when (null? exp+) (error "cond needs at least one expression"))
              (if (null? (cdr exp+*))
                  (eval-begin exp+ env)
                  (error "else must be last" exp+*))]
            [`(,exp ,@exp+)
              (when (null? exp+) (error "cond needs at least one expression"))
              (if (eval-exp exp env)
                  (eval-begin exp+ env)
                  (eval-cond (cdr exp+*) env))]
            [_ (error "invalid cond clause" (car exp+*))])]))

(define (eval-and exp* env)
  (cond [(null? exp*) #t]
        [(null? (cdr exp*)) (eval-exp (car exp*) env)]
        [else (let ((v (eval-exp (car exp*) env)))
                (if v
                    (eval-and (cdr exp*) env)
                    #f))]))

(define (eval-or exp* env)
  (cond [(null? exp*) #f]
        [(null? (cdr exp*)) (eval-exp (car exp*) env)]
        [else (let ((v (eval-exp (car exp*) env)))
                (if v
                    v
                    (eval-or (cdr exp*) env)))]))

(define (eval-begin exp* env)
  (cond [(null? exp*) #f]
        [(null? (cdr exp*)) (eval-exp (car exp*) env)]
        [else (eval-exp (car exp*) env)
              (eval-begin (cdr exp*) env)]))

(define (eval-do bindings exit body env)
  (unless (and (list? bindings)
               (for/and ([b bindings])
                 (and (list? b) (= (length b) 3))))
    (error "invalid do bindings" bindings))
  (unless (and (list? exit)
               (pair? exit))
    (error "invalid do exit clause" exit))
  (let* ([vars (map car bindings)]
         [init-exps (map cadr bindings)]
         [update-exps (map caddr bindings)]
         [loop-env (extend-env env vars (eval-exp* init-exps env))]
         [test-exp (car exit)]
         [result-exps (cdr exit)])
    (let loop ([env* loop-env])
      (if (eval-exp test-exp env*)
          (if (null? result-exps)
              (void)
              (eval-begin result-exps env*))
          (begin
            (eval-body body env*)
            (let ([update-vals (eval-exp* update-exps env*)])
              (for ([var vars] [val update-vals])
                (set-var! env* var val)))
            (loop env*))))))

(define (eval-exp* exp* env)
  (map (lambda (exp) (eval-exp exp env)) exp*))

(define (apply-fun fun args)
  (cond [(primitive? fun)
          (cond [(or (eq? (primitive-arity fun) 'variadic)
                     (= (length args) (primitive-arity fun)))
                        (apply (primitive-proc fun) args)]
                [else
                  (error "arity mismatch" (primitive-name fun))])]
        [(closure? fun)
         　(let-values (((var* val*) (make-bind (closure-arg fun) args)))
           　(eval-body (closure-body fun)
                      　(extend-env (closure-env fun) var* val*)))]
        [else
         (error "not a function" fun)]))

(define (make-bind var* val*)
  (cond [(symbol? var*)
          (values (list var*) (list val*))]
        [(list? var*)
          (if (= (length var*) (length val*))
              (values var* val*)
              (error "arity mismatch" var*))]
        [(pair? var*)
          (let loop ([rev-fixed '()] [rest var*])
            (cond
              [(symbol? rest)
               (let* ([fixed (reverse rev-fixed)]
                      [n (length fixed)])
                 (if (<= n (length val*))
                     (values (append fixed (list rest))
                             (append (take val* n) (list (drop val* n))))
                     (error "arity mismatch" var*)))]
              [(pair? rest)
               (loop (cons (car rest) rev-fixed) (cdr rest))]
              [else
               (error "invalid parameter list" var*)]))]
        [else
          (error "invalid parameter list" var*)]))

(define (extend-env env var* val*)
  (let ((h (make-hash)))
    (for ([var var*] [val val*])
      (hash-set! h var val))
    (cons h env)))

(define primitives
  (list (primitive 'number? number? 1)
        (primitive '+ + 'variadic)
        (primitive '- - 'variadic)
        (primitive '* * 'variadic)
        (primitive '/ / 'variadic)
        (primitive '= = 2)
        (primitive '< < 2)
        (primitive '<= <= 2)
        (primitive '> > 2)
        (primitive '>= >= 2)
        (primitive 'null? null? 1)
        (primitive 'pair? pair? 1)
        (primitive 'list? list? 1)
        (primitive 'symbol? symbol? 1)
        (primitive 'car car 1)
        (primitive 'cdr cdr 1)
        (primitive 'cons cons 2)
        (primitive 'list list 'variadic)
        (primitive 'length length 1)
        (primitive 'memq memq 2)
        (primitive 'last last 1)
        (primitive 'append append 'variadic)
        (primitive 'set-car! set-mcar! 2)
        (primitive 'set-cdr! set-mcdr! 2)
        (primitive 'boolean? boolean? 1)
        (primitive 'not not 1)
        (primitive 'string? string? 1)
        (primitive 'string-append string-append 'variadic)
        (primitive 'symbol->string symbol->string 1)
        (primitive 'string->symbol string->symbol 1)
        (primitive 'string->number string->number 1)
        (primitive 'number->string number->string 1)
        (primitive 'procedure? (lambda (x) (or (primitive? x) (closure? x))) 1)
        (primitive 'eq? eq? 2)
        (primitive 'neq? (lambda (x y) (not (eq? x y))) 2)
        (primitive 'equal? equal? 2)))

(define (make-genv)
  (let ([env (list (make-hash))])
    (for ([p primitives])
      (hash-set! (last env) (primitive-name p) p))
    env))

(define genv (make-genv))

(define (repl)
  (let loop ()
    (with-handlers ([exn:fail?
                     (lambda (err)
                       (eprintf "Error: ~A~n" (exn-message err))
                       (loop))])
      (display ">> ")
      (let ((exp (read)))
        (cond ((eof-object? exp) 'bye)
              (else
               (displayln (eval-top exp genv))
               (loop)))))))
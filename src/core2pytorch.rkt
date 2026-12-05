#lang racket
(require "imperative.rkt")
(provide pytorch-supported core->pytorch pytorch-header)

(define pytorch-supported
  (supported-list
    (invert-op-proc
      (curry set-member?
        '(fdim exp1 isnormal nearbyint fma cbrt tgamma remainder round erf
          array dim size ref for for* tensor tensor*)))
    (curry set-member? '(TRUE FALSE INFINITY NAN PI E))
    (curry set-member? '(binary32 binary64))
    (curry equal? 'nearestEven)
    #f))

(define pytorch-reserved     ; Language-specific reserved names (avoid name collision)
  '(False None True and as assert break class continue def del
    elif else except finally for from global if import in is
    lambda nonlocal not or pass raise return try while with yield torch))

(define pytorch-header
  (const "import torch\n\n"))

(define (precision->pytorch-dtype precision)
  (match precision
    ['binary32 "torch.float32"]
    ['binary64 "torch.float64"]))

(define (numeric-constant->pytorch value ctx)
  (format "torch.tensor(~a, dtype=~a)"
          value
          (precision->pytorch-dtype (ctx-lookup-prop ctx ':precision))))

(define (logical-operator->pytorch op identity args)
  (for/fold ([result identity]) ([arg (in-list args)])
    (format "torch.logical_~a(~a, ~a)" op result arg)))

(define (operator->pytorch op args ctx)
  (match (cons op args)
    [(list 'fabs a) (format "torch.abs(~a)" a)]
    [(list 'if c t f) (format "torch.where(~a, ~a, ~a)" c t f)]
    [(list 'not a) (format "torch.logical_not(~a)" a)]
    [(list 'and args ...)
     (logical-operator->pytorch "and" "torch.tensor(True)" args)]
    [(list 'or args ...)
     (logical-operator->pytorch "or" "torch.tensor(False)" args)]
    [(list '+ a b) (format "(~a + ~a)" a b)]
    [(list '- a b) (format "(~a - ~a)" a b)]
    [(list '* a b) (format "(~a * ~a)" a b)]
    [(list '/ a b) (format "(~a / ~a)" a b)]
    [(list '- a) (format "(-~a)" a)]
    [_ (format "torch.~a(~a)" op (string-join args ", "))]))

(define (constant->pytorch x ctx)
  (match x
    ['TRUE "torch.tensor(True)"]
    ['FALSE "torch.tensor(False)"]
    ['PI (numeric-constant->pytorch "torch.pi" ctx)]
    ['E (numeric-constant->pytorch "torch.e" ctx)]
    ['INFINITY (numeric-constant->pytorch "torch.inf" ctx)]
    ['NAN (numeric-constant->pytorch "torch.nan" ctx)]
    [(? hex?)
     (numeric-constant->pytorch (real->double-flonum (hex->racket x)) ctx)]
    [(? number?) (numeric-constant->pytorch x ctx)]))

(define declaration->pytorch
  (case-lambda
    [(var ctx)
     (define prec (ctx-lookup-prop ctx ':precision))
     (format "~a = ~a" var
       (match prec
         ['binary64 "torch.tensor(0.0, dtype=torch.float64)"]
         ['binary32 "torch.tensor(0.0, dtype=torch.float32)"]
         ['boolean "torch.tensor(True)"]))]
    [(var val ctx)
     (format "~a = ~a" var val)]))

(define (assignment->pytorch var val ctx)
  (format "~a = ~a" var val))

(define (round->pytorch expr ctx)
  (format "(~a).to(dtype=~a)"
          expr
          (precision->pytorch-dtype (ctx-lookup-prop ctx ':precision))))

(define (implicit-round->pytorch op arg arg-ctx ctx)
  (define prec (ctx-lookup-prop ctx ':precision))
  (define arg-prec (ctx-lookup-prop arg-ctx ':precision))
  (if (and (set-member? '(+ - * /) op)
           (> (precision-rank prec) (precision-rank arg-prec)))
      (round->pytorch arg ctx)
      arg))

(define (precision-rank precision)
  (match precision
    ['binary32 32]
    ['binary64 64]
    [_ 0]))

(define (program->pytorch name args arg-ctxs body ret ctx used-vars)
  (format "def ~a(~a):\n~a\treturn ~a\n" name
          (string-join args ", ") body ret))

; use torch.where instead of if/else
(define-expr-visitor imperative-visitor pytorch-visitor
  [(visit-if vtor cond ift iff #:ctx ctx)
   (define-values (cond* _) (visit/ctx vtor cond ctx))
   (define-values (ift* ift-ctx) (visit/ctx vtor ift ctx))
   (define-values (iff* iff-ctx) (visit/ctx vtor iff ctx))
   (values (compile-operator 'if (list cond* ift* iff*) ctx)
           ift-ctx)])

(define core->pytorch
  (make-imperative-compiler "pytorch"
    #:infix-ops '(+ - * / == != < > <= >=)
    #:operator operator->pytorch
    #:constant constant->pytorch
    #:declare declaration->pytorch
    #:assign assignment->pytorch
    #:program program->pytorch
    #:flags '(colon-instead-of-brace
              no-parens-around-condition
              use-elif
              boolean-ops-use-name
              round-after-operation)
    #:visitor pytorch-visitor
    #:round round->pytorch
    #:implicit-round implicit-round->pytorch
    #:reserved pytorch-reserved
  ))

(define-compiler '("pytorch") pytorch-header core->pytorch (const "") pytorch-supported)

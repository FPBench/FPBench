
#lang racket

(require generic-flonum json)
(require "test-common.rkt" "../src/core2pytorch.rkt" "../src/evaluator.rkt")

(define (compile->pytorch prog ctx type test-file)
  (call-with-output-file test-file #:exists 'replace
    (λ (p)
      (define args
        (match prog
          [(list 'FPCore (list args ...) rest ...) args]
          [(list 'FPCore name (list args ...) rest ...) args]))

      (define inputs
        (for/list ([arg (in-list args)]
                   [i (in-naturals 0)])
          (define precision
            (match arg
              [(list '! props ... name)
               (dict-ref
                (apply hash-set* (hash) props)
                ':precision
                type)]
              [_ type]))

          (format
           "torch.tensor(float(args[~a]), dtype=~a)"
           i
           (precision->pytorch-dtype precision))))

      (fprintf p
               "import sys\n~a~a\n\n"
               (pytorch-header)
               (core->pytorch prog "f"))

      (fprintf p "def evaluate(args):\n")
      (fprintf p "\treturn f(~a)\n"
               (string-join inputs ", "))))

  (define response
    (python-request
     (hasheq 'command "LOAD"
             'file (path->string
                    (path->complete-path test-file)))))

  (unless (equal? response "OK")
    (error 'compile->pytorch "Failed to load: ~a" response))

  test-file)

; Define persistent Python subprocess and communication ports
; This drastically reduces testing time, as PyTorch is only imported once instead
; of being imported thousands of times
(define python-process #f)
(define python-stdout #f)
(define python-stdin #f)

; Python worker that loads compiled programs and evaluates inputs using JSON requests
(define python-worker
  #<<PYTHON
import sys
import torch
import json
import traceback

namespace = None

with torch.inference_mode():
    for line in sys.stdin:
        try:
            request = json.loads(line)

            if request["command"] == "LOAD":
                namespace = {"__name__": "fpcore_test"}

                with open(request["file"]) as file:
                    exec(compile(file.read(), request["file"], "exec"),
                         namespace)

                response = {"status": "ok", "result": "OK"}

            elif request["command"] == "RUN":
                result = namespace["evaluate"](request["args"])

                if isinstance(result, torch.Tensor):
                    result = result.item()

                response = {"status": "ok", "result": "%.17g" % result}

            else:
                raise ValueError("Unknown command")

        except Exception:
            response = {
                "status": "error",
                "message": traceback.format_exc()
            }

        print(json.dumps(response), flush=True)
PYTHON
  )

(define (start-python)
  (define-values (proc stdout stdin stderr)
    (subprocess #f #f #f
                (find-executable-path "python3")
                "-u"
                "-c"
                python-worker))

  (set! python-process proc)
  (set! python-stdout stdout)
  (set! python-stdin stdin)

  (define err-port (current-error-port))

  (thread
   (λ ()
     (dynamic-wind
       void
       (λ () (copy-port stderr err-port))
       (λ () (close-input-port stderr)))))

  (void))

(define (stop-python)
  (when python-process
    (subprocess-kill python-process #t)
    (subprocess-wait python-process)
    (close-output-port python-stdin)
    (close-input-port python-stdout)

    (set! python-process #f)
    (set! python-stdout #f)
    (set! python-stdin #f)))

; Send a JSON request to the Python worker and process its response
(define (python-request request)
  (unless python-process
    (start-python))

  (write-json request python-stdin)
  (newline python-stdin)
  (flush-output python-stdin)

  (define out (read-line python-stdout))
  (define response (string->jsexpr out))

  (match (hash-ref response 'status)
    ["ok"
     (hash-ref response 'result)]

    ["error"
      (error 'run<-pytorch "Run failed with: ~a"
              (hash-ref response 'message))]

    [_
     (error 'run<-pytorch "Invalid response: ~a" out)]))

(define (precision->pytorch-dtype precision)
  (match precision
    ['binary32 "torch.float32"]
    ['binary64 "torch.float64"]))

(define (run<-pytorch exec-name ctx type number)
  (define in
    (for/list ([val (dict-values ctx)])
      (match (value->string val)
        ["+nan.0" "nan"]
        ["+inf.0" "inf"]
        ["-inf.0" "-inf"]
        [x x])))

  (define out
    (python-request
     (hasheq 'command "RUN"
             'args in)))

  (define out*
    (match out
      ["nan" "+nan.0"]
      ["-nan" "+nan.0"]
      ["inf" "+inf.0"]
      ["-inf" "-inf.0"]
      [x x]))

  (cons (->value out* type) out*))

(define (pytorch-equality a b ulps type ignore?)
  (cond
    [(equal? a 'timeout) #t]
    [else
     (define a* (->value a type))
     (define b* (->value b type))
     (<= (abs (gfls-between a* b*)) ulps)]))

(define (pytorch-format-args var val type)
  (format "~a = ~a" var val))

(define (pytorch-format-output result)
  (format "~a" result))

(define pytorch-tester
  (tester "pytorch"
    compile->pytorch
    run<-pytorch
    pytorch-equality
    pytorch-format-args
    pytorch-format-output
    (const #t)
    pytorch-supported
    #f))

; Command line
(module+ main
  (define state
    (dynamic-wind
      void
      (λ ()
        (parameterize ([*tester* pytorch-tester])
          (test-core (current-command-line-arguments) (current-input-port) "stdin" "/tmp/test.py")))
      stop-python))
  (exit state))

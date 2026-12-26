#lang roulette/example/disrupt

(require racket/include
         "roulette.rkt")

(include "core.rktl")

(define/contract (run/sample g size)
  (-> gen? integer? any/c)
  (parameterize ([current-generator-mode 'sample])
    (run g size)))

(define/contract (test-completeness g1 g2 size1 size2 [trials 100])
  (->* (gen? gen? integer? integer?) (integer?) any/c)
  (let loop ([i 0])
    (if (= i trials)
        'complete
        (let* ([spec (run/sample g1 size1)]
               [bespoke (run g2 size2)]
               [sol (solve (assert (equal? spec bespoke)))])
          (cond [(sat? sol) (loop (add1 i))] 
                [(unsat? sol) (list 'missing spec)]
                [else 'unknown])))))

(provide run/sample
         test-completeness
         (all-from-out roulette/example/disrupt))

#lang racket

(provide current-generator-mode flip-sample choose-sample for/all for*/all)

(define current-generator-mode
  (make-parameter 'symbolic))

(define (flip-sample p)
  (if (or (< p 0) (> p 1))
      (error "Probability should be in [0, 1]")
      (< (random) p)))

(define/contract (choose-sample m M)
  (-> integer? integer? integer?)
  (if (= m M) m (random m (add1 M))))

(define-syntax-rule (for/all ([x e opt ...] ...) body ...)
  (let ([x e] ...) body ...))

(define-syntax-rule (for*/all ([x e opt ...] ...) body ...)
  (let* ([x e] ...) body ...))

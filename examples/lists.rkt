#lang roulette/example/disrupt

(require roulettecheck/symbolic)

(define gen-nat (λ (size) (run (choose 0 size) size)))

(define gen-list-og
  (λ (size)
    (if (<= size 0)
        '()
        (run (oneof (list (pure '())
                          (λ (size)
                            (for*/all ([x (run gen-nat size)] [xs (run gen-list (sub1 size))])
                                      (cons x xs)))))
             size))))

(define (gen-list-aux ub)
  (λ (size)
    (if (<= size 0)
        '()
        (run (oneof (list (pure '())
                          (λ (size)
                            (let* ([x (run gen-nat ub)]
                                   [xs (run (gen-list-aux ub) (sub1 size))])
                              (cons x xs)))))
             size))))

;(define gen-list-complete (λ (size) (run (gen-list-aux size) size)))

;;; paper example
(define/contract (gen-list)
  (-> gen?)
  (define (go n)
    (if (= n 0)
        (pure '())
        (let/gen ([x (choose 0 (sub1 n))]
                  [xs (go (sub1 n))])
          (cons (add1 x) xs))))
  (sized (λ (n) (if (flip 1/10000) (pure (list 0)) (go n))))) ;(frequency (list (cons 1 (pure (list 0))) (cons 9999 (go n)))))))

(define/contract (gen-list-complete ub)
  (-> integer? gen?)
  (define (go n)
    (if (= n 0)
        (pure '())
        (let/gen ([x (choose 0 (sub1 ub))]
                  [xs (go (sub1 n))])
          (cons (add1 x) xs))))
  (sized go))

(define/contract (gen-list-sorted-spec ub [fuel 10000])
  (->* (integer?) (integer?) gen?)
  (let loop ([i 0])
    (if (= i fuel)
        (error 'gen-list-sorted-spec "ran out of fuel") 
        (let/gen ([l (gen-list-complete ub)]
                  [res
                   (if (sorted? l)
                       (pure l)
                       (loop (add1 i)))])
          res))))

(define (gen-list-sorted ub)
  (define (go n lb)
    (if (or (= n 0) (> lb ub))
        (pure '())
        (let/gen ([x (choose lb (sub1 ub))]
                  [xs (go (sub1 n) x)])
                 (cons (add1 x) xs))))
  (sized (λ (n) (go n 0))))

(define (sorted? l)
  (or (null? l)
      (null? (cdr l))
      (and (<= (car l) (cadr l))
           (sorted? (cdr l)))))

(define int-list-? (listof integer?))

(define int-list?
  (gen/c 'int-list? int-list-? (gen-list-complete 10)))

(define/contract (prop-reverse l)
  (-> int-list? boolean?)
  (equal? (reverse (reverse l)) l))

(roulettecheck prop-reverse)
  

;(completeness gen-list-complete gen-list 20)

;(completeness gen-list-complete gen-list-complete 2)

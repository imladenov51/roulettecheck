; core.rktl - generator interface

(provide mk-gen
         gen?
         run
         let/gen
         choose
         flip
         sized
         fmap
         pure
         ap
         oneof
         pick
         frequency
         elements
         gen/c
         ==>
         roulettecheck)

(require private-in)
(require (only-in (private-in racket/contract/private/arrow-common) base->-doms))
(require (only-in (private-in racket/contract/private/guts) predicate-contract-generate))

(struct gen (f))

(define/contract (mk-gen f)
  (-> (-> integer? any/c) gen?)
  (gen f))

(define/contract (run g size)
  (-> gen? integer? any/c)
  ((gen-f g) size))

(define-syntax-rule (let/gen ([x g] ...) body ...)
  (mk-gen
   (λ (size)
     (for*/all ([x (run g size) #:exhaustive] ...)
       body ...))))

(define flip flip-val)

(define/contract (choose m M)
  (-> integer? integer? gen?)
  (when (> m M)
    (error 'choose "lower bound should be <= upper bound"))
  (mk-gen (λ (_size) (choose-val m M))))

(define/contract (sized f)
  (-> (-> integer? gen?) gen?)
  (mk-gen (λ (size) (run (f size) size))))

(define/contract (fmap f g)
  (-> (-> any/c any/c) gen? gen?)
  (mk-gen (λ (size) (f (run g size)))))

(define/contract (pure x)
  (-> any/c gen?)
  (mk-gen (λ (_size) x)))

(define/contract (ap gf ga)
  (-> gen? gen? gen?)
  (mk-gen (λ (size) ((run gf size) (run ga size)))))

(define/contract (oneof gs)
  (-> (listof gen?) gen?)
  (mk-gen (λ (size)
            (for*/all ([gs gs #:exhaustive] [i (run (choose 0 (sub1 (length gs))) size) #:exhaustive])
                      (run (list-ref gs i) size)))))

(define/contract (pick n xs)
  (-> integer? (listof (cons/c integer? gen?)) gen?)
  (for/all ([n n #:exhaustive])
           (match xs
             ['() (error 'pick "called on an empty list")]
             [(cons (cons w g) rest)
              (if (<= n w)
                  g
                  (pick (- n w) rest))])))

(define/contract (frequency xs)
  (-> (listof (cons/c integer? gen?)) gen?)
  (cond
    [(empty? xs) (error 'frequency "called on empty list")]
    [(ormap (lambda (x) (< (car x) 0)) xs) (error 'frequency "weights must be nonnegative")]
    [(andmap (lambda (x) (= (car x) 0)) xs) (error 'frequency "all weights were zero")]
    [else
     (mk-gen (λ (size)
       (let ([tot (apply + (map car xs))]) (run (pick (run (choose 1 tot) size) xs) size))))]))

(define/contract (elements xs)
  (-> (listof any/c) gen?)
  (for/all ([xs xs #:exhaustive])
    (mk-gen (λ (size)
              (for/all ([i (run (choose 0 (sub1 (length xs))) size) #:exhaustive]) (list-ref xs i))))))

(define (gen/c name pred-contract g)
  (flat-named-contract name pred-contract (λ (fuel) (λ () (run/sample g fuel)))))

(struct discard ())
(define-syntax-rule (==> pre body) (if pre body (raise (discard))))

(define (roulettecheck f #:tests [max-success 100] #:max-size [max-size 30] #:discards [max-discards 200])
  (define c (value-contract f))
  (define gens
    (for/list ([d (in-list (base->-doms c))])
      (or (predicate-contract-generate d)
          (error 'quickcheck "Missing gen for ~a." (contract-name d)))))
  (let loop ([i 0] [passed 0] [discarded 0])
    (define size (add1 (modulo i max-size)))
    (cond
      [(= passed max-success)
       (printf "+++ OK, passed ~a tests (~a discards).\n" passed discarded)]
      [(> discarded max-discards)
       (printf "*** Gave up after ~a tests (~a discards).\n" passed discarded)]
      [else
       (define args (for/list ([g (in-list gens)]) ((g size))))
       (define result
         (with-handlers ([discard? values] [exn:fail? values])
           (parameterize ([current-generator-mode 'sample])
             (apply f args))))
       (cond
         [(discard? result) (loop (add1 i) passed (add1 discarded))]
         [(eq? result #t) (loop (add1 i) (add1 passed) discarded)]
         [else
          (printf "*** Failed after ~a tests:\n" (add1 passed))
          (for ([a (in-list args)]) (printf "~v\n" a))])])))

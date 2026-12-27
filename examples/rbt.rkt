#lang roulette/example/disrupt

(require roulettecheck/symbolic)

(struct leaf () #:transparent)
(struct node (c l v r) #:transparent)
(struct one (v t) #:transparent)
(struct two (v1 t1 v2 t2) #:transparent)

(define/contract (digit? d)
  (-> any/c boolean?)
  (match d
    [(one _ _) #t]
    [(two _ _ _ _) #t]
    [_ #f]))

(define/contract (color? c)
  (-> any/c boolean?)
  (or (equal? c 'r) (equal? c 'b)))

(define (tree? t)
  (-> any/c boolean?)
  (match t
    [(leaf) #t]
    [(node c l _ r) (and (color? c) (tree? l) (tree? r))]
    [_ #f]))

(define (bst? lo hi t)
  (for/all ([t t #:exhaustive])
   (cond
     [(leaf? t) #t]
     [else
      (for/all ([v (node-v t)])
        (and (and (< lo v) (< v hi)) (bst? lo v (node-l t)) (bst? v hi (node-r t))))])))

(define/contract (black-root? t)
  (-> tree? boolean?)
  (for/all ([t t #:exhaustive])
    (match t
      [(node 'r _ _ _) #f]
      [_ #t])))

(define/contract (consistent-black-height? t)
  (-> tree? boolean?)
  (define (is-black? c)
    (if (equal? c 'b) 1 0))
  (define (go t)
    (for/all ([t t #:exhaustive])
      (match t
        [(leaf) (cons #t 1)]
        [(node c l _ r)
          (for*/all ([lbh (go l) #:exhaustive]
                     [rbh (go r) #:exhaustive])
            (cons (and (and (car lbh) (car rbh)) (= (cdr lbh) (cdr rbh)))
                       (+ (cdr lbh) (is-black? c))))])))
  (car (go t)))

(define/contract (no-red-red? t)
  (-> tree? boolean?)
  (match t
    [(leaf) #t]
    [(node 'b l _ r) (and (no-red-red? l) (no-red-red? r))]
    [(node 'r l _ r) (and (black-root? l) (black-root? r) (no-red-red? l) (no-red-red? r))]))

(define/contract (rbt? lo hi t)
  (-> integer? integer? tree? boolean?)
  (and (bst? lo hi t) (black-root? t) (consistent-black-height? t) (no-red-red? t)))

(define/contract (insert x t)
  (-> integer? tree? tree?)
  (define (ins t)
    (match t
      [(leaf) (node 'r (leaf) x (leaf))]
      [(node c l y r)
       (cond
         [(< x y) (balance c (ins l) y r)]
         [(= x y) (node c l y r)]
         [(> x y) (balance c l y (ins r))])]))
  (define/match (make-black t)
    [((node _ l y r)) (node 'b l y r)])
  (make-black (ins t)))

(define/contract (balance c l y r)
  (-> color? tree? any/c tree? tree?)
  (match* (c l y r)
    [('b (node 'r (node 'r a x b) y c) z d) (node 'r (node 'b a x b) y (node 'b c z d))]
    [('b (node 'r a x (node 'r b y c)) z d) (node 'r (node 'b a x b) y (node 'b c z d))]
    [('b a x (node 'r (node 'r b y c) z d)) (node 'r (node 'b a x b) y (node 'b c z d))]
    [('b a x (node 'r b y (node 'r c z d))) (node 'r (node 'b a x b) y (node 'b c z d))]
    [(c l y r) (node c l y r)]))

(define/contract (gen-color)
  (-> gen?)
  (mk-gen (λ (_size) (if (flip 1/2) 'r 'b))))

(define/contract (gen-list lo hi)
  (-> integer? integer? gen?)
  (mk-gen (λ (size)
    (for/all ([size size #:exhaustive])
      (cond [(zero? size) '()]
            [else (cons (run (choose lo hi) size) (run (gen-list lo hi) (sub1 size)))])))))

(define/contract (gen-rbt lo hi)
  (-> integer? integer? gen?)
  (mk-gen (λ (size)
            (for/all ([xs (run (gen-list (add1 lo) (sub1 hi)) size) #:exhaustive])
              (foldr (λ (x t) (insert x t)) (leaf) xs)))))

(define (gen-tree sz lo hi)
  (for/all ([sz sz #:exhaustive])
    (cond [(<= sz 0) (pure (leaf))]
          [else
           (frequency
            (list (cons 1 (pure (leaf)))
                  (cons sz
                        (mk-gen
                         (λ (size)
                           (let* ([c (run (gen-color) (sub1 size))] 
                                  [x (run (choose (add1 lo) (sub1 hi)) (sub1 size))]
                                  [l (run (gen-tree (sub1 sz) lo hi) (sub1 size))]
                                  [r (run (gen-tree (sub1 sz) lo hi) (sub1 size))])
                             (node c l x r)))))))])))

; infeasible to get a distribution
(define/contract (gen-rbt-naive lo hi [fuel 1000])
  (->* (integer? integer?) (integer?) gen?)
  (define (go fuel size)
    (if (= fuel 0)
        (leaf)
        (for/all ([t (run (gen-tree size lo hi) size) #:exhaustive])
          (if (rbt? lo hi t)
              t
              (go (sub1 fuel) size)))))
  (mk-gen (λ (size) (go fuel size))))

(define/contract (incr d ps)
  (-> digit? (listof digit?) (listof digit?))
  (match ps
    ['() (list d)]
    [(cons (one b t) rest)
     (cons (two (one-v d) (one-t d) b t) rest)]
    [(cons (two b t1 c t2) rest)
     (cons d (incr (one b (node 'B t1 c t2)) rest))]))

(define (add x ps)
  (incr (one x (leaf)) ps))

(define (link d t)
  (match d
    [(one a r)
     (node 'B t a r)]
    [(two a l b r)
     (node 'B t a (node 'R l b r))]))

(define (bottom-up xs)
  (foldl link (leaf) (foldr add '() xs)))

(define (sorted-unique xs)
  (reverse
   (for/fold ([acc '()]) ([x (in-list (sort xs <))])
     (if (and (pair? acc) (= x (car acc)))
         acc
         (cons x acc)))))

(define/contract (gen-rbt-fast lo hi)
  (-> integer? integer? gen?)
  (mk-gen (λ (size)
            (let ([xs (run (gen-list (add1 lo) (sub1 hi)) size)])
              (bottom-up (sorted-unique xs))))))

(define rbt/c (gen/c 'rbt/c (λ (t) (rbt? 0 5 t)) (gen-rbt 0 5)))
(define intrange/c (gen/c 'intrange/c integer? (choose 1 5)))

(define/contract (prop-insert k t)
  (-> intrange/c rbt/c boolean?)
  (rbt? 0 5 (insert k t)))

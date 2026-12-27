#lang roulette/example/disrupt

(require roulettecheck/symbolic)

(define/contract (gen-list lo hi)
  (-> integer? integer? gen?)
  (mk-gen (λ (size)
    (for/all ([size size #:exhaustive])
        (cond
        [(zero? size) '()]
        [else (cons (run (choose lo hi) size) (run (gen-list lo hi) (sub1 size)))])))))


(define/contract (all-even-list? l)
  (-> (listof integer?) boolean?)
  (cond
    [(null? l) #t]
    [else (for/all ([h (car l) #:exhaustive])
            (and (even? h)
                 (all-even-list? (cdr l))))]))


(struct leaf () #:transparent)
(struct node (v l r) #:transparent)

(define/contract (tree? t)
  (-> any/c boolean?)
  (match t
    [(leaf) #t]
    [(node _ l r) (and (tree? l) (tree? r))]
    [_ #f]))

#|
(define/contract (gen-bst sz lo hi)
  (-> integer? integer? integer? gen?)
  (for*/all ([sz sz #:exhaustive]
             [lo lo #:exhaustive]
             [hi hi #:exhaustive])
    (cond [(<= sz 0) (pure (leaf))]
          [else
           (frequency
            (list (cons 1 (pure (leaf)))
                  (cons (if (< (- hi lo) 2) 0 sz)
                        (mk-gen
                        (λ (size)
                          (let* ([x (run (choose (add1 lo) (sub1 hi)) size)]
                                 [l (run (gen-bst (sub1 sz) lo x) (sub1 size))]
                                 [r (run (gen-bst (sub1 sz) x hi) (sub1 size))])
                            (node x l r)))))))])))
|#


(define/contract (gen-bst sz lo hi)
  (-> integer? integer? integer? gen?)
  (if (= sz 0)
      (pure (leaf))
      (frequency
       (list (cons 1 (pure (leaf)))
             (cons (if (< (- hi lo) 2) 0 sz)
                   (let/gen ([x (choose (add1 lo) (sub1 hi))]
                             [l (gen-bst (sub1 sz) lo x)]
                             [r (gen-bst (sub1 sz) x hi)])
                     (node x l r)))))))

(define/contract (all-even-bst? t)
  (-> tree? boolean?)
  (cond
    [(leaf? t) #t]
    [else
     (for/all ([v (node-v t) #:exhaustive])
       (and (even? v)
            (all-even-bst? (node-l t))
            (all-even-bst? (node-r t))))]))

(define/contract (gen-tree sz lo hi)
  (-> integer? integer? integer? gen?)
  (for/all ([sz sz #:exhaustive])
    (cond [(<= sz 0) (pure (leaf))]
          [else
           (frequency
            (list (cons 1 (pure (leaf)))
                  (cons sz 
                        (λ (size)
                          (let* ([x (run (choose (add1 lo) (sub1 hi)) (sub1 size))]
                                 [l (run (gen-tree (sub1 sz) lo hi) (sub1 size))]
                                 [r (run (gen-tree (sub1 sz) lo hi) (sub1 size))])
                            (node x l r))))))])))

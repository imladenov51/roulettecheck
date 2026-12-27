#lang racket

(require racket/include
         "private/sampling-prims.rkt")

(provide run/sample
         for/all
         for*/all)

(define choose-val choose-sample)
(define flip-val flip-sample)

(include "private/core.rktl")

(define run/sample run)

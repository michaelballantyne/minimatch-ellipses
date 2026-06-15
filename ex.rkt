#lang racket

(require "minimatch.rkt")

(define (f l)
  (minimatch l
    [(list (cons x y) ...)
     x]))

(f (list (cons 1 2) (cons 2 3)))
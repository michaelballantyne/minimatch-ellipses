#lang racket

(require "minimatch.rkt")

;; You can use DrRacket's macro stepper on this file (with "standard" macro hiding)
;; to see what this compiles to.

(define (f l)
  (minimatch l
    [(list (cons x y) ...)
     x]))

(f (list (cons 1 2) (cons 2 3)))
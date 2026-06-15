#lang racket

(provide minimatch)
(require (for-syntax racket/base syntax/parse))

;; <clause> := [<pat> <expr>]
;; <pat> := (quote <datum>)
;;        | <id>
;;        | (cons <pat> <pat>)
;;        | (list <pat> ...)   ; literal ... ; matches a proper list whose
;;                             ; every element matches <pat>; the variables of
;;                             ; <pat> are bound to lists of the matched values

;; (minimatch <expr> <clause> ...)
(define-syntax minimatch
  (lambda (stx)
    (syntax-parse stx
      [(_ target clause ...)
       #'(let ([v target])
           (minimatch-val v clause ...))])))

;; (minimatch-val <id> <clause> ...)
(define-syntax minimatch-val
  (lambda (stx)
    (syntax-parse stx
      [(_ target:id)
       #'(error 'minimatch "all patterns failed to match")]
      [(_ target:id
          [pat:expr body:expr]
          clause
          ...)
       #'(let ([fail-k (lambda () 
                          (minimatch-val target
                                         clause
                                         ...))])
           (do-match target pat
                     body
                     fail-k))])))

;; Collect the pattern variables of a pattern, at compile time.
;; Assumes patterns are linear (no variable appears twice); does not check.
(begin-for-syntax
  (define (pattern-variables pat)
    (syntax-parse pat
      [((~literal quote) _) '()]
      [((~datum cons) car-pat cdr-pat)
       (append (pattern-variables #'car-pat)
               (pattern-variables #'cdr-pat))]
      [((~datum list) sub-pat (~datum ...))
       (pattern-variables #'sub-pat)]
      [x:id (list #'x)])))

(define-syntax do-match
  (lambda (stx)
    (syntax-parse stx
      [(do-match target:expr pat:expr on-success:expr fail-k:expr)
       (syntax-parse #'pat
         [((~datum cons) car-pat:expr cdr-pat:expr)
          #'(if (cons? target)
                (let ([car-val (car target)] [cdr-val (cdr target)])
                  (do-match car-val car-pat
                            (do-match cdr-val cdr-pat
                                      on-success
                                      fail-k)
                            fail-k))
                (fail-k))]
         [((~datum list) sub-pat (~datum ...))
          ;; Walk the list, matching each element against sub-pat and
          ;; accumulating sub-pat's variables into per-variable lists. The
          ;; ellipsis must consume the whole list, so any element that fails
          ;; to match, or an improper list, fails the entire pattern.
          (define vars (pattern-variables #'sub-pat))
          (with-syntax ([(x ...) vars]
                        [(acc ...) (generate-temporaries vars)])
            #'(let loop ([lst target] [acc '()] ...)
                (cond
                  [(null? lst)
                   (let ([x (reverse acc)] ...) on-success)]
                  [(pair? lst)
                   (let ([elem (car lst)])
                     (do-match elem sub-pat
                               (loop (cdr lst) (cons x acc) ...)
                               fail-k))]
                  [else (fail-k)])))]
         [((~literal quote) datum)
          #'(if (equal? target 'datum)
                on-success
                (fail-k))]
         [x:id
          #'(let ([x target]) on-success)])])))

(module+ test
  (require rackunit)

  (define (f x)
    (minimatch
     x
     [(cons '1 (cons b '()))
      (format "matched first with b: ~a" b)]
     [(cons a (cons '1 '()))
      (format "matched second with a: ~a" a)]
     [(cons a (cons b '()))
      (format "matched third with a: ~a, b: ~a" a b)]))

  (check-equal?
   (f (list 1 1))
   "matched first with b: 1")
  
  (check-equal?
   (f (list 2 1))
   "matched second with a: 2")

  (check-equal?
   (f (list 2 2))
   "matched third with a: 2, b: 2")

  ;; --- (list <subpat> ...) ---

  ;; Each element bound: variable collects a list of all matched values.
  (check-equal?
   (minimatch '(1 2 3) [(list x ...) x])
   '(1 2 3))

  ;; Zero elements: variable is bound to the empty list.
  (check-equal?
   (minimatch '() [(list x ...) x])
   '())

  ;; The ellipsis must consume the whole list: an improper list fails.
  (check-equal?
   (minimatch (cons 1 2)
              [(list x ...) "list"]
              [other "not a proper list"])
   "not a proper list")

  ;; sub-pattern with a literal: every element must equal 1.
  (check-equal?
   (minimatch '(1 1 1)
              [(list '1 ...) "all ones"]
              [other "no"])
   "all ones")
  (check-equal?
   (minimatch '(1 2 1)
              [(list '1 ...) "all ones"]
              [other "no"])
   "no")

  ;; sub-pattern binding several variables: each collects its own list.
  (check-equal?
   (minimatch '((1 . a) (2 . b) (3 . c))
              [(list (cons k v) ...) (list k v)])
   '((1 2 3) (a b c)))

  ;; Nested ellipsis: depth-2 binding produces a list of lists.
  (check-equal?
   (minimatch '((1 2) (3) (4 5 6))
              [(list (list x ...) ...) x])
   '((1 2) (3) (4 5 6))))
  
(module+ main
  (define (f x)
    (minimatch
     x
     [(cons '1 (cons b '()))
      1]
     [(cons a (cons '1 '()))
      2]
     [(cons a (cons b '()))
      3]))

  (define res 0)
  
  (time
   (for ([n (in-range 100000)])
     (set! res (+ res (f (list 1 1))))
     (set! res (+ res (f (list 2 1))))
     (set! res (+ res (f (list 2 2)))))))

;; Copyright 2026 Ryan Culpepper
;; SPDX-License-Identifier: Apache-2.0

#lang racket/base
(require (for-syntax racket/base)
         racket/match)
(provide alistq-has-key?
         alistq-ref
         alistq-ref-pair
         alistq-mtf
         alistq-set
         alistq-set*
         alistq-update
         alistq-remove

         alistv-has-key?
         alistv-ref
         alistv-ref-pair
         alistv-mtf
         alistv-set
         alistv-set*
         alistv-update
         alistv-remove

         alist-has-key?
         alist-ref
         alist-ref-pair
         alist-mtf
         alist-set
         alist-set*
         alist-update
         alist-remove

         proper-alist?
         in-alist
         in-alist-keys
         in-alist-values)

(define missing (gensym 'missing))

(define (bad-alist who v)
  (raise-argument-error who "(listof pair?)" v))

(define (get-default who k default)
  (cond [(eq? default missing)
         (error who "no value found for key\n  key: ~e" k)]
        [(procedure? default) (default)]
        [else default]))

(define (revappend xs onto)
  (if (pair? xs) (revappend (cdr xs) (cons (car xs) onto)) onto))

(define (check-key=? key=? who)
  (unless (and (procedure? key=?) (procedure-arity-includes? key=? 2))
    (raise-argument-error who "(-> any/c any/c any/c)" key=?)))

;; ----------------------------------------

;; (Alist K V) = (listof (cons K V))
;; operations check alist shape minimally, lazily

;; proper-alist? : Any #:key=? (U #f (Any Any -> Boolean)) -> Boolean
(define (proper-alist? x #:key=? [key=? equal?])
  (unless (or (eq? key=? #f) (and (procedure? key=?) (procedure-arity-includes? key=? 2)))
    (raise-argument-error 'proper-alist? "(or/c #f (-> any/c any/c any/c))" key=?))
  (define (member? k seen-ks)
    (and key=?
         (for/or ([seen-k (in-list seen-ks)])
           (key=? k seen-k))))
  ;; (let loop ([x x] [ks null])
  ;;   (match x
  ;;     [(cons (cons k v) x)
  ;;      (if (member? k ks) #f (loop x (cons k ks)))]
  ;;     ['() #t]
  ;;     [_ #f]))
  (let loop ([x x] [ks null] [t x])
    (match x
      [(cons (cons k v) x)
       (if (member? k ks)
           #f
           (let ([ks (cons k ks)] [t (cdr t)])
             (match x
               [(cons (cons k v) x)
                (if (member? k ks)
                    #f
                    (loop x (cons k ks) t))]
               ['() #t]
               [_ #f])))]
      ['() #t]
      [_ #f])))

;; ----------------------------------------

;; *lookup : Symbol (Alist K V) K (K K -> Boolean) -> (cons K V) or #f
(define-syntax-rule (*lookup who alist0 k key=?)
  ;; (if (list? alist0)
  ;;     (let loop ([alist alist0])
  ;;       (match alist
  ;;         [(cons (and entry (cons key _)) rest-alist)
  ;;          (cond [(key=? key k) entry]
  ;;                [else (loop rest-alist)])]
  ;;         ['() #f]
  ;;         [_ (bad-alist who alist0)]))
  ;;     (bad-alist who alist0))
  (let loop ([alist alist0] [t alist0])
    (match alist
      [(cons (and entry (cons key _)) rest-alist)
       (cond [(key=? key k) entry]
             [else (let ([t (cdr t)])
                     (match rest-alist
                       [(cons (and entry (cons key _)) rest-alist)
                        (cond [(key=? key k) entry]
                              [(eq? rest-alist t) (bad-alist who alist0)]
                              [else (loop rest-alist t)])]
                       ['() #f]
                       [_ (bad-alist who alist0)]))])]
      ['() #f]
      [_ (bad-alist who alist0)])))

;; *lookup/split : Symbol (Alist K V) K (K K -> Boolean)
;;              -> (cons (Alist K V) (Alist K V)) or #f
;; where first result alist is non-empty, first entry has given key
(define-syntax-rule (*lookup/split who alist0 k key=?)
  ;; (unless (list? alist0) (bad-alist who alist0))
  ;; (let loop ([alist alist0] [rev null])
  ;;   (match alist
  ;;     [(cons (and entry (cons key _)) rest-alist)
  ;;      (cond [(key=? key k) (cons alist rev)]
  ;;            [else (loop rest-alist (cons entry rev))])]
  ;;     ['() #f]
  ;;     [_ (bad-alist who alist0)]))
  (let loop ([alist alist0] [rev null] [t alist0])
    (match alist
      [(cons (and entry (cons key _)) rest-alist)
       (cond [(key=? key k) (cons alist rev)]
             [else (let ([alist rest-alist] [rev (cons entry rev)] [t (cdr t)])
                     (match alist
                       [(cons (and entry (cons key _)) rest-alist)
                        (cond [(key=? key k) (cons alist rev)]
                              [(eq? rest-alist t) (bad-alist who alist0)]
                              [else (loop rest-alist (cons entry rev) t)])]
                       ['() #f]
                       [_ (bad-alist who alist0)]))])]
      ['() #f]
      [_ (bad-alist who alist0)])))

(define (alistq-lookup who alist k)
  (*lookup who alist k eq?))
(define (alistq-lookup/split who alist k)
  (*lookup/split who alist k eq?))

(define (alistv-lookup who alist k)
  (*lookup who alist k eqv?))
(define (alistv-lookup/split who alist k)
  (*lookup/split who alist k eqv?))

(define (alist-lookup key=? who alist k)
  (*lookup who alist k key=?))
(define (alist-lookup/split key=? who alist k)
  (*lookup/split who alist k key=?))

;; ----------------------------------------

(define-syntax-rule (define-alist-ops (alist-has-key?
                                       alist-ref
                                       alist-ref-pair
                                       alist-mtf
                                       alist-set
                                       alist-set*
                                       alist-update
                                       alist-remove)
                      (?lookup ...)
                      (?lookup/split ...)
                      (?op-formal ...)
                      (?op-check ...)
                      (?op-arg ...))
  (begin

    ;; alist-has-key? : (Alist K V) K -> Boolean
    (define (alist-has-key? alist k ?op-formal ...)
      (?op-check ... 'alist-has-key?)
      (pair? (?lookup ... 'alist-has-key? alist k)))

    ;; alist-ref : (Alist K V) K (Default V) -> V
    (define (alist-ref alist k [default missing] ?op-formal ...)
      (?op-check ... 'alist-ref)
      (match (?lookup ... 'alist-ref alist k)
        [(cons _ value) value]
        [#f (get-default 'alist-ref k default)]))

    ;; alist-ref-pair : (Alist K V) K -> (U #f (cons K V))
    ;; Same as assoc/assv/assq, but different name in errors.
    (define (alist-ref-pair alist k ?op-formal ...)
      (?op-check ... 'alist-ref-pair)
      (?lookup ... 'alist-ref-pair alist k))

    ;; alist-set : (Alist K V) K V -> (Alist K V)
    ;; If mtf?, move updated entry to front; else replace at original location.
    ;; If update, use key from original entry. If inserting, insert at front.
    (define (alist-set alist k v #:mtf? [mtf? #f] ?op-formal ...)
      (?op-check ... 'alist-set)
      (match (?lookup/split ... 'alist-set alist k)
        [(cons (cons (cons key value) rest-alist) rev)
         (cond [mtf? (cons (cons key v) (revappend rev rest-alist))]
               [(eq? value v) alist]
               [else (revappend rev (cons (cons key v) rest-alist))])]
        [#f (cons (cons k v) alist)]))

    ;; alist-update : (Alist K V) K (V -> V) -> (Alist K V)
    (define (alist-update alist k f [default missing] #:mtf? [mtf? #f] ?op-formal ...)
      (?op-check ... 'alist-update)
      (match (?lookup/split ... 'alist-update alist k)
        [(cons (cons (cons key value) rest-alist) rev)
         (define v (f value))
         (cond [mtf? (cons (cons key v) (revappend rev rest-alist))]
               [(eq? value v) alist]
               [else (revappend rev (cons (cons key v) rest-alist))])]
        [#f
         (define value (get-default 'alist-update k default))
         (cons (cons k (f value)) alist)]))

    ;; alist-mtf : (Alist K V) K -> (Alist K V)
    (define (alist-mtf alist k ?op-formal ...)
      (?op-check ... 'alist-mtf)
      (match (?lookup/split ... 'alist-mtf alist k)
        [(cons (cons entry rest-alist) rev)
         (cons entry (revappend rev rest-alist))]
        [#f alist]))

    ;; alist-remove : (Alist K V) K -> (Alist K V)
    (define (alist-remove alist k #:all? [all? #f] ?op-formal ...)
      (?op-check ... 'alist-remove)
      (let loop ([alist alist])
        (match (?lookup/split ... 'alist-remove alist k)
          [(cons (cons _ rest-alist) rev)
           (cond [all? (revappend rev (loop rest-alist))]
                 [else (revappend rev rest-alist)])]
          [#f alist])))

    ;; alist-set* : (Alist K V) {K V} ... -> (Alist K V)
    (define (alist-set* alist0 ?op-formal ... . kvs)
      (unless (even? (length kvs))
        (error 'alist-set*
               "expected even number of association elements\n  association elements: ~e"
               kvs))
      (?op-check ... 'alist-set*)
      (let loop ([kvs kvs] [alist alist0])
        (match kvs
          [(list* k v rest-kvs)
           (loop rest-kvs (alist-set alist k v ?op-arg ...))]
          ['() alist])))))

;; ----------------------------------------

(define-alist-ops (alistq-has-key?
                   alistq-ref
                   alistq-ref-pair
                   alistq-mtf
                   alistq-set
                   alistq-set*
                   alistq-update
                   alistq-remove)
  (alistq-lookup) (alistq-lookup/split) () (void) ())

(define-alist-ops (alistv-has-key?
                   alistv-ref
                   alistv-ref-pair
                   alistv-mtf
                   alistv-set
                   alistv-set*
                   alistv-update
                   alistv-remove)
  (alistv-lookup) (alistv-lookup/split) () (void) ())

(define-alist-ops (alist-has-key?
                   alist-ref
                   alist-ref-pair
                   alist-mtf
                   alist-set
                   alist-set*
                   alist-update
                   alist-remove)
  (alist-lookup key=?) (alist-lookup/split key=?)
  (#:key=? [key=? equal?])
  (check-key=? key=?)
  (#:key=? key=?))

;; ----------------------------------------

(define-sequence-syntax in-alist
  (lambda () #'in-alist*)
  (lambda (stx)
    (syntax-case stx ()
      [[(k v) (in-alist alist-expr)]
       (with-syntax ([(alist-var rest-alist) (generate-temporaries '(alist rest-alist))])
         #'[(k v)
            (:do-in
             ;; outer-bindings:
             ()
             ;; outer-defn:
             (begin)
             ;; loop-bindings:
             ([alist-var alist-expr])
             ;; pos-guard
             (cond [(and (pair? alist-var) (pair? (car alist-var))) #t]
                   [(null? alist-var) #f]
                   [else (bad-alist 'in-alist alist-var)])
             ;; inner-bindings:
             ([(k) (caar alist-var)]
              [(v) (cdar alist-var)]
              [(rest-alist) (cdr alist-var)])
             ;; inner-defn:
             (begin)
             ;; pre-guard:
             #t
             ;; post-guard:
             #t
             ;; loop-args:
             [rest-alist])])]
      [_ #f])))

(define-sequence-syntax in-alist-keys
  (lambda () #'in-alist-keys*)
  (lambda (stx)
    (syntax-case stx ()
      [[(k) (in-alist-keys alist-expr)]
       (with-syntax ([(alist-var rest-alist) (generate-temporaries '(alist rest-alist))])
         #'[(k)
            (:do-in
             ;; outer-bindings:
             ()
             ;; outer-defn:
             (begin)
             ;; loop-bindings:
             ([alist-var alist-expr])
             ;; pos-guard
             (cond [(and (pair? alist-var) (pair? (car alist-var))) #t]
                   [(null? alist-var) #f]
                   [else (bad-alist 'in-alist-keys alist-var)])
             ;; inner-bindings:
             ([(k) (caar alist-var)]
              [(rest-alist) (cdr alist-var)])
             ;; inner-defn:
             (begin)
             ;; pre-guard:
             #t
             ;; post-guard:
             #t
             ;; loop-args:
             [rest-alist])])]
      [_ #f])))

(define-sequence-syntax in-alist-values
  (lambda () #'in-alist-values*)
  (lambda (stx)
    (syntax-case stx ()
      [[(v) (in-alist alist-expr)]
       (with-syntax ([(alist-var rest-alist) (generate-temporaries '(alist rest-alist))])
         #'[(v)
            (:do-in
             ;; outer-bindings:
             ()
             ;; outer-defn:
             (begin)
             ;; loop-bindings:
             ([alist-var alist-expr])
             ;; pos-guard
             (cond [(and (pair? alist-var) (pair? (car alist-var))) #t]
                   [(null? alist-var) #f]
                   [else (bad-alist 'in-alist-values alist-var)])
             ;; inner-bindings:
             ([(v) (cdar alist-var)]
              [(rest-alist) (cdr alist-var)])
             ;; inner-defn:
             (begin)
             ;; pre-guard:
             #t
             ;; post-guard:
             #t
             ;; loop-args:
             [rest-alist])])]
      [_ #f])))

(define (in-alist* v)
  (define (pos->element pos)
    (values (caar pos) (cdar pos)))
  (define (continue? pos)
    (continue/in-alist? 'in-alist pos))
  (make-do-sequence
   (lambda () (values pos->element cdr v continue? #f #f))))

(define (in-alist-keys* v)
  (define (continue? pos)
    (continue/in-alist? 'in-alist-keys pos))
  (make-do-sequence
   (lambda () (values caar cdr v continue? #f #f))))

(define (in-alist-values* v)
  (define (continue? pos)
    (continue/in-alist? 'in-alist-values pos))
  (make-do-sequence
   (lambda () (values cdar cdr v continue? #f #f))))

(define (continue/in-alist? who pos)
  (cond [(and (pair? pos) (pair? (car pos))) #t]
        [(null? pos) #f]
        [else (bad-alist who pos)]))

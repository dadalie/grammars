(define-library (libcyk)
    (import (scheme base))
    (import (lispkit dynamic))
    (import (lispkit core))
    (import (lispkit set))
    (import (lispkit gvector))
    (import (lispkit iterate))
    (import (lispkit match))
    (import (libgrammar))  
    (export (rename word? cyk-word?))
        ;; inner macro definitions
    (begin
            (define-syntax make-3d-matrix (syntax-rules ()
                ((_ dim (dim1 dim2 dim3) default defaultvalue)
                    (let ((array (make-vector dim1 #f)))
                        (do ((i 0 (+ i 1))) ((= i dim1) array)
                            (vector-set! array i (make-vector dim2 #f))

                            (do ((j 0 (+ j 1))) ((= j dim1) #f)
                                (vector-set! (vector-ref array i) j (make-vector dim3 #f))

                                (do ((k 0 (+ k 1))) ((= k dim3))
                                    (vector-set! (vector-ref (vector-ref array i) j) k #f)
                                )
                            )
                        )
                    )
                )
            )
        )

        (define-syntax select (syntax-rules()
                ((_ (x y z) from matches)
                (vector-ref (vector-ref (vector-ref matches (- x 1)) (- y 1)) z))
            )
        )

        (define-syntax set (syntax-rules()
                ((_ matches (x y z)) (vector-set! (vector-ref (vector-ref matches (- x 1)) (- y 1)) z #t))))

        (define-syntax may-derive (syntax-rules ()
            ((_ token from (head body))
                (let* ((rightmatch (match body ((symbol) #t) (else #f)))
                       (sametarget (eqv? token (car body))))
                    (and rightmatch sametarget)))))

        (define-syntax is-body (syntax-rules ()
            ((_ body like (nonterm1 nonterm2))
                (match body ((_ _) #t) (else #f)))))

        (define-syntax order-of (syntax-rules ()
            ((_ nonterm in grammar)
                (cadr (assq nonterm (cadr (assq 'order grammar)))))))
    )
    ;; inner functions definition
    (begin
        (define (make-array n v)
            (make-3d-matrix dim (n n v) default #f))

        (define (bind-length-function input)
            (cond ((vector? input) vector-length)
                                        ((gvector? input) gvector-length)
                                        ((string? input) string-length)
                                        (else (lambda () 
                                        (raise-continuable "warning: given input is not ammong accepted types")
                                        0)))
        )

        (define (bind-token-at input)
            (cond ((or (gvector? input) (vector? input))
                (lambda (vec position)
                            (vector-ref vec (- position 1))))
                  ((string? input)
                (lambda (str position)
                    (string->symbol (substring str (- position 1) position))))
                (else (lambda (obj position)
                    (raise "error: given input is not indexable"))))
        )
    )
    (begin
        ;; pre-condition : grammar is in Chomsky normal form
        (define (word? grammar input)
            (let* ((lengthfunc (bind-length-function input))
                   (token-at (bind-token-at input))
                    (n (lengthfunc input))
                    (v (set-size (nonterm-symbols grammar)))
                    (P (make-array n v)))
                ;; starts from leftmost to rightmost substrings of length 1
                (for s from 1 to n
                    (for-each-rule grammar
                        (lambda (head body)
                            ;; sets P[1,s,v] if Rv -> As
                            (if (may-derive (token-at input s) from (head body))
                                (set P (1 s (order-of head in grammar)))
                            )
                        )
                    )
                )

                ;; starts from shorter to longer substring
                (for l from 2 to n
                    ;; starts from leftmost to rightmost substrings
                    (for s from 1 to (+ 1 (- n l))
                        ;; For every two-partition of substring
                        (for p from 1 to (- l 1)
                            (for-each-rule grammar
                                (lambda (head body)
                                    ;; sets P[l,s,v] if Rv -> Ra Rb and P[p,s,a] and P[l - p, + s p, b]
                                    (if (and (is-body body like (nonterm1 nonterm2)) 
                                        (select (p s (order-of (car body) in grammar)) from P)
                                        (select ((- l p) (+ s p) (order-of (cadr body) in grammar)) from P))
                                      (set P (l s (nonterm-order-of grammar head)))
                                    )
                                )
                            )
                        )
                    )
                )
                (select (n 1 (nonterm-order-of grammar 'S)) from P)
            )
        )
    )
    (begin
        (environment-assign-documentation! (the-environment) 'word? "Returns true if the grammar matches a given input")
    )
)

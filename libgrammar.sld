(define-library (libgrammar)
 (import (scheme base))
 (import (lispkit core))
 (import (lispkit list))
 (import (lispkit set))
 (import (lispkit vector))
 (import (lispkit gvector))
 (import (lispkit queue))
 (import (lispkit match))
 (import (lispkit iterate))
 (export make-grammar make-cnf-grammar for-each-rule term-symbols nonterm-symbols match-cnf?)
 (begin
  (define-syntax rule-head
   (syntax-rules ()
    ((_ rule) (car rule))))

  (define-syntax rule-body
   (syntax-rules ()
    ((_ rule) (cdr rule))))
 )
 (begin
  (define (grammar-rules grammar)
   (cadr (assoc 'rules grammar)))

  (define (is-valid-grammar nonterms terms rules)
   (and (disjoint? nonterm term)
    (call-with-current-continuation
     (lambda (return)
     (let loop ((pending rules))
    	(cond 
	 ((null? pending) (return #t))
	 (else (if (not (let* ((rule (car pending))
			       (head (car rule))
			       (body (cdr rule)))
			 (and (set-contains? nonterms head)
			  (every? (lambda (symbol) (or (set-contains? nonterms symbol) (set-contains? terms symbol))) body)))
		   ) (return #f)))))))))
 )
 (begin
  (define (for-each-rule grammar callback)
   (let ((rules (grammar-rules grammar)))
    (do ((i 0 (+ i 1))) ((= i (vector-length rules)) #t)
     (let* ((rule (vector-ref rules i))
	    (head (rule-head rule))
	    (body (rule-body rule)))
      (callback head body)))))

  (define (term-symbols grammar)
   (cadr (assq 'term grammar)))
        
  (define (nonterm-symbols grammar)
   (cadr (assq 'nonterm grammar)))
 
  (define (make-grammar nontermset termset rules start)
   (if (not (is-valid-grammar nontermset termset rules))
    (raise 'invalid-grammar))
   (list 
    (list 'start start)
    (list 'nonterm nontermset)
    (list 'term termset)
    (list 'rules (list->vector rules))))
 )
)

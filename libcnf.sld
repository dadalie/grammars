(define-library (libcnf)
 (import (scheme base))
 (import (lispkit core))
 (import (lispkit list))
 (import (lispkit set))
 (import (lispkit queue))
 (import (lispkit iterate))
 (import (libgrammar))
 ;(export match-cnf? make-cnf-grammar start term bin del unit) 
 (export start term bin del unit make-cnf-grammar match-cnf?) 
 (begin
  (environment-assign-documentation! (the-environment) 'start "Removes the start symbol from right-handed sides")
  (define (start nontermset termset rules start)
   (let ((newstart (gensym "S")))
    (set-adjoin! nontermset newstart)
    (set! rules (cons (list newstart start) rules))
    (set! start newstart)
    (values nontermset termset rules start)))

  (environment-assign-documentation! (the-environment) 'term "Removes nonsolitary terminals from grammar")
  (define (term nontermset termset rules start)
   (let ((rulequeue (make-queue)))
    (set! rules (map 
     (lambda (rule)
      (if (= (length rule) 2) rule
       ;; For rules of length 3 and more ...
	(map (lambda (symbol)
	      ;; if it contains a terminal
	      (if (set-contains? termset symbol)
               ;; Then builds a new rule for it
	       (let ((newsym (gensym "N")))
		(set-adjoin! nontermset newsym)
		(enqueue! rulequeue `(,newsym ,symbol))
		newsym) symbol)) rule))) rules))
    ; While there is rules to dequeue, add it to grammar rules
    (while (not (queue-empty? rulequeue))
     (set! rules (cons (dequeue! rulequeue) rules))))
 
   (values nontermset termset rules start))

  (environment-assign-documentation! (the-environment) 'bin "Splits rules with right-handed side greater than two")
  (define (bin nontermset termset rules start)
   (let* ((rulequeue (make-queue))
	 (divide (lambda (rule)
		  (let loop ((sym (car rule))
			     (squeue (list->queue (cdr rule))))
		   (if (= (queue-size squeue) 2) 
		    (enqueue! rulequeue `(,sym ,(dequeue! squeue) ,(dequeue! squeue)))
		    (let ((newsym (gensym "A")))
		     (set-adjoin! nontermset newsym)
		     (enqueue! rulequeue `(,sym ,(dequeue! squeue) ,newsym))
		     (loop newsym squeue)))))))
    (for-each (lambda (rule) 
	       (if (<= (length rule) 3)
		; enqueue rule as it is
		(enqueue! rulequeue rule)
		; divide rule if length is greater than 3
		; add sub-rules to queue
		(divide rule))) rules)

    (set! rules (queue->list rulequeue))

    (values nontermset termset rules start)))

  (environment-assign-documentation! (the-environment) 'del "Removes epsilon-rules from grammar")
  (define (del nontermset termset rules start)
   (let* ((rulequeue (make-queue))
          (ruleset (make-eq-set))
	  (nullableset (make-eq-set))
	  (previoussize -1)
	  (epsilon? (lambda (rule) (and (= (length rule) 2) (eq? (cadr rule) #\null))))
	  (nullable? (lambda (rule) (or (epsilon? rule) 
				     (every? (lambda (symbol) (set-contains? nullableset symbol)) (cdr rule))))))
    (while (> (set-size nullableset) previoussize)
     (set! previoussize (set-size nullableset))
     (for-each 
      (lambda (rule) 
       (if (nullable? rule)
	(set-adjoin! nullableset (car rule))))
      rules))

    (for-each
     (lambda (rule)
      (let loop ((acc (list (car rule))) (tail (cdr rule)))
       (cond ((null? tail) (if (> (length acc) 1 ) 
			    (if (not (set-contains? ruleset acc))
			     (begin
			      (set-adjoin! ruleset acc)
			      (enqueue! rulequeue acc)))))
	(else (if (set-contains? nullableset (car tail))
	       (begin
		(loop acc (cdr tail))
		(loop (append acc (list (car tail))) (cdr tail))) 
	       (loop (append acc (list (car tail))) (cdr tail))))))) rules)

    (set! rules '())  
    (while (not (queue-empty? rulequeue))
      (let ((rule (dequeue! rulequeue)))
        (if (or (not (epsilon? rule)) (eq? start (car rule)))
	 (set! rules (cons rule rules))
        )
      )
    )
    
    (values nontermset termset rules start))
  )

  (environment-assign-documentation! (the-environment) 'unit "Removes unit-rules from grammar")
  (define (unit nontermset termset rules start)
   (let ((closure (lambda (head)
		   (filter (lambda (rule) (eq? (car rule) head)) rules)))
	 (unitrule? (lambda (rule) (and (= (length rule) 2) (set-contains? nontermset (cadr rule)))))
	 (pending (make-queue))
	 (removed (make-eq-set))
	 (rulequeue (make-queue)))

    ;; Enqueue all unit rules
    (for-each (lambda (rule) 
	       (if (unitrule? rule) 
		(enqueue! pending rule)
		(enqueue! rulequeue rule))) rules)

    (while (not (queue-empty? pending))
     (let* ((first (dequeue! pending))
	    (head (car first))
	    (body (cadr first)))
      (if (not (set-contains? removed first))
       (for-each (lambda (rule)
		  (cond 
		   ((unitrule? rule) (enqueue! pending (cons head (cdr rule))))
		   (else (enqueue! rulequeue (cons head (cdr rule))))))
	(closure body))

       (set-adjoin! removed rule)
      )
     )
    )

    (set! rules '())
    (while (not (queue-empty? rulequeue))
     (set! rules (cons (dequeue! rulequeue) rules)))

    (values nontermset termset rules start)))

  (environment-assign-documentation! (the-environment) 'match-cnf? "Returns true if given grammar is valid against CNF")
  (define (match-cnf? grammar)
   (call-with-current-continuation
    (lambda (return)
     (for-each-rule grammar (lambda (head body)
			     (if (cond
				  ((match body ((_) #t) (else #f)) (set-contains? (term-symbols grammar) (car body)))
				  ((match body ((_ _) #t) (else #f)) 
				   (and 
				    (set-contains? (nonterm-symbols grammar) (car body))
				    (set-contains? (nonterm-symbols grammar) (cadr body))))
				  (else #f)) #t (return #f))))
     (return #t))))
  
  (environment-assign-documentation! (the-environment) 'make-cnf-grammar "Make a valid CNF grammar using automatic transformations")
  (define (make-cnf-grammar nontermset termset rules start)
  (let-values* ((n1 t1 r1 s1) (start nontermset termset rules start)
		((n2 t2 r2 s2) (term n1 t1 r1 s1))
		((n3 t3 r3 s3) (bin n2 t2 r2 s2))
		((n4 t4 r4 s4) (del n3 t3 r3 s3))
		((nonterms terms rulelist startsymbol) (unit n4 t4 r4 s4)))
   (let ((autog (make-grammar nonterms terms rulelist startsymbol)))
    (if (not (match-cnf? autog))
     (raise 'cnf-transformation-failed))
    autog)))

     
 )
)

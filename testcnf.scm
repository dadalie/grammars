(import (libcnf))
(import (lispkit test))
(import (lispkit set))

(import (lispkit debug))

(test-begin "Test grammar of arithmetic expressions")
(let ((nonterms (eq-set 'Expr 'Term 'Factor 'Primary 'AddOp 'MulOp))
      (terms (eq-set #\^ 'number 'variable #\( #\) #\+ #\- #\* #\/))
      (rules '((Expr Term)
	       (Expr Expr AddOp Term)
	       (Expr AddOp Term)
	       (Term Factor)
	       (Term Term MulOp Factor)
	       (Factor Primary)
	       (Factor Factor #\^ Primary)
	       (Primary number)
	       (Primary variable)
	       (Primary #\( Expr #\))
	       (AddOp #\+)
	       (AddOp #\-)
	       (MulOp #\*)
	       (MulOp #\/)))
	(initstartsymbol 'Expr))

;; START
(call-with-values
(lambda () (start nonterms terms rules initstartsymbol))
(lambda (nonterms terms rules startsymbol) 
 (test "start: nonterm increment" 7 (set-size nonterms))
 (test "start: rules increment" 15 (length rules))
 (test-assert "start: start symbol change" (not (eq? initstartsymbol start)))
(test-assert "start: nonterms state is valid"
  (every? (lambda (res) res)
   (map (lambda (rule) 
	 (set-contains? nonterms (car rule))) rules))) 

 ;; TERM
 (call-with-values
  (lambda () (term nonterms terms rules initstartsymbol))
  (lambda (nonterms terms rules start)
   (test "term: three new nonterm" 10 (set-size nonterms))
   (test "term: rules open, close et powop" 18 (length rules))
   (test-assert "term: nonterms state is valid"
    (every? (lambda (res) res)
     (map (lambda (rule) 
	   (set-contains? nonterms (car rule))) rules))) 

   ;; BIN
   (call-with-values
    (lambda () (bin nonterms terms rules initstartsymbol))
    (lambda (nonterms terms rules start)
     (test "bin: four new nonterm" 14 (set-size nonterms))
     (test "bin: four new rules" 22 (length rules))
    (test-assert "bin: nonterms state is valid"
      (every? (lambda (res) res)
       (map (lambda (rule) 
	     (set-contains? nonterms (car rule))) rules))) 

    ;; DEL
    (call-with-values
     (lambda () (del nonterms terms rules initstartsymbol))
     (lambda (nonterms terms rules start)
      (test "del: preservation of grammar" 14 (set-size nonterms))
      (test "del: preservation of grammar" 9 (set-size terms))
      (test "del: preservation of grammar" 22 (length rules))
      (test-assert "del: nonterms state is valid"
       (every? (lambda (res) res)
	(map (lambda (rule) 
	      (set-contains? nonterms (car rule))) rules)))

     ;; UNIT
     (call-with-values
      (lambda () (unit nonterms terms rules initstartsymbol))
      (lambda (nonterms terms rules start) 
       (test "unit: increase in rule number" 37 (length rules))
      ))
     )
    )
   )
  )
 )
)
 ))
)
(test-end)

(test-begin "Test del function")
(let ((nontermset (eq-set 'S 'B 'C 'A))
      (termset (eq-set #\b #\c #\a))
      (rules '((S A b B)
	       (S C)
	       (B A A)
               (B A C)
               (C #\b)
               (C #\c)
               (A #\a)
               (A #\null))))
 (call-with-values
  (lambda () (del nontermset termset rules 'S))
  (lambda (nontermset termset rules start) 
   (test "del : rules number equals 12" 12 (length rules))
  )
 ))
(test-end)

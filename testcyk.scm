(import (lispkit test))
(import (libcyk))
(import (libgrammar))
(import (libbf))


;; grammar which recognize syntaxically valid bf programs
(let ((grammar (make-bf-grammar)))
    (let ((input (read-source (path "assets/" "char.bf"))))
        (test-begin "test: is char.bf a bf word?")
        (test-assert (cyk-word? grammar input))
        (test-end)
    )
    
    (let ((input (read-source (path "assets/" "echo2.bf"))))
        (test-begin "test: is echo2 a bf word?")
        (test-assert (cyk-word? grammar input))
        (test-end)
    )
    
    ; (let ((input (read-source (path "assets/" "bertram.bf"))))
    ;     (test-begin "test: is bertram.bf a bf word?")
    ;     (test-assert (cyk-word? grammar input))
    ;     (test-end)
    ; )
)



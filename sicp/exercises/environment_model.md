## Exercise 3.9

```Scheme
(define (factorial n)
	(if (= n 1)
		1
		(* n (factorial (- n 1)))))

(define (factorial n)
  (fact-iter 1 1 n))

(define (fact-iter product
                   counter
                   max-count)
  (if (> counter max-count)
      product
      (fact-iter (* counter product)
                 (+ counter 1)
                 max-count)))
```

Environment structure created by evaluating `(factorial 6)` using each version:

![environment structure 3.9](../images/environment-structure-3.9.png)

The call happening inside frames do not matter. Every frame gets `factorial`'s pointer, which goes to global because that's where its `lambda` was evaluated.
Same principle with the iterative version, doesn't matter where procedures are called.

## Exercise 3.10

```Scheme
(define (make-withdraw intial-amount)
	(let ((balance initial-amount))
		(lambda (amount)
			(if (>= balance amount)
				(begin (set! balance (-balance amount))
						balance)
				"Insufficient funds"))))
```

`let` is syntactic sugar for a λ-expression.

Environment model to analyse this version of `make-withdraw`.
![environment model and discarded.](../images/environment-model-and-discarded.png)

## Exercise 3.11

```Scheme
(define (make-account balance)
  (define (withdraw amount) ; internal procedure 1
    (if (>= balance amount)
        (begin (set! balance
                     (- balance
                        amount))
               balance)
        "Insufficient funds"))
  (define (deposit amount) ; internal procedure 2
    (set! balance (+ balance amount))
    balance)
  (define (dispatch m) ; internal procedure 3
    (cond ((eq? m 'withdraw) withdraw)
          ((eq? m 'deposit) deposit)
          (else (error "Unknown request:
                        MAKE-ACCOUNT"
                       m))))
  dispatch)
```

```Scheme
(define acc (make-account 50))

((acc 'deposit) 40)
90

((acc 'withdraw) 60)
30
```

The resultant environment structure:

![environment model - inner definition](../images/environment-model-inner-definition.png)

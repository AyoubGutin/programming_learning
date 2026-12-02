# Exercises

## 3.1

### Exercise 3.1

An accumulator is called repeatedly with a single numeric argument, and accumulates arguments into sum. Each time it is called, returns the currently accumulated sum.

```Scheme
(define A (make-accumulator 5))

(A 10)
15

(A 10)
25
```

```Scheme
(define (make-accumulator sum)
	(lambda (amount)
		(set! sum (+ sum amount))
          sum))
```

### Exercise 3.2

`make-monitored` takes an input a procedure, `f`, that itself takes one input.
The result returned is a third procedure. `mf`, that keeps track of the number of times it has been called by maintaining an internal counter.

If input to `mf` is `how-many-calls?`, then `mf` returns value of counter, and if it is `reset-count`, the counter is zero. For any other input, `mf` returns result of calling `f` on that input and increments counter.

```Scheme
(define s (make-monitored sqrt))

(s 100)
10

(s 'how-many-calls?)
1
```

```Scheme
(define (make-monitored f)
  (let ((counter 0))
    (lambda (arg1)
      (cond ((eq? arg1 'how-many-calls?)
             counter)
            ((eq? arg1 'reset-count)
             (set! counter 0)
             "Counter set to 0")
            (else
             (f arg1)
             (set! counter (+ counter 1)))))))
```

### Exercise 3.3

Creates password-protected accounts. pwd and balance is remembered as a local state, called a 'free variable'. Then subsequent calls result in closure (function object with the captured environment) capturing the free variables.

```Scheme
(define (make-account balance pwd)
  (define (withdraw amount)
    (if (>= balance amount)
        (begin (set! balance
                     (- balance amount))
               balance)
        "Insufficient funds"))
  (define (deposit amount)
    (set! balance (+ balance amount))
    balance)
  (define (dispatch p m)
    (cond ((eq? p pwd)
           (cond ((eq? m 'withdraw) withdraw)
                 ((eq? m 'deposit) deposit)
                 (else (error "Unknown request:
                 MAKE-ACCOUNT" m))))
          (else
           (error "Incorrect password"))))
  dispatch)

```

### Exercise 3.4

pwd_tries is another local state, that keeps track of consecutive wrong password tries, and resets to 0 when they are successful in less than or equal to 7 attempts.

Lambda is used for the procedures without arguments, to throw away the argument they supplied for withdraw/amount.

```Scheme
(define (make-account balance pwd)
  (let ((pwd_tries 0))
    (define (withdraw amount)
      (if (>= balance amount)
          (begin (set! balance
                       (- balance amount))
                 balance)
          "Insufficient funds"))
    (define (deposit amount)
      (set! balance (+ balance amount))
      balance)
    (define (dispatch p m)
      (cond ((eq? p pwd)
             (set! pwd_tries 0)
             (cond ((eq? m 'withdraw) withdraw)
                   ((eq? m 'deposit) deposit)
                   (else (error "Unknown request:
                 MAKE-ACCOUNT" m))))
            ((> pwd_tries 7)
             (lambda (x) call-the-cops))
            (else
             (set! pwd_tries (+ pwd_tries 1))
             (lambda (x) "Incorrect password"))))
    dispatch))

```

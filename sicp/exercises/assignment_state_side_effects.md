## Exercise 3.1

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

## Exercise 3.2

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

## Exercise 3.3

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

## Exercise 3.4

pwd_tries is another local state, that keeps track of consecutive wrong password tries, and resets to 0 when they are successful in less than or equal to 7 attempts.

Lambda is used for the procedures without arguments, to throw away the argument dispatc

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

## Exercise 3.5

Monte Carlo integration -> method of estimating definite integrals by means of Monte Carlo simulation.

Example case:

Region contained within a circle of radius 3, centered at (5, 7) is described by the predicate that tests whether `(x - 5)^2 + (y - 7)^2 <= 3^2`

To estimate this area, a rectangle is chosen that contains the region, e.g., a rectangle with corners at (2, 4), (8, 10). The desired integral is the area of the rectangle that lies in the region. It can be estimating by picking random points that lie in the rectangle, and testing the predicate. If this is done with many points, then fraction of points that fall in region should give an estimate of proportion of rectangle that lies in region.

```Scheme

(define (square x)

(* x x))



(define (rect-area w h)

(* w h))



(define (random-in-range low high)

(let ((range (- high low)))

(+ low (random (* 1.0 range)))))



(define (monte-carlo trials experiment)

(define (iter trials-remaining trials-passed)

(cond ((= trials-remaining 0)

(/ trials-passed trials))

((experiment)

(iter (- trials-remaining 1)

(+ trials-passed 1)))

(else

(iter (- trials-remaining 1)

trials-passed))))

(iter trials 0))

(define (estimate-integral P x1 x2 y1 y2 num-trials)

(define (random-point-in-region?)

(let ((rand-x (random-in-range x1 x2))

(rand-y (random-in-range y1 y2)))

(P rand-x rand-y)))

(* (monte-carlo num-trials random-point-in-region?) (rect-area (- x2 x1) (- y2 y1))))




(estimate-integral (lambda (x y) (<= (+ (square x) (square y)) 1)) -1.0 1.0 -1.0 1.0 1000000)

```

## Exercise 3.7

This exercise asked me to make joint bank accounts, making use of the concept of aliasing.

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
                 ((eq? m 'joint) #t)
                 (else (error "Unknown request:
                 MAKE-ACCOUNT" m))))
          (else
           (error "Incorrect password"))))
  dispatch)



(define peter-acc (make-account 100 'open-sesame))


(define (make-joint acc pwd new_pwd)
  (if (acc pwd 'joint) ; runs when joint account is created.
      (lambda (p m) ; runs on every call a joint account makes.
        (if (eq? p new_pwd)
            (acc pwd m)
            (error "Wrong password for account.")))))

(define paul-acc (make-joint peter-acc 'open-sesame 'rosebud))

((paul-acc 'rosebud 'deposit) 1000)
((peter-acc 'open-sesame 'withdraw) 50)

```

This works as the wrapper frame points at the `peter-acc`, nothing is copied, just a reference. [[A closure can share another closure's state by holding a reference to it]]

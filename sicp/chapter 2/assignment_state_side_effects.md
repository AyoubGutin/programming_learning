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

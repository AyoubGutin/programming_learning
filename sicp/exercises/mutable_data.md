## Exercise 3.12

```Scheme
(define (append x y)
	(if (null? x)
		y
		(cons (car x) (append (cdr x) y))))
```
Append forms a new list by successively `cons`ing the elements. The procedure `append!` is similar but uses mutators rather than a constructor. 
```Scheme
(define (append! x y)
	(set-cdr! (last-pair x) y)
	x)
	
(define (last-pair x)
	(if (null? (cdr x))
		x
		(last-pair (cdr x))
```

```Scheme
(define x (list 'a 'b)) ; ('a 'b)
(define y (list 'c 'd))
(define z (append x y))

z
(a b c d)

(cdr x)
⟨response⟩

(define w (append! x y))

w
(a b c d)

(cdr x)
⟨response⟩
```

1) `('b nil)` -> `(b)`
2) `((c d))`

![box-pointer-3-12](../images/box-pointer-3-12.png)
## Exercise 3.13

```Scheme
(define (make-cycle x)
	(set-cdr! (last-pair x) x)
	x)
	

(define z (make-cycle (list 'a 'b 'c)))
```

![box-pointer-3-13](../images/box-pointer-3-13.png)

When `(last-pair z)` is computed, a infinite loop would occur, as `(null? z)` is never true, as it points back to itself. There would be no stack overflow, as `last-pair` is tail-recursive


## Exercise 3.14

```Scheme
(define (mystery x)
  (define (loop x y) ; internal procedure
    (if (null? x) ; if x is null, return y, otherwise...
        y
        (let ((temp (cdr x))) ; temp is the cdr of x
          (set-cdr! x y) ; sets the cdr of x to y
          (loop temp x)))) ; iterative recursive call loop(oldcdr, x)
  (loop x '()))
```
This procedure takes in a pair, `x`. It has an internal definition `loop`, that takes in `x, y`. 
It checks if the `x` is null, and returns `y`, this is the base case. 
Otherwise, it stores the `cdr` of `x` as `temp`, and then overwrites the `cdr` of `x` to be `y`. It then calls `loop`, with `x` being `temp`, and `y` being `x`

```Scheme
(define x (list 1 2 3))

(mystery (list 1 2 3))
(loop (1 2 3) nil); temp = (2 3) x is now (1)
(loop (2 3) (1)) ; temp = (3) x is now (2 1)
(loop (3) (2 1)) ; temp = nil x is now (3 2 1)
(loop nil (3 2 1) ; x is null, so y is returned
```
Therefore, the `mystery` function reverses a list. 

![box-pointer-3-14](../images/box-pointer-3-14.png)

## Exercise 3.15

![box-pointer-3-15](../images/box-pointer-3-15.png)
symbols in scheme are immutable, so sharing them is undetectable. 

## Exercise 3.17

```Scheme
(define (count-pairs x)
  (let ((visited '()))
        (define (traverse node)
          (cond ((not (pair? node))
                 0)
                ((memq node visited)
                 0)
                (else
                   (set! visited (cons node visited)) ; node appears first for faster access
                   (+ (traverse (car node)) (traverse (cdr node)) 1))))
    (traverse x)))
```

## Exercise 3.22

Instead of queues as a pair of pointers, it can be represented as a procedure with local state. 

```Scheme
(define (make-queue)
  (let ((front-ptr '())
        (rear-ptr '()))
    (define (set-front-ptr! item)
      (set! front-ptr item))
    (define (set-rear-ptr! item)
      (set! rear-ptr item))
    
    (define (empty-queue?)
      (null? front-ptr))

    (define (front-queue)
      (if (empty-queue?)
          (error "Front called with an empty queue")
          (car front-ptr)))

    (define (insert-queue! item)
      (let ((new-pair (cons item '())))
        (cond ((empty-queue?)
              (set-front-ptr! new-pair)
              (set-rear-ptr! new-pair))
              (else
               (set-cdr! rear-ptr new-pair)
               (set-rear-ptr! new-pair))))
      dispatch)

    (define (delete-queue!)
      (cond ((empty-queue?)
             (error "Delete called with an empty queue"))
            (else
               (set-front-ptr! (cdr front-ptr))
               dispatch)))

    (define (dispatch m)
      (cond ((eq? m 'front) (front-queue))
            ((eq? m 'empty?) (empty-queue?))
            ((eq? m 'insert) insert-queue!)
            ((eq? m 'delete) (delete-queue!))
            (else
             (error "Typo in m" m))))
    dispatch))

(define a (make-queue))

(define (empty-queue? q) (q 'empty?))
(define (front-queue q) (q 'front))
(define (insert-queue q item) ((q 'insert) item))
(define (delete-queue q) (q 'delete))
```


## Exercise 3.24

`equal?` is not always appropriate for testing keys, as it can say two numerical values which are not exactly matching are false. 

```Scheme
(define (same-key? k1 k2)
  (let ((tolerance 0.001))
    (cond ((and (number? k1) (number? k2))
           (<= (abs (- k1 k2)) tolerance))
          (else
           (equal? k1 k2)))))


(define (make-table same-key?)
  (let ((local-table (list '*table*)))
    
    (define (assoc key records)
      (cond ((null? records) false)
        ((same-key? key (caar records)) 
         (car records))
        (else (assoc key (cdr records)))))
    
    (define (lookup key-1 key-2)
      (let ((subtable 
             (assoc key-1 (cdr local-table))))
        (if subtable
            (let ((record 
                   (assoc key-2 
                          (cdr subtable))))
              (if record (cdr record) false))
            false)))
    
    (define (insert! key-1 key-2 value)
      (let ((subtable 
             (assoc key-1 (cdr local-table))))
        (if subtable
            (let ((record 
                   (assoc key-2 
                          (cdr subtable))))
              (if record
                  (set-cdr! record value)
                  (set-cdr! 
                   subtable
                   (cons (cons key-2 value)
                         (cdr subtable)))))
            (set-cdr! 
             local-table
             (cons (list key-1
                         (cons key-2 value))
                   (cdr local-table)))))
      'ok)
    
    (define (dispatch m)
      (cond ((eq? m 'lookup-proc) lookup)
            ((eq? m 'insert-proc!) insert!)
            (else (error "Unknown operation: 
                          TABLE" m))))
    dispatch))
```

## Exercise 3.25

- values are stored under an arbitrary number of keys
- different values may be stored under different number of keys
- `lookup, insert!` should take as input a list of keys used to access the table

```Scheme
(define (same-key? k1 k2)
  (let ((tolerance 0.001))
    (cond ((and (number? k1) (number? k2))
           (<= (abs (- k1 k2)) tolerance))
          (else
           (equal? k1 k2)))))


(define (make-table same-key?)
  (let ((local-table (list '*table*))) ;(*table* (...))

    (define (assoc key records)
      ;; procedure to check if a singlekey is in a records list. Once found, it will return a the key/value record
      (cond ((not (pair? records)) false)
            ((same-key? key (caar records))
             (car records))
            (else (assoc key (cdr records)))))

    (define (walk-keys keys)
        (define (iter remaining-keys records)
          (if (null? remaining-keys)
              records
              (let ((r (assoc (car remaining-keys) records))) ; (assoc key1 ((key1 (key2.val))). r = (key 1 (key 2.val))
                (display r)
                   (if r ; if found,
                       (iter (cdr remaining-keys) (cdr r)) ; ( iter key2 '((key2.val)) )
                       #f))))
        (iter keys (cdr local-table)))
              
    
    (define (lookup . keys)
        (define (iter remaining-keys records)
          (if (null? remaining-keys)
              records
              (let ((r (assoc (car remaining-keys) records))) ; (assoc key1 ((key1 (key2.val))). r = (key 1 (key 2.val))
                (display r)
                (if r ; if found,
                    (iter (cdr remaining-keys) (cdr r)) ; ( iter key2 '((key2.val)) )
                    #f))))
        (iter keys (cdr local-table)))
      
    (define (insert! value . keys)
      ; Iterate through the table, going over the keys. If at any point, the subtable's key is null, meaning no subtable for that key,
      ; then, we insert new keys which successively sets the cdr of the subtable to be (key nil) until the last key, which is (key value).
      ; Otherwise, if remaining keys is 1, and a record is found, then overwrite record value. otherwise, add a new entry to the existing subtable. 

      
      (define (iter remaining-keys subtable)
        (let ((record (assoc (car remaining-keys) (cdr subtable))))
          (cond
            ((= (length remaining-keys) 1) ; if length of keys is 1, then we insert the value using the key on the current subtable
                 (if record
                       (set-cdr! record value)
                       (set-cdr! subtable (cons (cons (car remaining-keys) value) (cdr subtable)))))
            (else
             (if record
                 (iter (cdr remaining-keys) record)
                 (let ((new-sub (list (car remaining-keys))))
                   (set-cdr! subtable (cons new-sub (cdr subtable)))
                   (iter (cdr remaining-keys) new-sub)))))))
                   

      (iter keys local-table))
    
    (define (dispatch m)
      (cond ((eq? m 'lookup-proc) lookup)
            ((eq? m 'insert-proc!) insert!)
            (else (error "Unknown operation: 
                          TABLE" m))))
    dispatch))


(define a (make-table same-key?))

((a 'insert-proc!) 'five 'math-to-letter 5 )
((a 'insert-proc!) '6 'math-to-letter 6)

((a 'insert-proc!) '6 'math-to-letter 'key1' 'key4 6)

((a 'lookup-proc) 'math-to-letter 5)
```

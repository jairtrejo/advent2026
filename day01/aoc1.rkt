#lang racket

(define (read-ids)
  (for/list ([l (in-lines)])
            (string->number l)))

(define (frequencies ids)
  (for/fold ([counts (hash)])
            ([id ids])
    (hash-update counts id add1 0)))

(define (sorted-by-value ids)
  (map
    car
    (sort (hash->list (frequencies ids)) < #:key cdr))) 

(define (part-one)
  (define ids (read-ids))
  (define parts
    (take-right (sorted-by-value ids) 3))
  (for/product ([id parts]) id))

(define (part-two)
  (define ids (read-ids))
  (define parts
    (take (sorted-by-value ids) 3))
  (for/product ([id parts]) id))

(with-input-from-file "input.txt"
  part-one)

(with-input-from-file "input.txt"
  part-two)

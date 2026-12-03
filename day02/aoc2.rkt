#lang racket

(require racket/generator)

(define (read-program)
  (string->list (read-line)))

(define (waypoints)
  (in-cycle (in-string "roygbv")))

(define (traverse origin destination)
  (for/fold ([d 0])
            ([w (waypoints)])
            #:break (and (positive? d) (eq? w destination))
    (cond
      [(and (zero? d) (eq? w origin)) 1]
      [(positive? d) (add1 d)]
      [else d])))

(define (part-one)
  (for/fold ([origin #\r]
             [distance 0]
             #:result distance)
            ([destination (read-program)])
    (values destination
            (+ distance (traverse origin destination)))))

(define (part-two)
  (define ht (make-hash))
  (define (traverse-m origin destination)
    (hash-ref! ht (cons origin destination) (λ () (traverse origin destination))))
  (for/sum ([i (in-generator
                 (let loop ([origin #\r]
                            [destinations (read-program)])
                   (when (not (empty? destinations))
                     (define destination (argmax (λ (destination) (traverse-m origin destination)) destinations))
                     (yield (traverse-m origin destination))
                     (loop destination
                           (remove destination destinations)))))])
    i))

(with-input-from-file "input.txt"
  part-one)

(with-input-from-file "input.txt"
  part-two)

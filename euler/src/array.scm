;; ---
;; structures
;; ---

(define-record array
  content
  indexes
  dimensions
  strides)

;; ---
;; functions
;; ---

(define-inline (_dimensions->size d)
  (let loop ((d d) (acc 1))
    (if (null? d)
      acc
      (let ((s (##sys#slot d 0)))
        (unless (and (fixnum? s) (fx> s 0))
          (error 'make-array "invalid size" s))
        (loop (##sys#slot d 1) (fx* acc s))))))

(define-inline (_dimensions->strides d)
  (let loop ((d (reverse d)) (s 1) (acc '()))
    (if (null? d)
      acc
      (loop (##sys#slot d 1) (fx* s (##sys#slot d 0)) (cons s acc)))))

(define-inline (_list->content l d)
  (let ((acc (make-vector (_dimensions->size d))))
    (let main ((l l) (d d) (i 0))
      (if (null? d)
        (begin
          (##sys#setslot acc i l)
          (fx+ i 1))
        (let loop ((l l) (s (##sys#slot d 0)) (i i))
          (if (fx= s 0)
            i
            (loop (##sys#slot l 1) (fx- s 1) (main (##sys#slot l 0) (##sys#slot d 1) i))))))
    acc))

(define-inline (_dimensions->indexes d)
  (let loop ((d (reverse d)) (acc '(())))
    (if (null? d)
      acc
      (let ((racc (reverse acc)))
        (loop (##sys#slot d 1)
          (let loop ((i (fx- (##sys#slot d 0) 1)) (acc '()))
            (if (fx< i 0)
              acc
              (loop (fx- i 1)
                (let loop ((d racc) (acc acc))
                  (if (null? d)
                    acc
                    (loop (##sys#slot d 1) (cons (cons i (##sys#slot d 0)) acc))))))))))))

(define-inline (_array-indexes a)
  (let ((i (##sys#slot a 2)))
    (if i i
      (let ((_ (_dimensions->indexes (##sys#slot a 3))))
        (##sys#setslot a 2 _)
        _))))

(define-inline (_make-array d v)
  (##sys#make-structure 'euler#array
    (make-vector (_dimensions->size d) v)
    #f d (_dimensions->strides d)))

(define-inline (_dimensions l)
  (let loop ((l l))
    (if (pair? l)
      (let ((n (length+ l)))
        (and n
          (let ((d (loop (##sys#slot l 0))))
            (and d
              (cons n d)))))
      (if (null? l) #f '()))))

(define-inline (_check-dimensions l d)
  (let main ((l l) (d d))
    (if (pair? l)
      (let ((h (##sys#slot d 0)) (t (##sys#slot d 1)))
        (let ((_ (null? t)))
          (let loop ((l l) (h h))
            (cond
              ((null? l) (fx= h 0))
              ((fx= h 0) #f)
              ((not (pair? l)) #f)
              (_  (let ((x (##sys#slot l 0)))
                    (and (not (pair? x))
                         (not (null? x))
                         (loop (##sys#slot l 1) (fx- h 1)))))
              (else (and (main (##sys#slot l 0) t)
                         (loop (##sys#slot l 1) (fx- h 1))))))))
      #f)))

(define-inline (_well-formed-list? l)
  (let ((d (_dimensions l)))
    (and (pair? d)
         (_check-dimensions l d)
         d)))

(define-inline (_list->array l d)
  (##sys#make-structure 'euler#array
    (_list->content l d)
    #f d (_dimensions->strides d)))

(define-inline (_array->list a)
  (let ((v (##sys#slot a 1)))
    (let main ((d (##sys#slot a 3)) (s (##sys#slot a 4)) (off 0))
      (if (null? d)
        (##sys#slot v off)
        (let loop ((i (fx- (##sys#slot d 0) 1)) (acc '()))
          (if (fx< i 0)
            acc
            (loop (fx- i 1)
              (cons
                (main
                  (##sys#slot d 1)
                  (##sys#slot s 1)
                  (fx+ off (fx* i (##sys#slot s 0))))
                acc))))))))

(define-inline (_array-content-copy a)
  (let* ((v (##sys#slot a 1))
         (s (##sys#size v))
         (acc (make-vector s)))
    (let loop ((i 0))
      (if (fx= i s)
        acc
        (begin
          (##sys#setslot acc i (##sys#slot v i))
          (loop (fx+ i 1)))))))

(define-inline (_array-copy a)
  (##sys#make-structure 'euler#array
    (_array-content-copy a)
    (_array-indexes a)
    (##sys#slot a 3)
    (##sys#slot a 4)))

(define-inline (_array-slice v off d s)
  (let main ((v v) (off off) (d d) (s s))
    (if (null? d)
      (##sys#slot v off)
      (let loop ((i (fx- (##sys#slot d 0) 1)) (acc '()))
        (if (fx< i 0)
          (list->vector acc)
          (loop (fx- i 1)
            (cons
              (main v
                (fx+ off (fx* i (##sys#slot s 0)))
                (##sys#slot d 1)
                (##sys#slot s 1))
              acc)))))))

(define-inline (_array-ref a c)
  (let ((v (##sys#slot a 1)))
    (let loop ((off 0) (c c) (d (##sys#slot a 3)) (s (##sys#slot a 4)))
      (cond
        ((null? c)
         (if (null? d)
           (##sys#slot v off)
           (_array-slice v off d s)))
        ((null? d)
         (error 'array-ref "out of range" c d))
        ((fxclosed? -1
           (##sys#slot c 0)
           (##sys#slot d 0))
         (loop (fx+ off (fx* (##sys#slot c 0) (##sys#slot s 0)))
               (##sys#slot c 1)
               (##sys#slot d 1)
               (##sys#slot s 1)))
        (else (error 'array-ref "out of range" c d))))))

(define-inline (_array-set! a c i)
  (let ((v (##sys#slot a 1)))
    (let loop ((off 0) (c c) (d (##sys#slot a 3)) (s (##sys#slot a 4)))
      (cond
        ((null? d)
         (error 'array-set! "out of range" c d))
        ((fxclosed? -1
           (##sys#slot c 0)
           (##sys#slot d 0))
         (cond
           ((null? (##sys#slot c 1))
            (if (null? (##sys#slot d 1))
              (##sys#setslot v (fx+ off (fx* (##sys#slot c 0) (##sys#slot s 0))) i)
              (error 'array-set! "out of range" c d)))
           ((null? (##sys#slot d 1))
            (error 'array-set! "out of range" c d))
           (else
            (loop
              (fx+ off (fx* (##sys#slot c 0) (##sys#slot s 0)))
              (##sys#slot c 1)
              (##sys#slot d 1)
              (##sys#slot s 1)))))
        (else (error 'array-set! "out of range" c d))))))

(define-inline (_array-exists? a c)
  (let loop ((c c) (d (##sys#slot a 3)))
    (cond
      ((null? c) #t)
      ((null? d) #f)
      ((fxclosed? -1
         (##sys#slot c 0)
         (##sys#slot d 0))
       (loop
         (##sys#slot c 1)
         (##sys#slot d 1)))
      (else #f))))

;; ---
;; others
;; ---

(set-record-printer! array
  (lambda (a p)
    (let ((_ (_array->list a)))
      (##sys#print "@" #f p)
      (##sys#print _ #f p))))

;; ---
;; wrappers
;; ---

(define (make-array d v)
  (##sys#check-list d 'make-array)
  (when (null? d) (error 'make-array "bad argument type" d))
  (_make-array d v))

(define (list->array l)
  (let ((d (_well-formed-list? l)))
    (unless d (error 'list->array "bad argument type" l))
    (_list->array l d)))

(define (array-indexes a)
  (##sys#check-structure a 'euler#array 'array-indexes)
  (_array-indexes a))

(define (array->list a)
  (##sys#check-structure a 'euler#array 'array->list)
  (_array->list a))

(define (array-copy a)
  (##sys#check-structure a 'euler#array 'array-copy)
  (_array-copy a))

(define (array-ref a c)
  (##sys#check-structure a 'euler#array 'array-ref)
  (##sys#check-list c 'array-ref)
  (_array-ref a c))

(define (array-set! a c i)
  (##sys#check-structure a 'euler#array 'array-set!)
  (##sys#check-list c 'array-set!)
  (when (null? c) (error 'array-set! "bad argument type" c))
  (_array-set! a c i))

(define (array-exists? a c)
  (##sys#check-structure a 'euler#array 'array-exists?)
  (##sys#check-list c 'array-exists?)
  (_array-exists? a c))

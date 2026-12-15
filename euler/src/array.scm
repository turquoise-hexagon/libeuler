;; ---
;; structures
;; ---

(define-record array
  content
  indexes
  dimensions)

;; ---
;; functions
;; ---

(define-inline (_list->content l)
  (let main ((l l))
    (if (not (pair? l))
      l
      (let ((t (make-vector (length l))))
        (let loop ((l l) (i 0))
          (if (pair? l)
            (begin
              (##sys#setslot t i (main (##sys#slot l 0)))
              (loop (##sys#slot l 1) (fx+ i 1))
             t)))))))

(define-inline (_dimensions->indexes d)
  (let loop ((l (reverse d)) (acc '(())))
    (if (null? l)
      acc
      (let ((racc (reverse acc)))
        (loop (##sys#slot l 1)
          (let loop ((i (fx- (##sys#slot l 0) 1)) (acc '()))
            (if (fx< i 0)
              acc
              (loop (fx- i 1)
                (let loop ((l racc) (acc acc))
                  (if (null? l)
                    acc
                    (loop (##sys#slot l 1) (cons (cons i (##sys#slot l 0)) acc))))))))))))

(define-inline (_dimensions->content d v)
  (let main ((d d))
    (if (null? d)
      v
      (let ((n (##sys#slot d 0)))
        (unless (fx> n 0)
          (error 'make-array "size is negative" n))
        (let ((t (make-vector n)))
          (let loop ((i 0))
            (if (fx= i n)
              t
              (begin
                (##sys#setslot t i (main (##sys#slot d 1)))
                (loop (fx+ i 1))))))))))

(define-inline (_array-indexes a)
  (let ((i (##sys#slot a 2)))
    (if i i
      (let ((_ (_dimensions->indexes (##sys#slot a 3))))
        (##sys#setslot a 2 _)
        _))))

(define-inline (_make-array d v)
  (##sys#make-structure 'euler#array
    (_dimensions->content d v)
    #f
    d))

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
    (_list->content l)
    #f
    d))

(define-inline (_array->list a)
  (let loop ((i (##sys#slot a 1)))
    (if (vector? i)
      (map loop (vector->list i))
      i)))

(define-inline (_array-content-copy a)
  (let main ((t (##sys#slot a 1)))
    (if (vector? t)
      (let* ((l (vector-length t)) (v (make-vector l)))
        (let loop ((i 0))
          (if (fx= i l)
            v
            (begin
              (##sys#setslot v i (main (##sys#slot t i)))
              (loop (fx+ i 1))))))
      t)))

(define-inline (_array-copy a)
  (##sys#make-structure 'euler#array
    (_array-content-copy a)
    (_array-indexes a)
    (##sys#slot a 3)))

(define-inline (_array-ref a c)
  (let loop ((acc (##sys#slot a 1)) (c c) (d (##sys#slot a 3)))
    (cond
     ((null? c) acc)
     ((null? d)
      (error 'array-ref "out of range" acc c))
     ((fxclosed? -1
        (##sys#slot c 0)
        (##sys#slot d 0))
      (loop
        (##sys#slot acc (##sys#slot c 0))
        (##sys#slot c 1)
        (##sys#slot d 1)))
     (else (error 'array-ref "out of range" acc c)))))

(define-inline (_array-set! a c i)
  (let loop ((acc (##sys#slot a 1)) (c c) (d (##sys#slot a 3)))
    (let ((n (##sys#slot c 0)))
      (cond
        ((null? d)
         (error 'array-set! "out of range" acc c))
        ((fxclosed? -1 n (##sys#slot d 0))
         (cond
           ((null? (##sys#slot c 1))
            (if (null? (##sys#slot d 1))
                (##sys#setslot acc n i)
                (error 'array-set! "out of range" acc c)))
           ((null? (##sys#slot d 1))
            (error 'array-set! "out of range" acc c))
           (else
            (loop
              (##sys#slot acc n)
              (##sys#slot c 1)
              (##sys#slot d 1)))))
        (else (error 'array-set! "out of range" acc c))))))

(define-inline (_array-exists? a c)
  (let loop ((c c) (d (##sys#slot a 3)))
    (cond
      ((null? c) #t)
      ((null? d) #t)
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
      (##sys#print  _  #f p))))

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

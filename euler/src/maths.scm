;; ---
;; globals
;; ---

(define-constant _prime-pi-primes-limit #e1e7)
(define _prime-pi-init-flag #f)
(define _prime-pi-cache)
(define _prime-pi-primes)
(define _prime-pi-pis)

(define-constant _prime-primes-limit 100)
(define _prime-init-flag #f)
(define _prime-primes)

(define-constant _factors-primes-limit 1000)
(define _factors-primes-init-flag #f)
(define _factors-primes)

;; ---
;; functions
;; ---

(define-inline (_factorial n)
  (if (< n 2)
    1
    (let loop ((i 1) (acc n))
      (if (<= acc i)
        acc
        (let ((_ (+ i i)))
          (if (<= acc _)
            (* acc (- acc i))
            (* (loop _ acc)
               (loop _ (- acc i)))))))))

(define-inline (_binomial n k)
  (let main ((n n) (k k))
    (let ((_ (- n k)))
      (cond
        ((negative? k) 0) ((zero? k) 1)
        ((negative? _) 0) ((zero? _) 1)
        ((> (+ k k) n)
         (main n _))
        (else
         (do ((i 2 (+ i 1))
              (acc (+ _ 1) (quotient (* acc (+ _ i)) i)))
           ((> i k) acc)))))))

(define-inline (_fibonacci n)
  (define (helper a b)
    (let loop ((a a) (b b) (c 3) (n (quotient n 2)))
      (if (> n 1)
        (let ((tc (- (* c c) 2)) (tn (quotient n 2)))
          (if (even? n)
            (loop a (+ a (* b c)) tc tn)
            (loop (+ b (* a c)) b tc tn)))
        (+ b (* a c)))))
  (cond
    ((zero? n) 0)
    ((< n 3) 1)
    (else
      (if (even? n)
        (helper 0  1)
        (helper 1 -1)))))

(define-inline (_modular-inverse a b)
  (let* ((b (if (negative? b) (- b) b))
         (a (if (negative? a) (- b (modulo (- a) b)) a)))
    (let loop ((t 0) (nt 1) (r b) (nr (modulo a b)))
      (if (zero? nr)
        (cond
          ((> r 1) -1)
          ((negative? t) (+ t b))
          (else t))
        (let ((q (quotient r nr)))
          (loop
            nt (- t (* q nt))
            nr (- r (* q nr))))))))

(define-inline (_chinese-remainder-theorem a n)
  (let ((p (apply * n)))
    (let loop ((la a) (ln n) (acc 0))
      (if (or (null? la)
              (null? ln))
        (modulo acc p)
        (let* ((a (##sys#slot la 0))
               (n (##sys#slot ln 0))
               (i (quotient p n)) (m (_modular-inverse i n)))
          (if (= m -1)
            -1
            (loop
              (##sys#slot la 1)
              (##sys#slot ln 1)
              (+ acc (* a m i)))))))))

(define-inline (_modular-expt b e m)
  (define (_modulo n m)
    (if (< n m) n (modulo n m)))
  (let loop ((b (modulo b m)) (e e) (acc 1))
    (cond
      ((zero? e) acc)
      ((even? e)
       (loop (_modulo (* b b) m) (arithmetic-shift e -1) acc))
      (else
       (let ((acc (_modulo (* b acc) m)))
         (if (= e 1) acc
           (loop (_modulo (* b b) m) (arithmetic-shift e -1) acc)))))))

(define-inline (_primes n)
  (if (fx< n 2)
    '()
    (let* ((lim (fx/ (fx- n 1) 2)) (mem (make-bitset lim #t)))
      (let loop ((i 0) (t 3) (s 3) (ds 8) (l '(2)))
        (if (fx< s lim)
          (if (bitset-ref mem i)
            (begin
              (let loop ((x s))
                (when (fx< x lim)
                  (bitset-set! mem x #f)
                  (loop (fx+ x t))))
              (loop (fx+ i 1) (fx+ t 2) (fx+ s ds) (fx+ ds 4) (cons t l)))
            (loop (fx+ i 1) (fx+ t 2) (fx+ s ds) (fx+ ds 4) l))
         (let loop ((i i) (t t) (l l))
           (if (fx< i lim)
             (loop (fx+ i 1)
                   (fx+ t 2)
                   (if (bitset-ref mem i) (cons t l) l))
             (reverse l))))))))

(define-inline (_prime-pi-init!)
  (let*
    ((acc/1 (list->vector (cons 0 (_primes _prime-pi-primes-limit))))
     (n (##sys#size acc/1)) (l (fx+ (fx/ (fx- _prime-pi-primes-limit 1) 2) 1))
     (acc/2 (make-vector l)))
    (##sys#setslot acc/2 0 0)
    (let main ((k 1) (i 1) (c 0))
      (when (fx< k l)
        (let ((_ (fx+ (fx+ k k) 1)))
          (let loop ((i i) (c c))
            (if (and (fx< i n) (fx<= (##sys#slot acc/1 i) _))
              (loop (fx+ i 1) (fx+ c 1))
              (begin
                (##sys#setslot acc/2 k c)
                (main (fx+ k 1) i c)))))))
    (set! _prime-pi-cache (make-hash-table #:size _prime-pi-primes-limit))
    (set! _prime-pi-primes acc/1)
    (set! _prime-pi-pis    acc/2)
    (set! _prime-pi-init-flag #t)))

(define-inline (_prime-pi-1 n)
  (##sys#slot _prime-pi-pis (fx/ (fx- n 1) 2)))

(define-inline (_prime-pi-phi x a)
  (let loop ((x x) (a a))
    (cond
      ((fx= a 0) x)
      ((fx>= a (_prime-pi-1 (_fxsqrt x)))
       (let ((_ (fx- (_prime-pi-1 x) a)))
         (if (fx< _ 0) 1
           (fx+ _ 1))))
      (else
       (let ((id (fx+ (fx* x 512) a)))
         (or (hash-table-ref/default _prime-pi-cache id #f)
           (let* ((_ (fx- a 1)) (acc (fx- (loop x _) (loop (fx/ x (##sys#slot _prime-pi-primes a)) _))))
             (hash-table-set! _prime-pi-cache id acc)
             acc)))))))

(define-inline (_prime-pi-2 x)
  (let ((a (_prime-pi-1 (fxnth-root x 4)))
        (b (_prime-pi-1 (_fxsqrt x)))
        (c (_prime-pi-1 (fxnth-root x 3))))
    (let main ((i (fx+ a 1)) (s (fx+ (_prime-pi-phi x a) (fx/ (fx* (fx- (fx+ b a) 2) (fx+ (fx- b a) 1)) 2))))
      (if (fx< b i) s
        (let*
          ((t (fx/ x (##sys#slot _prime-pi-primes i)))
           (l (_prime-pi-1 (_fxsqrt t)))
           (s (fx- s (_prime-pi t))))
          (if (fx< c i)
            (main (fx+ i 1) s)
            (let loop ((j i) (s s))
              (if (fx< l j)
                (main (fx+ i 1) s)
                (loop (fx+ j 1) (fx+ (fx- s (_prime-pi-1 (fx/ t (##sys#slot _prime-pi-primes j)))) (fx- j 1)))))))))))

(define (_prime-pi n)
  (unless _prime-pi-init-flag
    (_prime-pi-init!))
  (cond
    ((fx< n 2) 0)
    ((fx= n 2) 1)
    ((fx<= n _prime-pi-primes-limit)
     (_prime-pi-1 n))
    (else
     (_prime-pi-2 n))))

(define-inline (_discrete-log b n m)
  (let ((b (modulo b m))
        (n (modulo n m)))
    (cond
      ((= n 1) 0)
      ((= m 1) 0)
      ((= b 0) (if (= n 0) 1 -1))
      ((not (= 1 (gcd b m))) -1)
      ((= n 0) -1)
      (else
        (let* ((l (let ((r (_fxsqrt m))) (if (< (* r r) m) (+ r 1) r)))
               (v (_modular-expt (_modular-inverse b m) l m))
               (h (make-hash-table)))
          (do ((i 0 (+ i 1)) (t 1 (modulo (* t b) m))) ((= i l))
            (hash-table-update!/default h t identity i))
          (let loop ((i 0) (t n))
            (cond
              ((= i l) -1)
              ((hash-table-ref/default h t #f)
               => (lambda (t) (+ t (* i l))))
              (else (loop (+ i 1) (modulo (* t v) m))))))))))

(define-inline (_prime-miller-rabin-bases n)
  (cond
    ((< n 1373653)         '(2 3))
    ((< n 25326001)        '(2 3 5))
    ((< n 3215031751)      '(2 3 5 7))
    ((< n 4759123141)      '(2 7 61))
    ((< n 341550071728321) '(2 3 5 7 11 13 17))
    (else                  '(2 325 9375 28178 450775 9780504 1795265022))))

(define-inline (_prime-miller-rabin? n bases)
  (let ((n-1 (- n 1)))
    (let loop ((d n-1) (s 0))
      (if (even? d)
        (loop (arithmetic-shift d -1) (+ s 1))
        (let subloop ((bases bases))
          (if (null? bases) #t
            (let ((x (_modular-expt (##sys#slot bases 0) d n)))
              (if (or (= x 1)
                      (= x n-1))
                (subloop (##sys#slot bases 1))
                (let sq ((k (- s 1)) (x x))
                  (if (zero? k) #f
                    (let ((x^2 (modulo (* x x) n)))
                      (cond
                        ((= x^2 1) #f)
                        ((= x^2 n-1) (subloop (##sys#slot bases 1)))
                        (else (sq (- k 1) x^2))))))))))))))

(define-inline (_prime? n)
  (unless _prime-init-flag
    (set! _prime-primes (_primes _prime-primes-limit))
    (set! _prime-init-flag #t))
  (cond
    ((< n 2)   #f)
    ((= n 2)   #t)
    ((even? n) #f)
    (else
     (let loop ((lst _prime-primes))
       (if (null? lst)
         (_prime-miller-rabin? n (_prime-miller-rabin-bases n))
         (let ((p (##sys#slot lst 0)))
           (cond
             ((> (* p p) n) #t)
             ((zero? (modulo n p)) #f)
             (else (loop (##sys#slot lst 1))))))))))

(define-inline (_factors-rho n)
  (let loop-1 ((c 1))
    (let ((f (lambda (x) (modulo (+ (* x x) c) n))))
      (let loop-2 ((i 2) (s 1) (p 1))
        (let ((x i))
          (let loop-3 ((l s) (i i))
            (if (zero? l)
              (let loop-4 ((t 0) (i i) (p p))
                (if (>= t s)
                  (loop-2 i (* 2 s) p)
                  (let loop-5 ((l (min 100 (- s t))) (i i) (p p))
                    (if (zero? l)
                      (let ((d (gcd p n)))
                        (cond
                          ((= d 1) (loop-4 (+ t 100) i p))
                          ((= d n) (loop-1 (+ c 1)))
                          (else d)))
                      (let ((i (f i)))
                        (loop-5 (- l 1) i (modulo (* p (- x i)) n)))))))
              (loop-3 (- l 1) (f i)))))))))

(define-inline (_factor n)
  (unless _factors-primes-init-flag
    (set! _factors-primes (_primes _factors-primes-limit))
    (set! _factors-primes-init-flag #t))
  (if (< n 2) #f
    (let main ((n n))
      (let loop ((lst _factors-primes))
        (if (null? lst)
          (if (_prime? n) n
            (let ((d (_factors-rho n)))
              (if (_prime? d) d
                (main d))))
          (let ((p (##sys#slot lst 0)))
            (cond
              ((> (* p p) n) n)
              ((zero? (modulo n p)) p)
              (else (loop (##sys#slot lst 1))))))))))

(define-inline (_factors n)
  (let main ((n n) (acc '()))
    (if (< n 2)
      (reverse acc)
      (let ((p (_factor n)))
        (let loop ((n n) (acc acc))
          (if (zero? (modulo n p))
            (loop (quotient n p) (cons p acc))
            (main n acc)))))))

(define-inline (_divisors n)
  (if (zero? n)
    '()
    (let loop ((n n))
      (if (= n 1)
        '(1)
        (let ((a (_factor n)))
          (let subloop ((n n) (b 0))
            (if (zero? (modulo n a))
              (subloop (quotient n a) (+ b 1))
              (foldl
                (lambda (acc t)
                  (do ((i 0 (+ i 1))
                       (t t (* t a))
                       (acc acc (cons t acc)))
                    ((> i b) acc)))
                '() (loop n)))))))))

(define-inline (_totient n)
  (let loop ((n n) (acc n))
    (let ((_ (_factor n)))
      (if _
        (let subloop ((n n))
          (if (zero? (modulo n _))
            (subloop (quotient n _))
            (loop n (- acc (quotient acc _)))))
        acc))))

(define-inline (_moebius n)
  (if (zero? n)
    0
    (let loop ((n n) (acc 1))
      (if (= n 1)
        acc
        (let ((_ (_factor n)))
          (if (zero? (modulo n (* _ _)))
            0
            (loop (quotient n _) (* acc -1))))))))

;; ---
;; wrappers
;; ---

(define (factorial n)
  (##sys#check-integer    n 'factorial)
  (check-positive-integer n 'factorial)
  (_factorial n))

(define (binomial n k)
  (##sys#check-integer    n 'binomial)
  (##sys#check-integer    k 'binomial)
  (check-positive-integer n 'binomial)
  (check-positive-integer k 'binomial)
  (_binomial n k))

(define (fibonacci n)
  (##sys#check-integer    n 'fibonacci)
  (check-positive-integer n 'fibonacci)
  (_fibonacci n))

(define (modular-inverse a b)
  (##sys#check-integer a 'modular-inverse)
  (##sys#check-integer b 'modular-inverse)
  (_modular-inverse a b))

(define (chinese-remainder-theorem a n)
  (##sys#check-list a 'chinese-remainder-theorem)
  (##sys#check-list n 'chinese-remainder-theorem)
  (_chinese-remainder-theorem a n))

(define (modular-expt b e m)
  (##sys#check-integer    b 'modular-expt)
  (##sys#check-integer    e 'modular-expt)
  (##sys#check-integer    m 'modular-expt)
  (check-positive-integer e 'modular-expt)
  (_modular-expt b e m))

(define (primes n)
  (##sys#check-fixnum    n 'primes)
  (check-positive-fixnum n 'primes)
  (_primes n))

(define (prime-pi n)
  (##sys#check-fixnum    n 'prime-pi)
  (check-positive-fixnum n 'prime-pi)
  (_prime-pi n))

(define (discrete-log b n m)
  (##sys#check-integer    b 'discrete-log)
  (##sys#check-integer    n 'discrete-log)
  (##sys#check-integer    m 'discrete-log)
  (check-positive-integer b 'discrete-log)
  (check-positive-integer n 'discrete-log)
  (check-positive-integer m 'discrete-log)
  (_discrete-log b n m))

(define (prime? n)
  (##sys#check-integer    n 'prime?)
  (check-positive-integer n 'prime?)
  (_prime? n))

(define (factors n)
  (##sys#check-integer    n 'factors)
  (check-positive-integer n 'factors)
  (_factors n))

(define (divisors n)
  (##sys#check-integer    n 'divisors)
  (check-positive-integer n 'divisors)
  (_divisors n))

(define (totient n)
  (##sys#check-integer    n 'totient)
  (check-positive-integer n 'totient)
  (_totient n))

(define (moebius n)
  (##sys#check-integer    n 'moebius)
  (check-positive-integer n 'moebius)
  (_moebius n))

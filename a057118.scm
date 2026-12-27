;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                        ;;
;;  Scheme-program for computing A127301, A129593, A129599, A395051       ;;
;;  and also A057117, A057118, A057163, A057164, A069787, etc.            ;;
;;  Last edited 27. December 2026 by Antti Karttunen.                     ;;
;;                                                                        ;;
;; This runs under MIT/GNU Scheme under GNU/Linux Release 9.1.1           ;;
;; (Image saved on Tuesday February 6, 2018 at 6:31:25 PM                 ;;
;;                                                                        ;;
;;                                                                        ;;
;; Start as: scheme --stack 10000 --load a057118.scm                      ;;
;; (Option --stack 10000 is because we don't want to get                  ;;
;; error ";Aborting!: maximum recursion depth exceeded" for some          ;;
;; of our fancy recursive functions.                                      ;;
;;                                                                        ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;



(declare (usual-integrations))

(load "/usr/lib/slib/mitscheme.init") ;; A. Jaffer's SLIB Scheme library.


(require 'factor) ;; This is for prime> function from SLIB-library.


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                         ;;
;;  Copied from http://www.iki.fi/~kartturi/matikka/Schemuli/definech.scm  ;;
;;                                                                         ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;; define unary cached functions. Syntax is like
;; (define (func arg) ...) of Scheme.

;; Note that this and other cached functions depend on MIT Scheme
;; peculiarities, like that vectors are initialized to contain #f's
;; and also that #f is actually same thing as (). To be corrected.

;; Added this 10. July 2002 to avoid allocation catastrophes
;; caused by the careless use of cached integer functions:
(define *MAX-CACHE-SIZE-FOR-DEFINEC* 290512) ;; Was 131072


;; Note that this and other cached functions depend on MIT Scheme
;; peculiarities, like that vectors are initialized to contain #f's
;; and also that #f is actually same thing as (). To be corrected.
;; (HAVE TO BE CORRECTED IF GOING TO USE THE VERSION 9 or HIGHER!)


;; We could do much more sophisticated things with the cache.
;; E.g. after n > certain size, switch to the dictionary (hash table) based
;; caching. Or give a programmer much more control over the caching
;; parameters, or build an IDE-system where the user can monitor the caching state
;; (e.g. find cache hogs) and toggle the caching parameters on the fly,
;; and ultimately, initialize the cache (e.g. for the sequences like A000001
;; and A000668) from the central database (OEIS)
;; with variety of methods (RPC, etc.). (Might even send new computed
;; values back there (but how to check/trust them?) For the future thought!)
;;


(define-syntax grow-cache
  (syntax-rules ()
   ((grow-cache cachename arg) ;; No maxsize specified.
      (vector-grow cachename (max (1+ arg) (* 2 (vector-length cachename))))
   )
   ((grow-cache cachename arg 0) ;; Or specified as zero.
      (vector-grow cachename (max (1+ arg) (* 2 (vector-length cachename))))
   )
   ((grow-cache cachename arg maxsize)
      (vector-grow cachename (min maxsize (max (1+ arg) (* 2 (vector-length cachename)))))
   )
  )
)

(define-syntax implement-cached-function
  (syntax-rules ()
   ((implement-cached-function maxcachesize (funname argname) e0 ...)
        (letrec
           ((_cache_ (vector #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f #f))
            (funname
             (lambda (argname)
               (cond ((null? argname) _cache_) ;; For debugging.
                     ((vector? argname) argname) ;; As well as this: Caches for caches!
                     ((and (not (= 0 maxcachesize)) (>= argname maxcachesize))
                          e0 ...
                     )
                     (else
                         (if (>= argname (vector-length _cache_))
                             (set! _cache_ (grow-cache _cache_ argname maxcachesize))
                         )
                         (or (vector-ref _cache_ argname)
                             ((lambda (res)
                                (vector-set! _cache_ argname res)
                                res
                              )
                               (begin e0 ...)
                             )
                         )
                     )
               ) ; cond
             )
            )
           ) ; letrec-definitions
          funname
        ) ; letrec
   )
  )
)



(define-syntax definec
  (syntax-rules ()
   ((definec (name arg) e0 ...)
      (define name
        (implement-cached-function *MAX-CACHE-SIZE-FOR-DEFINEC* (name arg) e0 ...)
      ) ;; (define name ...)
   )
  ) ;; syntax-rules
)


(define add1 1+)
(define sub1 -1+)

(define (MATCHING-POS soff1 soff2 pred_on_i?)
 (implement-cached-function 0 (tvimadur n)
   (let loop ((i (if (= soff1 n) soff2 (add1 (tvimadur (sub1 n))))))
         (cond ((pred_on_i? i) i)
               (else (loop (add1 i)))
         )
   )
 )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;; (definec (A000040 n) (car (last-pair (primes> 1 n)))) ;; For getting the n-th prime. Memoized. Still quite stupid...
(definec (A000040 n) (if (= 1 n) 2 (car (primes> (A000040 (- n 1)) 1)))) ;; Slightly better.

(define (*A127301 s) (if (null? s) 1 (fold-left (lambda (m t) (* m (A000040 (*A127301 t)))) 1 s)))

(define (A127301 n) (*A127301 (A014486->parenthesization (A014486 n))))

(define (A395051 n) (*A127301 (*A057163 (A014486->parenthesization (A014486 n)))))

;; Code scavenged from https://github.com/karttu/IntSeq/blob/master/src/Uncleaned/Catalania/gatorank.scm and various other old source-files:

;; A000108 o=0: Catalan numbers: C(n) = binomial(2n,n)/(n+1) = (2n)!/(n!(n+1)!).
;; Based on recurrence: a(n) = 2*(2*n-1)*a(n-1)/(n+1) with a(0) = 1.
(definec (A000108 n) (if (zero? n) 1 (/ (* (- (* 4 n) 2) (A000108 (- n 1))) (+ n 1))))

;; A014137 o=0: Partial sums of Catalan numbers (A000108). 
(definec (A014137 n) (if (zero? n) (A000108 0) (+ (A000108 n) (A014137 (- n 1)))))


;; A072643 o=0: Half of the binary width of the terms of A014486, the number of digits in A063171(n)/2.
(definec (A072643 n) (let loop ((i 0)) (if (>= (A014137 i) (+ 1 n)) i (loop (+ 1 i)))))


(definec (A014486 n)
   (let ((w/2 (A072643 n)))
      (CatalanUnrank w/2 (if (zero? n) 0 (- n (A014137 (-1+ w/2)))))
   )
)


(define (binwidth n) ;; = A029837(n+1)
  (let loop ((n n) (i 0))
     (if (zero? n)
         i
         (loop (floor->exact (/ n 2)) (1+ i))
     )
  )
)

(definec (A000142 n) (if (zero? n) 1 (* n (A000142 (- n 1))))) ;; Factorial numbers: n! = 1*2*3*4*...*n

(define (A009766tr r m)
   (if (or (> m r) (< m 0))
       0 ;; Maybe we should raise an error instead?
       (/ (* (1+ (- r m)) (A000142 (+ r m)))
          (* (A000142 r) (A000142 m) (1+ r))
       )
   )
)




(define (CatalanRankLocal a)
   (if (zero? a)
       0
       (+ (CatalanRank (/ (binwidth a) 2) a))
   )
)

(define (CatalanRankGlobal a)
   (if (zero? a)
       0
       (let ((w/2 (/ (binwidth a) 2)))
          (+ (A014137 (- w/2 1))
             (CatalanRank w/2 a)
          )
       )
   )
)

;; Here we implement Frank Ruskey´s unranking algorithm at
;; http://www.cs.uvic.ca/~fruskey/Publications/Thesis/ThesisPage22.png
;; Note that there the loop condition is given erroneously as m > 0,
;; while it should be m >= 0, i.e. we stop only when m goes negative.

;; Constructs the totally balanced binary string a
;; from the left (msb) to the right (lsb):
 
(define (CatalanUnrank size rank)
  (let loop ((a 0)
             (m (-1+ size))        ;; The row on A009766
             (y size)              ;; The position on row m of A009766
             (rank rank)
             (c (A009766tr (-1+ size) size))
            )
      (if (negative? m) a
          (if (>= rank c)
              (loop (1+ (* 2 a))   ;; Up the mountain high
                    m
                    (-1+ y)
                    (- rank c)
                    (A009766tr m (-1+ y))
              )
              (loop (* 2 a)        ;; Down to the valley low
                    (-1+ m)
                    y
                    rank
                    (A009766tr (-1+ m) y)
              )
          )
      )
  )
)


(define (CatalanRank w/2 a)
    (let loop ((a a) ;; The totally balanced binary expansion
               (r 0)
               (lo 0)
               (y -1)
              )
      (if (zero? a)
          (- (/ (C (* 2 w/2) w/2) (1+ w/2))
             (1+ lo)
          )
          (if (zero? (modulo a 2))
              (loop ;; Down to the valley
                    (floor->exact (/ a 2)) ;; Was: (fix:lsh a -1) ;; a >>= 1
                    (1+ r)
                    (+ lo (A009766tr (1+ r) y))
                    y
              )
              (loop ;; Upto the mountain high.
                    (floor->exact (/ a 2)) ;; Was: (fix:lsh a -1)
                    r lo (1+ y)
              )
          )
      )
    )
)


;; Rank a symbolless S-expression directly.
;; See Frank Ruskey's thesis at:
;; http://www.cs.uvic.ca/~fruskey/Publications/Thesis/Thesis.html
;; especially the page 19:
;; http://www.cs.uvic.ca/~fruskey/Publications/Thesis/ThesisPage19.png
;; This one added 14. October 2003.
;; Thanks Frank, this makes it all much leaner!

(define (CatalanRankSexpAux size node)
  (let ((m (-1+ size))        ;; The row on A009766
        (y size)              ;; The position on row m of A009766
        (rank 0)
       )
    (let TreeRank ((node node))
      (cond ((not (pair? node)) (set! m (-1+ m)))
            (else
                  (set! rank (+ rank (A009766tr m y)))
                  (set! y (-1+ y))
                  (TreeRank (car node))
                  (TreeRank (cdr node))
            )
      )
    )
    rank
  )
)

(define (count-pars a)
    (cond ((not (pair? a)) 0)
          (else (+ 1 (count-pars (car a)) (count-pars (cdr a))))
    )
)

(define (CatalanRankSexp s)
    (let ((size (count-pars s)))
       (if (zero? size)
           0
           (+ (A014137 (-1+ size)) (CatalanRankSexpAux size s))
       )
    )
)



;; Unrank from a rank (an integer) to a symbolless S-expression directly.
;; See Frank Ruskey's thesis at:
;; http://www.cs.uvic.ca/~fruskey/Publications/Thesis/Thesis.html
;; especially the page 24:
;; http://www.cs.uvic.ca/~fruskey/Publications/Thesis/ThesisPage24.png
;; Note that also there the loop condition is given erroneously as m > 0,
;; while it should be m >= 0, i.e. we stop only when m goes negative.


(define (CatalanUnrankSexpAux size rank)
 (let ((sonstack (make-vector size))
       (root (list))
      )
   (let loop ((m (-1+ size))        ;; The row on A009766
              (y size)              ;; The position on row m of A009766
              (rank rank)
              (c (A009766tr (-1+ size) size))
              (rightson? #f)
              (sp 0)
             )
       (if (negative? m) root
           (cond
             ((>= rank c)
                (let ((newbranch (cons (list) (list))))
                   (cond
                     ((null? root) (set! root newbranch))
                     (rightson? (set-cdr! (vector-ref sonstack sp) newbranch))
                     (else (set-car! (vector-ref sonstack sp) newbranch)
                           (set! sp (1+ sp))
                     )
                   ) ;; cond
                   (vector-set! sonstack sp newbranch)
                   (loop m
                         (-1+ y)
                         (- rank c)
                         (A009766tr m (-1+ y))
                         #f     ;; Next time we have a left son.
                         sp     ;; sp already incremented above if needed.
                   )
                ) ;; let
             )
             (else
               (loop (-1+ m)
                     y
                     rank
                     (A009766tr (-1+ m) y)
                     #t         ;; Next time we have a right son.
                     (- sp (if rightson? 1 0))
               )
             )
           )
       )
   )
 )
)


(define (CatalanUnrankSexp n)
   (let ((size (A072643 n)))
      (CatalanUnrankSexpAux size (if (zero? n) 0 (- n (A014137 (-1+ size)))))
   )
)

;; (BinTree2Tree '(() . (() . ()))) --> (() (() ()))
;; (BinTree2Tree '((() . ()) . ())) --> ((() ()) ())


(define (BinTree2Tree bt) ;; Not a bijection. (A057123)
  (cond ((not (pair? bt)) bt)
        (else (list (BinTree2Tree (car bt))
                    (BinTree2Tree (cdr bt)))
        )
  )
)

;; Same with fold-right:
(define (*A057123 s) (fold-right (lambda (x y) (list (*A057123 x) y)) '() s))
(define (*A057123v2 s) (fold-right (lambda (x y) (cons (*A057123 x) (cons y '()))) '() s))

(define (Tree2BinTree_if_possible gt) ;; See A083927
  (call-with-current-continuation
    (lambda (e)
     (let recurse ((gt gt))
        (cond ((not (pair? gt)) gt)
              ((eq? 2 (length gt))
                    (cons (recurse (car gt))
                          (recurse (cadr gt))
                    )
              )
              (else (e '()))
        )
     ) ;; let
    )
  )
)



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; For counting (naively) the cycle-count, counts-of-fixed-points,
;; max. cycle sizes and LCM's of cycle sizes of signature permutations
;; of Catalan bijections.
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define (partition_by_gatomorphism size gatomorphism)
   (let ((src_set (map A014486->parenthesization (binseqs_of_size size)))
        )
     (let loop ((cur (car src_set)) (src src_set) (res (list (list))))
        (cond ((null? src) (reverse! (map reverse! res)))
              ((member cur src)
                 (loop (gatomorphism cur)
                       (delete! cur src)
                       (cons (cons cur (car res)) (cdr res))
                 )
              )
              (else
;; Completed one whole cycle, let's begin the next one with the first
;; parenthesization we have left:
                 (loop (car src) src (cons (list) res))
              )
        ) ; cond
     ) ; let loop
   )
)


;; Return a Cycle-Count function for a particular gatomorphism.
;; (This one is quite ineffective. See the module gatosiga.scm for a better one.)

(define (cc-fun gatomorphism)
  (lambda (n)
    (length (partition_by_gatomorphism n gatomorphism))
  )
)


(define (fixed-by-gatomorphism-slow size gatomorphism)
   (keep-matching-items
        (map A014486->parenthesization (binseqs_of_size size))
        (lambda (p) (equal? (gatomorphism p) p))
   )
)

(define (fixed-by-gatomorphism size gatomorphism)
  (let ((r (- (A000108 size) 1)))
   (let loop ((r r)
              (fps (list))
             )
      (let ((p (A014486->parenthesization (CatalanUnrank size r))))
       (cond ((< r 0) fps)
             ((equal? (gatomorphism p) p) (loop (- r 1) (cons p fps)))
             (else                        (loop (- r 1) fps))
       )
      )
   )
  )
)


(define (indices-of-nth-forest n)
  (if (zero? n) (list n)
      (map (lambda (x) (+ (A014137 (-1+ n)) x)) (iota0 (-1+ (A000108 n))))
  )
)

(define (partition-by-gatoAfun size gatomorphism)
   (let ((src_set (indices-of-nth-forest size)))
     (let loop ((cur (car src_set)) (src src_set) (res (list (list))))
        (cond ((null? src) (reverse! (map reverse! res)))
              ((member cur src)
                 (loop (gatomorphism cur)
                       (delete! cur src)
                       (cons (cons cur (car res)) (cdr res))
                 )
              )
              (else
;; Completed one whole cycle, let's begin the next one with the first
;; parenthesization we have left:
                 (loop (car src) src (cons (list) res))
              )
        ) ; cond
     ) ; let loop
   )
)



(define (number-of-1-cycles cycles)
  (let ((fes 0))
    (for-each (lambda (c)
                (if (and (pair? c) (not (pair? (cdr c)))) (set! fes (1+ fes)))
              )
              cycles
    )
    fes
  )
)


(define (num-of-ones cycles)
  (let ((fes 0))
    (for-each (lambda (c) (if (= 1 c) (set! fes (1+ fes))))
              cycles
    )
    fes
  )
)

(define (fc-Afun Afun) (lambda (n) (number-of-1-cycles (partition-by-gatoAfun n Afun))))

(define (cc-Afun Afun) (lambda (n) (length (partition-by-gatoAfun n Afun))))

(define (mc-Afun Afun)
  (lambda (n) (apply max (map length (partition-by-gatoAfun n Afun))))
)


(define (lc-Afun Afun)
  (lambda (n) (apply lcm (map length (partition-by-gatoAfun n Afun))))
)



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Functions for implementing specific Catalan bijections on S-expressions
;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define (swap! s)
  (let ((ex-car (car s)))
     (set-car! s (cdr s))
     (set-cdr! s ex-car)
     s
  )
)

;; robl! -- Rotate Binary tree Left. Inverse of robr!
;; Convert (a . (b . rest)) to ((a . b) . rest) destructively
;; (with no cons cells wasted).
;; Like cons2top! but keeps the "point(er) of reference" same:

(define (robl! s)
  (let ((ex-car (car s)))         ;; <- a
      (set-car! s (cddr s))       ;; (a . (b . rest)) -> (rest . (b . rest))
      (set-cdr! (cdr s) ex-car)   ;; -> (rest . (b . a))
      (swap! (cdr s))             ;; -> (rest . (a . b))
      (swap! s)                   ;; -> ((a . b) . rest)
      s
  )
)

;; robr! -- Rotate Binary tree Right. Inverse of robl!
;; Convert ((a . b) . rest) to (a . (b . rest)) destructively
;; (with no cons cells wasted).

(define (robr! s)
  (let ((ex-cdr (cdr s)))         ;; <- rest
      (set-cdr! s (caar s))       ;; ((a . b) . rest) -> ((a . b) . a)
      (set-car! (car s) ex-cdr)   ;; -> ((rest . b) . a)
      (swap! (car s))             ;; -> ((b . rest) . a)
      (swap! s)                   ;; -> (a . (b . rest))
      s
  )
)


(define (*A069770! s) (cond ((not (pair? s))) (else (swap! s))) s)


(define (*A057163 s) (if (null? s) s  (cons (*A057163 (cdr s)) (*A057163 (car s)))))
(define (*A057163! s) (cond ((pair? s) (*A069770! s) (*A057163! (car s)) (*A057163! (cdr s)))) s)

(define (A057163 n) (CatalanRankSexp (*A057163 (A014486->parenthesization (A014486 n)))))


(define (*A057164 s) (if (null? s) s (append (*A057164 (cdr s)) (list (*A057164 (car s))))))
(define (*A057164! s) (cond ((pair? s) (*A057164! (car s)) (*A057164! (cdr s)) (*A057509! s))) s)

(define (A057164 n) (CatalanRankSexp (*A057164 (A014486->parenthesization (A014486 n)))))


(define (*A069787 s) (*A057163 (*A057164 (*A057163 s))))
(define (A069787 n) (CatalanRankSexp (*A069787 (A014486->parenthesization (A014486 n)))))

(define (*A057501! s)
  (cond ((not (pair? s)))
        ((not (pair? (car s))) (swap! s))
        (else
              (robr! s)
              (*A057501! (cdr s))
        )
  )
  s
)

(define (*A057502! s)
  (cond ((not (pair? s)))
        ((not (pair? (cdr s))) (swap! s))
        (else
              (*A057502! (cdr s))
              (robl! s)
        )
  )
  s
)


(define (*A057503! s)
  (cond ((pair? s)
           (*A057503! (cdr s))
           (*A057501! s)
        )
  )
  s
)

(define (*A057504! s)
  (cond ((pair? s)
           (*A057502! s)
           (*A057504! (cdr s))
        )
  )
  s
)


(define (*A057505! s)
  (cond ((pair? s)
           (*A057505! (car s))
           (*A057505! (cdr s))
           (*A057501! s)
        )
  )
  s
)



(define (*A057506! s)
  (cond ((pair? s)
           (*A057502! s)
           (*A057506! (car s))
           (*A057506! (cdr s))
        )
  )
  s
)

(define (*A071661! s) (*A057505! (*A057505! s)))
(define (A071661 n) (CatalanRankSexp (*A071661! (A014486->parenthesization (A014486 n)))))

(define (*A071662! s) (*A057506! (*A057506! s)))
(define (A071662 n) (CatalanRankSexp (*A071662! (A014486->parenthesization (A014486 n)))))

(define A079437 (cc-Afun A071661))
(define A079439 (mc-Afun A071661))
(define A089403 (lc-Afun A071661))
(define A126312 (MATCHING-POS 0 0 (lambda (i) (= i (A071661 i)))))
(define A123050_conjectured (fc-Afun A071661))

(define (*A057509! s) (cond ((pair? s) (swap! s) (*A057501! s))) s)

(define (*A057510! s) (cond ((pair? s) (*A057502! s) (swap! s))) s)


;;             A   D
;;              \ /
;; A  D B  C     Q   B       A   B       []  A
;;  \ / \ /       \ /         \ /         \ /           and by default:
;;   P   M    -->  N   C       M  []  -->  N   B       []  A       []  A
;;    \ /           \ /         \ /         \ /         \ /   -->   \ /
;;     X             Y           X           Y           X           Y


(define (*A082351! s)
  (cond ((not (pair? s)) s)
        ((not (pair? (car s))) s)
        ((not (pair? (cdr s))) (robl! (swap! s)))
        (else (robl! s))
  )
)

;; D   C
;;  \ /
;;   P   B         D  C B  A  []  B        B   A
;;    \ /           \ / \ /    \ /          \ /         and by default:
;;     M   A   -->   Q   N      M   A   -->  N  []     []  A       []  A
;;      \ /           \ /        \ /          \ /       \ /   -->   \ /
;;       X             Y          X            Y         X           Y


(define (*A082352! s)
  (cond ((not (pair? s)) s)
        ((not (pair? (car s))) s)
        ((not (pair? (caar s))) (swap! (robr! s)))
        (else (robr! s))
  )
)

;; This effects the following transformation:
;;
;;                      C   D
;;                       \ /
;;  A  B C  D         B   .       B   C       C   ()
;;   \ / \ /           \ /         \ /         \ / 
;;    .   .    -->  A   .       ()  .  -->  B   .           A  ()   -->  A  ()
;;     \ /           \ /         \ /         \ /             \ /          \ /
;;      .             .           .           .               .            .

;; A057163-conjugates of the above ones:
(define (*A082353! s)
  (cond ((not (pair? s)) s)
        ((not (pair? (cdr s))) s)
        ((not (pair? (car s))) (robr! (swap! s)))
        (else (robr! s))
  )
)

(define (*A082354! s)
  (cond ((not (pair? s)) s)
        ((not (pair? (cdr s))) s)
        ((not (pair? (cddr s))) (swap! (robl! s)))
        (else (robl! s))
  )
)


(define (*A082355! s) ;; *A082351! applied to recursion case 1.
  (cond ((pair? s) (*A082355! (car s)) (*A082355! (cdr s)) (*A082351! s)))
  s
)


(define (*A082356! s) ;; *A082352! applied to recursion case 0.
  (cond ((pair? s) (*A082352! s) (*A082356! (car s)) (*A082356! (cdr s))))
  s
)

(define (*A082357! s) (*A082355! (*A057163! s)))
(define (*A082358! s) (*A057163! (*A082356! s)))

(define (A082357 n) (CatalanRankSexp (*A082357! (A014486->parenthesization (A014486 n)))))
(define (A082358 n) (CatalanRankSexp (*A082358! (A014486->parenthesization (A014486 n)))))

(define (*A402801! s) (*A082357! (*A082357! s)))
(define (*A402802! s) (*A082358! (*A082358! s)))

(define (A402801 n) (CatalanRankSexp (*A402801! (A014486->parenthesization (A014486 n)))))
(define (A402802 n) (CatalanRankSexp (*A402802! (A014486->parenthesization (A014486 n)))))

(define A402810 (fc-Afun A402801))
(define A402811 (cc-Afun A402801))
(define A402812 (mc-Afun A402801))
(define A402813 (lc-Afun A402801))


;; (define (*A082359! s) (*A074683! (*A057163! s)))
;; (define (*A082360! s) (*A057163! (*A074684! s)))

(define (*A072088 s) (cond ((null? s) s) (else (Lw-bf->p! (p->Lw s)))))

(define (*A057117 s) (Tree2BinTree_if_possible (*A072088 (BinTree2Tree s))))

(define (A057117 n) (CatalanRankSexp (*A057117 (A014486->parenthesization (A014486 n)))))

(define (nthcdr n lista)
  (if (or (zero? n) (null? lista))
      lista
      (nthcdr (- n 1) (cdr lista))
  )
)


;; df->bf is the inverse of Wouter Meeussen's breadth-first to depth-first
;; automorphism of plane binary trees. Cf. A038776, A057117, A057118

;; (df->bf '(a (b (c) d) e))  -->  (a ((b e) (c) . d))
;; I.e. (df->bf '(a . ((b . ((c . ()) . (d . ()))) . (e . ()))))
;; --> (a . (((b . (e . ())) . ((c . ()) . d))))

;; Note: it's essential that pass-left is "frozen" (i.e. bound
;; lexically as usual) before it's called from newcont closure
;; (i.e. when this was not the leftmost branch (= first branch traversed)
;; of the level depth,
;; and likewise, it's essential that when we come to
;; the first branch (= leftmost) of each level (and pass-left
;; is set to false), we call the next "continuation" through
;; conts-list, which MUST be physically modified, because we might
;; not yet have traversed to the rightmost branch of the next
;; shallower level of bt.

(define (*A057118 bt) ;; Was: df->bf
  (let ((conts (list car))) ;; The last thing we do is take car
    (let recurse ((bt bt) (depth 0))
      (let* ((plp (nthcdr depth conts))
             (pass-left (and (pair? plp) (car plp)))
             (newcont (lambda (stack)
                       ((or pass-left (list-ref conts (-1+ depth)))
                         (if (pair? bt) (cons2top! stack) (cons bt stack))
                       )
                      )
             )
            )
     
        (if pass-left
            (set-car! plp newcont)
            (append! conts (list newcont))
        )

        (cond ((pair? bt)
                (recurse (car bt) (1+ depth))
                (recurse (cdr bt) (1+ depth))
              )
        )
      ) ; let*
    ) ;; let recurse
    ((car (last-pair conts)) (list)) ;; Now, apply the last of closures to ()
  )
)

(define (A057118 n) (CatalanRankSexp (*A057118 (A014486->parenthesization (A014486 n)))))


;; (check-A069787-exception 2280298) -> #f

(define (check-A069787-exception n)
  (let* ((s (A014486->parenthesization (A014486 n)))
	 (trt_s (*A069787 s))
        )
    (cond ((equal? (*A127301 trt_s) (*A127301 s)) (equal? trt_s s))
          (else 0)
    )
  )
)


(define (gentree-deep-balance l)
  (let ((r (reverse l)))
    (let loop ((i 0) (j (- (length l) 1)) (l l) (r r) (z 0))
      (cond ((= i j) (+ z (gentree-deep-balance (car l)))) ((> i j) z)
	    (else (loop (+ i 1) (- j 1) (cdr l) (cdr r) (+ z (- (count-pars (car r)) (count-pars (car l))))))
	    )
      )
    )
)

(define (A153240 n) (gentree-deep-balance (A014486->parenthesization (A014486 n))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;                                                                    ;;
;; Function parenthesization->A014486 and two versions of             ;;
;;  A014486->parenthesization, first the                              ;;
;;   straightforward version converted from Maple code,               ;;
;;    and then the more enlightened "Forth"-inspired version.         ;;
;;                                                                    ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;; (parenthesization->A014486 '())      --> 0
;; (parenthesization->A014486 '(()))    --> 2
;; (parenthesization->A014486 '(() ())) --> 10
;; (parenthesization->A014486 '((())))  --> 12

(define (parenthesization->A014486 p) ;; Renamed from parenthesization->binexp Jan 14 2007.
   (let loop ((s 0) (p p))
      (if (null? p)
          s
          (let* ((x (parenthesization->A014486 (car p)))
                 (w (binwidth x))
                )
             (loop
;; Do not use!     (+ (fix:lsh s (+ w 2)) (fix:lsh 1 (1+ w)) (* 2 x))
                   (+ (* s (expt 2 (+ w 2))) (expt 2 (1+ w)) (* 2 x))
                   (cdr p)
             )
          )
      )
   )
)




;; Now, if we remember that "Lisp" spelled backwards is "Forth",
;; and the parenthesizations have another form as Dyck paths,
;; it's much easier to implement this by scanning the totally
;; balanced binary string from the end (the rightmost = the least
;; significant bit) to the beginning (to the leftmost = the most
;; significant bit). Note how we don't need double-forked
;; recursion anymore, but just simple tail-recursion is enough.
;;


;; Sep 06 2002:  (fix:lsh n -1) changed to (floor->exact (/ n 2))

(define (A014486->parenthesization n) ;; Do not memoize! (As we might apply destructively implemented automorphisms to the results)
   (let loop ((n n) (stack (list (list))))
       (cond ((zero? n) (car stack))
             ((zero? (modulo n 2))
                (loop (floor->exact (/ n 2)) (cons (list) stack))
             )
             (else
                (loop (floor->exact (/ n 2)) (cons2top! stack))
             )
       )
   )
)


(define (cons2top! stack)
  (let ((ex-cdr (cdr stack)))
      (set-cdr! stack (car ex-cdr))
      (set-car! ex-cdr stack)
      ex-cdr
  )
)

(define (p->Lw p) ;; Convert from parenthesization to Lukasiewicz-word
  (reverse! (cdr (reverse
    (let recurse ((p p))
           (cond ((null? p) (list 0))
                 (else ;; it is a list.
                    (append! (list (length p))
                             (apply append! (map recurse p))
                    )
                 )
           )
    )
  )))
)


;; What first came to my mind... Probably we can improve this...
(define (force-bf-wise! s)
  (letrec ((clear? #t)
           (force-next-level!
             (lambda (s)
                (cond
                   ((not (null? s))
                      (cond ((promise? (car s))
                               (set-car! s (force (car s)))
                               (cond ((not (null? (car s))) (set! clear? #f)))
                            )
                            ((pair? (car s)) (force-next-level! (car s)))
                      )
                      (force-next-level! (cdr s))
                   )
                )
             )
           )
          )
     (let loop ()
           (set! clear? #t)
           (force-next-level! s)
           (if (not clear?) (loop))
     )
     s
  )
)


;; For popping Lukasiewicz-word lists with the final (implicit) zero missing:
(define (pop-with-trailing-zeros! lista)
  (let ((topmost (car lista)))
    (cond ((pair? (cdr lista))
                (set-car! lista (cadr lista))
                (set-cdr! lista (cddr lista))
          )
          (else (set-car! lista 0)) ;; Next time, return this zero.
    )
    topmost
  )
)

(define (Lw-bf->p! L)
  (letrec ((lazy-liz
             (lambda (n)
              (cond ((zero? n) (list)) ;; No empty promises, just an empty list.
                    (else
                      (let ((d (pop-with-trailing-zeros! L)))
                         (cons (delay (lazy-liz d))
                               (lazy-liz (- n 1))
                         )
                      )
                    )
              )
             )
          ))
    (force-bf-wise! (lazy-liz (pop-with-trailing-zeros! L)))
  )
)


(define (DIFF a)
  (map - (cdr a) (reverse! (cdr (reverse a))))
)

(define (mul intfun lowlim uplim)
   (let multloop ((i lowlim) (res 1))
      (cond ((> i uplim) res)
            (else (multloop (1+ i) (* res (intfun i))))
      )
   )
)

(define (add1to_the_last lista)
  (let ((rev (reverse lista)))
     (reverse! (cons (+ 1 (car rev)) (cdr rev)))
  )
)

(define (ascpart_to_prime-exps partlist)
   (if (null? partlist) partlist
       (add1to_the_last (cons (- (car partlist) 1) (DIFF partlist)))
   )
)

(define (explist->n explist)
  (if (null? explist) 1
      (mul (lambda (i) (expt (A000040 i) (list-ref explist (-1+ i))))
           1 (length explist)
      )
  )
)

(define (A129593 n) ;; Lukasiewicz-word to prime-factorization encoded partition code.
  (if (zero? n) 1
      (let* ((partlist (sort (delete-matching-items!
                                 (p->Lw (A014486->parenthesization (A014486 n)))
                                 zero?
                             )
                             <
                       )
             )
             (explist (ascpart_to_prime-exps partlist))
            )
        (explist->n explist)
      )
  )
)


;; Like A129593, but add 1 to all leaves (including the last leaf!) except the root,
;; and then consider as a partition.
(define (A129599 n) ;; Lukasiewicz-word to prime-factorization encoded partition code, variant.
  (if (zero? n) 1
      (let* ((Lword (p->Lw (A014486->parenthesization (A014486 n)))) ;; Without the last leaf.
             (partlist (sort (cons 1 (cons (car Lword) (map 1+ (cdr Lword)))) <))
             (explist (ascpart_to_prime-exps partlist))
            )
        (explist->n explist)
      )
  )
)




;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; For testing and outputting the b-files:                                  ;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


(define reversed_iota
  (lambda (n)
      (if (zero? n) (list)
          (cons n (reversed_iota (- n 1)))
      )
  )
)

(define iota (lambda (n) (reverse! (reversed_iota n))))

(define (iota0 upto_n)
   (let loop ((n upto_n) (result (list)))
      (cond ((zero? n) (cons 0 result))
            (else (loop (- n 1) (cons n result)))
      )
   )
)


(load-option 'format)

(define (Anum->str Anum)
  (string-append "A"
      (string-pad-left (if (string? Anum) Anum (number->string Anum)) 6 #\0)
  )
)

(define (Anum->Afun Anum)
  (eval (string->symbol (string-downcase (Anum->str Anum))) user-initial-environment)
)

(define (output-bfile Anum offset upto-n)
  (let* ((filename (format #f "b~a.txt" (string-tail (Anum->str Anum) 1)))
         (Afun (Anum->Afun Anum))
        )
     (call-with-output-file filename
       (lambda (outport)
          (let loop ((i offset))
            (cond ((<= i upto-n)
;;                  (format #t "~a ~a\n" i (Afun i)) ;; Too much clutter on our screens!
                    (format outport "~a ~a\n" i (Afun i))
                    (flush-output outport)
                    (loop (+ 1 i))
                  )
            )
          )
       )
     )
  )
)


;; Then call the above for example as:
;;

;; (output-bfile 057117 0 23713) ;; For creating a new b-file for oeis.org/A057117

;; (output-bfile 057118 0 23713) ;; For creating a new b-file for oeis.org/A057118
;; (output-bfile 057163 0 23713) ;; For creating a new b-file for oeis.org/A057163
;; (output-bfile 057164 0 23713) ;; For creating a new b-file for oeis.org/A057164
;; (output-bfile 069787 0 23713) ;; For creating a new b-file for oeis.org/A069787
;; (output-bfile 127301 0 23713) ;; For creating a new b-file for oeis.org/A127301
;; (output-bfile 129593 0 23713) ;; For creating a new b-file for oeis.org/A129593
;; (output-bfile 129599 0 23713) ;; For creating a new b-file for oeis.org/A129599
;; (output-bfile 395051 0 23713) ;; For creating a new b-file for oeis.org/A395051
;; (output-bfile 153240 0 23713) ;; For creating a new b-file for oeis.org/A153240

;; (output-bfile 082357 0 23713) ;; For creating a new b-file for oeis.org/A082357
;; (output-bfile 082358 0 23713) ;; For creating a new b-file for oeis.org/A082358

;; (output-bfile 402801 0 23713) ;; For creating a new b-file for oeis.org/A402801
;; (output-bfile 402802 0 23713) ;; For creating a new b-file for oeis.org/A402802


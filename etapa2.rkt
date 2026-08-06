#lang racket
(require racket/match)
(provide (all-defined-out))

;; În această etapă abstractizăm operatorii tipului PH astfel
;; încât să putem deriva ușor operațiile pentru diverse variante
;; de PH, în funcție de relația de ordine pe care se bazează
;; proprietatea de heap.
;;  - funcție afectată direct: merge
;;  - funcții afectate indirect: funcțiile care apelează merge,
;;     care vor avea nevoie să primească tipul de merge ca parametru
;;
;; Apoi, folosim tipul PH pentru a prelucra filme, unde un film
;; este reprezentat ca o structură cu 5 câmpuri: nume, rating, gen, 
;; durată, altele.
;; În Racket, există un mod simplu de a defini și manipula structuri,
;; descris în fișierul "tutorial.rkt".
;;
;; Fluxul de lucru recomandat pentru etapa 2 este:
;; - Copiați din etapa 1 funcțiile care rămân neschimbate
;; - Abstractizați după relația de ordine:
;;  * definiți operatorul mai general merge-f care primește, în plus
;;    față de merge, un comparator după care trebuie ordonate elementele
;;  * derivați din acest operator variantele cerute de merge
;;  * modificați acele funcții din etapa 1 care apelează merge, astfel
;;    încât funcția merge să fie parametru al funcției, nu un identificator
;;    legat la o valoare externă
;; - Citiți tutorialul despre structuri în Racket (fișierul "tutorial.rkt")
;; - Implementați funcțiile care prelucrează filme 


; TODO 0 (0p)
; Copiați din etapa 1 implementările funcțiilor
; de la TODO 1.

; empty-ph : PH
; out: PH-ul vid
(define empty-ph null)

; val->ph : T -> PH
; in: o valoare de un tip oarecare T
; out: PH-ul care conține doar această valoare
(define (val->ph T)
  (list T)
  )

; ph-empty? : PH -> Bool
; in: pairing heap ph
; out: true, dacă ph este vid
;      false, altfel
(define (ph-empty? ph)
  (if (null? ph)
      #t
      #f
      )
 )

; ph-root : PH -> T | Bool
; in: pairing heap ph
; out: false, dacă ph e vid
;      root(ph), altfel
(define (ph-root ph)
  (if (null? ph)
      #f
      (car ph)
      )
)
; ph-subtrees : PH -> [PH] | Bool
; in: pairing heap ph
; out: false, dacă ph e vid
;      copii(ph), altfel
(define (ph-subtrees ph)
  (if (null? ph)
      #f
      (cdr ph)
      )
  )



; TODO 1 (15p)
; Definiți funcția merge-f în formă curry, 
; astfel încât ulterior să definiți point-free
; funcțiile merge-min, merge-max și 
; merge-max-rating, ca aplicații parțiale
; ale lui merge-f.
;  - definiție point-free = o definiție care 
;    nu explicitează argumentul funcției
;   * ex: (define f add1) este o definiție point-free
;   * ex: (define (f x) (add1 x)) sau, echivalent,
;     (define f (λ (x) (add1 x))) nu sunt point-free
; merge-f = merge cu criteriul de comparație comp
; in: pairing heaps ph1, ph2, comparator comp
;     (ordinea și gruparea parametrilor
;     trebuie decisă de voi)
; out: union(ph1, ph2) astfel:
;   - union(vid, orice) = orice
;   - altfel, PH-ul cu root "mai puțin comp" 
;     devine primul fiu al celuilalt
;     (la egalitate, ph2 devine fiul lui ph1)
(define merge-f
  (lambda (comp)
    (lambda (ph1 ph2)
      (if (null? ph1)
            ph2
            (if (null? ph2)
                ph1
                (if (comp (car ph1) (car ph2))
                    (append (list (car ph2)) (list ph1) (cdr ph2)
                            )
                    (append (list (car ph1)) (list ph2) (cdr ph1)
                            )
                    )
                )
            )
        )
      )
  )

; merge-max : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 sunt max-PH-uri
; out: max-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.
(define merge-max
  (merge-f <)
  )
; merge-min : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 sunt min-PH-uri
; out: min-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.
(define merge-min
  (merge-f >)
  )

; merge-max-rating : PH x PH -> PH
; in: pairing heaps ph1, ph2
; precondiții: ph1, ph2 conțin perechi cu punct
; (nume . rating) și sunt max-PH-uri ordonate
; după rating
; out: max-PH rezultat din union(ph1, ph2)
; RESTRICȚII (5p):
;  - Definiția trebuie să fie point-free.

(define (rating-comp L1 L2)
  (if (< (cdr L1) (cdr L2))
      #t
      #f
      )
  )
  

(define merge-max-rating
   (merge-f rating-comp)
  )


; TODO 2 (10p)
; Redefiniți următoarele funcții din etapa 1 care
; apelează (direct sau indirect) merge, astfel
; încât funcția merge să fie dată ca parametru
; (pe prima poziție, ca în apelurile din checker):
;  - ph-insert
(define (ph-insert merge val ph)
  (merge ph (list val)
         )
  )
;  - list->ph

(define (list->ph merge lst)
  (if (null? lst)
      null
      (ph-insert merge (car lst) (list->ph merge (cdr lst))
                 )
      )
  )


;  - two-pass-merge-LR

(define (two-pass-merge-LR-aux merge phs acc)
  (if (null? phs)
  acc
  (if (null? acc)
      (if (null? (cdr phs))
      (merge acc (car phs))
      (two-pass-merge-LR-aux merge (cddr phs) (merge (car phs) (cadr phs))
                             )
      )
       (if (null? (cdr phs))
       (merge acc (car phs))
       (two-pass-merge-LR-aux merge (cddr phs) (merge acc (merge (car phs) (cadr phs)))
                             )
       )
       )
  )
  )

(define (two-pass-merge-LR merge phs)
  (two-pass-merge-LR-aux merge phs null)
  )

;  - ph-del-root

(define (ph-del-root merge ph)
  (if (null? ph)
      #f
      (two-pass-merge-LR merge (cdr ph))
  )
  )



;; PARTEA A DOUA (cea în care prelucrăm filme)

;; Definim un film (movie) ca pe o structură cu 5 câmpuri:   
;; nume, rating, gen, durată, altele.
(define-struct movie (name rating genre duration others) #:transparent)


; TODO 3 (10p)
; lst->movie : [Symbol, Number, Symbol, [Int], [Symbol]] -> Movie
; in: listă lst cu 5 valori, în această ordine:
;     - numele reprezentat ca simbol (ex: 'the-lives-of-others)
;     - ratingul reprezentat ca număr (ex: 8.4)
;     - genul reprezentat ca simbol (ex: 'drama)
;     - durata reprezentată ca listă de ore și minute (ex: '(2 17))
;     - altele reprezentate ca listă de simboluri (ex: '(german))
; out: obiect de tip movie instanțiat cu cele 5 valori
; RESTRICȚII (10p):
;  - Nu identificați elementele listei, ci folosiți o funcțională.
(define (lst->movie lst)
  (apply make-movie lst)
  )


; TODO 4 (10p)
; mark-as-seen : Movie -> Movie
; in: film m
; out: m actualizat astfel încât symbolul 'seen este
;      adăugat la începutul câmpului (listei) others
(define (mark-as-seen m)
  (define m2 (struct-copy movie m [others (append '(seen) (movie-others m))]))
  m2
  )


; TODO 5 (10p)
; mark-as-seen-from-list : [Movie] x [Symbol] -> [Movie]
; in: listă de filme movies, listă de nume seen
; out: lista movies actualizată astfel încât filmele
;      cu numele în lista seen sunt marcate ca văzute
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.

(define f
  (lambda (x)
    (lambda (y)  
     (if (null? (filter (eq2? (movie-name y)) x))
         y
         (mark-as-seen y)
         )
      )
    )
  )

(define eq2?
  (lambda (x)
    (lambda (y)
      (eq? x y)
      )
    )
  )

(define (mark-as-seen-from-list movies seen)
  (map (f seen) movies)
)

 
; TODO 6 (10p)
; extract-seen : [Movie] -> [Symbol]
; in: listă de filme movies
; out: lista numelor filmelor văzute din lista movies
;      (văzut = lista others conține 'seen)
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Nu folosiți funcționale de tip fold.
;  - Folosiți cel puțin o funcțională.

(define (seen? L)
  (symbol=? L 'seen)
  )

(define (seen-others? others)
   (if (null? (filter seen? (movie-others others)))
       null
       (movie-name others))
  )
(define (null-inv? L)
  (if (null? L)
      #f
      #t
      )
  )
           
(define (extract-seen movies)
  (filter null-inv? (map seen-others? movies))
)


; TODO 7 (15p)
; rating-stats : [Movie] -> (Number, Number)
; in: listă de filme movies
; out: pereche (rating-mediu-seen . rating-mediu-unseen)
;  - rating-mediu-seen = media rating-urilor filmelor văzute
;  - analog pentru unseen și filmele nevăzute
; (dacă nu există filme de un anumit fel, media este 0)
; RESTRICȚII
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.
;  - Nu parcurgeți filmele din listă (sau părți ale listei)
;    mai mult decât o dată.

(define (rating-sum x y)
  (if (null? (seen-others? x))
      (append (list (cons (car (car y)) (+ (cdr (car y)) (movie-rating x)))) (list (cons (car (car (cdr y ))) (+ (cdr (car (cdr y ))) 1))))
      (append (list (cons (+ (car (car y)) (movie-rating x)) (cdr (car y)))) (list (cons (+ (car (car (cdr y ))) 1)(cdr (car (cdr y ))))))
  )
  )

(define (rating-mean L)
  (if (eq? (car (car (cdr L))) 0)
      (if (eq? (cdr (car (cdr L))) 0)
          (cons 0 0)
          (cons 0  (/ (cdr (car L)) (cdr (car (cdr L)))))
          )
      (if (eq? (cdr (car (cdr L))) 0)
          (cons (/ (car (car L)) (car (car (cdr L)))) 0)
          (cons (/ (car (car L)) (car (car (cdr L)))) (/ (cdr (car L)) (cdr (car (cdr L)))))
          )
      )
  )


(define (rating-stats movies)
  (rating-mean (foldl rating-sum '((0 . 0) (0 . 0)) movies))
  )


; TODO 8 (10p)
; extract-name-rating : [Movie] -> [(Symbol, Number)]
; in: listă de filme movies
; out: listă de perechi (nume . rating) 
;      (o pereche pentru fiecare film din movies)
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Folosiți cel puțin o funcțională.

(define (extract-name-aux x y)
  (append y (list (cons (movie-name x) (movie-rating x))))
  )
  


(define (extract-name-rating movies)
  (foldl extract-name-aux null movies)
  )


; TODO 9 (10p)
; make-rating-ph : [Movie] -> PH
; in: listă de filme movies
; out: max-PH care conține perechile (nume . rating)
;      corespunzătoare filmelor din movies
;      (cu ordonare după rating)
;  - se inserează ultima pereche în PH-ul vid
;  - ...
;  - se inserează prima pereche în PH-ul de până acum

(define (insert-aux x y)
  (ph-insert merge-max-rating x y)
  )
  

(define (make-rating-ph movies)
  (foldr insert-aux null (extract-name-rating movies))
  )


; TODO 10 (10p)
; before? : T1 x T2 x List
;           (List este o listă eterogenă)
; in: valori oarecare a, b, listă oarecare List
; out: true, dacă a = b sau a apare înaintea lui b în List
;      false, altfel
; RESTRICȚII (10p):
;  - Nu folosiți recursivitate explicită.
;  - Identificați în Help Desk funcționala findf
;    și folosiți-o.

(define before-aux
  (lambda (x)
    (lambda (y)  
      (if (eq? x y)
          #t
          #f
          )
      )
    )
  )

(define before-acc
  (lambda (a)
    (lambda (b)
      (lambda (L acc)
          (if (eq? (findf (before-aux a) (list L)) #f)
              (if (eq? (findf (before-aux b) (list L)) #f)
                  acc
                  (if (null? acc)
                      (append acc (list (findf (before-aux b) (list L))))
                      acc
                      )
                  )
              (if (null? acc)
                  (append acc (list (findf (before-aux a) (list L))))
                  acc
                  )
              )
          )
                
      )
    )
  )


(define (before? a b L)
  (if (eq? a b)
      #t
      (if (eq?(findf (before-aux a) L) #f)
          (if (eq? (findf (before-aux b) L) #f)
              #f
              #f
              )
          (if (eq? (findf (before-aux b) L) #f)
              #t
              (if (equal? (foldl ((before-acc a) b) null L) (list b))
                  #f
                  #t
                  )
              )
          )
      )
  )


; TODO 11 (10p)
; make-genre-ph : [Movie] x [Symbol] -> PH
; in: listă de filme movies, listă de genuri genres
; out: PH care conține filme, astfel încât genul
;      unui nod părinte să apară în lista genres
;      înaintea genului fiilor săi      
;      (conform definiției din funcția before?)
;  - se inserează ultimul film în PH-ul vid
;  - ...
;  - se inserează primul film în PH-ul de până acum
; observație: când se inserează un film de același
; gen cu root-ul curent, noul film devine fiul
; root-ului

(define before-comp
  (lambda (genres)
     (lambda (x y)
       (if (equal? (movie-genre x) (movie-genre y))
           #f
           (if (equal? (before? (movie-genre y) (movie-genre x) genres) #t)
               #t
               (if (equal? (before? (movie-genre x) (movie-genre y) genres) #f)
                   #t
                   #f
               )
               )
           )
       )
    )
  )
  

(define merge-before
  (lambda (genres)
    (merge-f (before-comp genres))
    )
  )

(define genre-f
  (lambda (genres)
    (lambda (x y)
      (ph-insert (merge-before genres) x y)
      )
    )
  )

(define (make-genre-ph movies genres)
  (foldr (genre-f genres) null movies)
  )

(define m10  (make-movie 'hundreds-of-beavers  10 'comedy    '(1 48) '(slapstick action)))
(define m9   (make-movie '12-angry-men         9  'drama     '(1 36) '(legal)))
(define m8   (make-movie 'manchurian-candidate 8  'thriller  '(2 06) '(spy tragedy)))
(define m7   (make-movie 'm*a*s*h              7  'comedy    '(1 56) '(satire drama)))
(define m6   (make-movie 'pulse-kairo          6  'horror    '(1 59) '(supernatural mystery)))
(define m5   (make-movie 'trap                 5  'horror    '(1 45) '(crime thriller)))
(define ms10 (make-movie 'rear-window          10 'thriller  '(1 52) '(seen drama suspense)))
(define ms9  (make-movie 'm                    9  'thriller  '(1 39) '(seen crime mystery)))
(define ms8  (make-movie 'menilmontant         8  'drama     '(0 38) '(seen tragedy short)))
(define ms7  (make-movie 'neo-tokyo            7  'animation '(0 50) '(seen scifi fantasy)))
(define ms3  (make-movie 'maniac               3  'horror    '(0 51) '(seen b-horror)))


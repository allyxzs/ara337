#lang racket
;; categorias.rkt — categorias concretas: Set, Mon, Grp e Pos.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Um morfismo é representado por uma tabela (alist) total entre os
;; elementos do objeto de origem e os do objeto de destino. Isso torna
;; a composição uma operação concreta e testável, e os axiomas de
;; categoria podem ser verificados por enumeração em objetos pequenos.

(provide (all-defined-out))

;; ---------- Objetos ----------

(struct conj (elems) #:transparent)
;; Um conjunto finito. `elems` é a lista ordenada de elementos distintos.

(struct monoide (elems op e) #:transparent)
;; `op` é uma tabela: ((a . b) . c). `e` é o elemento neutro.

(struct grupo (elems op e inv) #:transparent)
;; `op` é uma tabela: ((a . b) . c). `inv` é uma tabela: (a . a^-1).

(struct poset (elems le) #:transparent)
;; `le` é a lista de pares (a . b) com a <= b (inclui a reflexividade).

;; ---------- Morfismos ----------

(struct mor (nome origem destino mapa) #:transparent)
;; `mapa` é uma tabela total: (x . y), com x nos elementos da origem.

;; ---------- Categorias ----------

(struct cat (nome objetos homs) #:transparent)
;; `homs` é uma tabela: ((origem . destino) . (lista mor ...)).

;; ---------- Tabelas de operação ----------

(define (tabela-op elems op)
  (for*/list ([a elems] [b elems])
    (cons (cons a b) (op a b))))

(define (aplicar-op op a b)
  (cdr (assoc (cons a b) op)))

(define (tabela-inv elems inv)
  (for/list ([a elems]) (cons a (inv a))))

;; ---------- Mapas (funções como tabelas) ----------

(define (mapa-identidade elems)
  (for/list ([x elems]) (cons x x)))

(define (aplicar-mapa mapa x)
  (cdr (assoc x mapa)))

(define (compor-mapas g f)
  ;; (g após f): x |-> g(f(x)).
  (for/list ([par f])
    (cons (car par) (aplicar-mapa g (cdr par)))))

(define (compor g f)
  ;; Compõe morfismos: (compor g f) = g ∘ f. Exige destino de f = origem de g.
  (unless (equal? (mor-destino f) (mor-origem g))
    (error 'compor "morfismos não componíveis: ~a -> ~a e ~a -> ~a"
           (mor-origem f) (mor-destino f) (mor-origem g) (mor-destino g)))
  (mor (format "~a ∘ ~a" (mor-nome g) (mor-nome f))
       (mor-origem f) (mor-destino g)
       (compor-mapas (mor-mapa g) (mor-mapa f))))

(define (mor-identidade objeto elems)
  (mor "id" objeto objeto (mapa-identidade elems)))

(define (mor-igual? f g)
  (and (equal? (mor-origem f) (mor-origem g))
       (equal? (mor-destino f) (mor-destino g))
       (equal? (mor-mapa f) (mor-mapa g))))

;; ---------- Enumeração de funções ----------

(define (todas-funcoes elems-a elems-b)
  ;; Todas as tabelas totais de A em B. |B|^|A| tabelas.
  (if (null? elems-a)
      (list '())
      (for*/list ([y elems-b]
                  [resto (todas-funcoes (cdr elems-a) elems-b)])
        (cons (cons (car elems-a) y) resto))))

(define (produto-cartesiano as bs)
  (for*/list ([a as] [b bs]) (cons a b)))

;; ---------- Hom-sets ----------

(define (hom-set a b)
  ;; Todos os morfismos de Set entre dois conjuntos.
  (define nome-a (format "~a" (conj-elems a)))
  (define nome-b (format "~a" (conj-elems b)))
  (for/list ([m (todas-funcoes (conj-elems a) (conj-elems b))]
             [i (in-naturals 1)])
    (mor (format "f~a:~a->~a" i nome-a nome-b) a b m)))

(define (preserva-op? mapa m n)
  (and (equal? (aplicar-mapa mapa (monoide-e m)) (monoide-e n))
       (for/and ([par (monoide-op m)])
         (equal? (aplicar-mapa mapa (cdr par))
                 (aplicar-op (monoide-op n)
                             (aplicar-mapa mapa (caar par))
                             (aplicar-mapa mapa (cdar par)))))))

(define (hom-mon m n)
  (define (rotulo i) (format "h~a" i))
  (for/list ([t (todas-funcoes (monoide-elems m) (monoide-elems n))]
             [i (in-naturals 1)]
             #:when (preserva-op? t m n))
    (mor (rotulo i) m n t)))

(define (preserva-op-grp? mapa g h)
  (for/and ([par (grupo-op g)])
    (equal? (aplicar-mapa mapa (cdr par))
            (aplicar-op (grupo-op h)
                        (aplicar-mapa mapa (caar par))
                        (aplicar-mapa mapa (cdar par))))))

(define (hom-grp g h)
  (for/list ([t (todas-funcoes (grupo-elems g) (grupo-elems h))]
             [i (in-naturals 1)]
             #:when (preserva-op-grp? t g h))
    (mor (format "h~a" i) g h t)))

(define (monotona? mapa p q)
  (for/and ([par (poset-le p)])
    (member (cons (aplicar-mapa mapa (car par))
                  (aplicar-mapa mapa (cdr par)))
            (poset-le q))))

(define (hom-pos p q)
  (for/list ([t (todas-funcoes (poset-elems p) (poset-elems q))]
             [i (in-naturals 1)]
             #:when (monotona? t p q))
    (mor (format "h~a" i) p q t)))

;; ---------- Construtores de categorias ----------

(define (elems-de obj)
  (cond [(conj? obj) (conj-elems obj)]
        [(monoide? obj) (monoide-elems obj)]
        [(grupo? obj) (grupo-elems obj)]
        [(poset? obj) (poset-elems obj)]))

(define (categoria-set objetos)
  (define homs
    (for*/list ([a objetos] [b objetos])
      (cons (cons a b) (hom-set a b))))
  (cat "Set" objetos homs))

(define (categoria-mon monoides)
  (define homs
    (for*/list ([a monoides] [b monoides])
      (cons (cons a b) (hom-mon a b))))
  (cat "Mon" monoides homs))

(define (categoria-grp grupos)
  (define homs
    (for*/list ([a grupos] [b grupos])
      (cons (cons a b) (hom-grp a b))))
  (cat "Grp" grupos homs))

(define (categoria-pos posets)
  (define homs
    (for*/list ([a posets] [b posets])
      (cons (cons a b) (hom-pos a b))))
  (cat "Pos" posets homs))

(define (hom-da cat a b)
  (cdr (assoc (cons a b) (cat-homs cat))))

(define (todos-morfismos cat)
  (append-map cdr (cat-homs cat)))

(define (identidade cat obj)
  (mor "id" obj obj (mapa-identidade (elems-de obj))))

;; ---------- Verificação dos axiomas ----------

(define (verificar-axiomas cat)
  ;; Devolve a lista de falhas (vazia = axiomas satisfeitos).
  ;; Verifica identidade à esquerda/direita e associatividade em
  ;; todos os morfismos componíveis da categoria.
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (for ([f (todos-morfismos cat)])
    (define id-a (identidade cat (mor-origem f)))
    (define id-b (identidade cat (mor-destino f)))
    (unless (mor-igual? (compor id-b f) f)
      (falha! (format "id à esquerda falha para ~a" (mor-nome f))))
    (unless (mor-igual? (compor f id-a) f)
      (falha! (format "id à direita falha para ~a" (mor-nome f)))))
  (for* ([f (todos-morfismos cat)]
         [g (todos-morfismos cat)]
         #:when (equal? (mor-destino f) (mor-origem g))
         [h (todos-morfismos cat)]
         #:when (equal? (mor-destino g) (mor-origem h)))
    (unless (mor-igual? (compor h (compor g f))
                        (compor (compor h g) f))
      (falha! (format "associatividade falha para ~a, ~a, ~a"
                      (mor-nome f) (mor-nome g) (mor-nome h)))))
  (reverse falhas))

;; ---------- Objetos concretos ----------

(define conj-vazio (conj '()))
(define conj-um (conj '(x)))
(define conj-dois (conj '(a b)))
(define conj-tres (conj '(1 2 3)))

(define (monoide-zn n)
  (define elems (range n))
  (monoide elems
           (tabela-op elems (lambda (a b) (modulo (+ a b) n)))
           0))

(define mon-trivial (monoide '(0) (tabela-op '(0) (lambda (a b) 0)) 0))
(define mon-z2 (monoide-zn 2))
(define mon-z3 (monoide-zn 3))

(define (grupo-zn n)
  (define elems (range n))
  (grupo elems
         (tabela-op elems (lambda (a b) (modulo (+ a b) n)))
         0
         (tabela-inv elems (lambda (a) (modulo (- a) n)))))

(define grp-z2 (grupo-zn 2))
(define grp-z3 (grupo-zn 3))

(define (perm-aplicar p i)
  (list-ref p (sub1 i)))

(define (perm-comp p q)
  ;; (p após q): i |-> p(q(i)).
  (for/list ([i '(1 2 3)]) (perm-aplicar p (perm-aplicar q i))))

(define (perm-inv p)
  (define inv (make-vector 3 0))
  (for ([i '(1 2 3)])
    (vector-set! inv (sub1 (perm-aplicar p i)) i))
  (vector->list inv))

(define grp-s3
  (let* ([elems '((1 2 3) (1 3 2) (2 1 3) (2 3 1) (3 1 2) (3 2 1))]
         [op (tabela-op elems perm-comp)])
    (grupo elems op '(1 2 3) (tabela-inv elems perm-inv))))

(define (poset-cadeia n)
  ;; Cadeia 0 <= 1 <= ... <= n-1.
  (define elems (range n))
  (poset elems
         (for*/list ([a elems] [b elems] #:when (<= a b))
           (cons a b))))

(define pos-c1 (poset-cadeia 1))
(define pos-c2 (poset-cadeia 2))
(define pos-c3 (poset-cadeia 3))
(define pos-a2 (poset '(a b) '((a . a) (b . b))))
;; Anticadeia de 2 elementos: só as reflexividades.

;; ---------- Categorias de demonstração ----------

(define cat-set-demo
  (categoria-set (list conj-vazio conj-um conj-dois conj-tres)))

(define cat-mon-demo
  (categoria-mon (list mon-trivial mon-z2 mon-z3)))

(define cat-grp-demo
  (categoria-grp (list grp-z2 grp-z3 grp-s3)))

(define cat-pos-demo
  (categoria-pos (list pos-c1 pos-c2 pos-c3 pos-a2)))

(define (categoria-por-nome nome)
  (case nome
    [("set") cat-set-demo]
    [("mon") cat-mon-demo]
    [("grp") cat-grp-demo]
    [("pos") cat-pos-demo]
    [else #f]))

;; ---------- Produtos, coprodutos, terminal, inicial, equalizador (Set) ----------

(define (produto-conj a b)
  (conj (produto-cartesiano (conj-elems a) (conj-elems b))))

(define (proj1 a b)
  (mor "π₁" (produto-conj a b) a
       (for/list ([par (produto-cartesiano (conj-elems a) (conj-elems b))])
         (cons par (car par)))))

(define (proj2 a b)
  (mor "π₂" (produto-conj a b) b
       (for/list ([par (produto-cartesiano (conj-elems a) (conj-elems b))])
         (cons par (cdr par)))))

(define (mediar-produto a b x f g)
  ;; Dado f : X -> A e g : X -> B, o único h : X -> A×B com π₁∘h = f e π₂∘h = g.
  (mor "<f,g>" x (produto-conj a b)
       (for/list ([el (conj-elems x)])
         (cons el (cons (aplicar-mapa (mor-mapa f) el)
                        (aplicar-mapa (mor-mapa g) el))))))

(define (coproduto-conj a b)
  (conj (append (for/list ([x (conj-elems a)]) (list 'esq x))
                (for/list ([y (conj-elems b)]) (list 'dir y)))))

(define (inj1 a b)
  (mor "i₁" a (coproduto-conj a b)
       (for/list ([x (conj-elems a)]) (cons x (list 'esq x)))))

(define (inj2 a b)
  (mor "i₂" b (coproduto-conj a b)
       (for/list ([y (conj-elems b)]) (cons y (list 'dir y)))))

(define objeto-terminal conj-um)
(define objeto-inicial conj-vazio)

(define (equalizador f g)
  ;; {x ∈ A | f(x) = g(x)}, com a inclusão em A.
  ;; Exige mesma origem e mesmo destino.
  (define a (mor-origem f))
  (define eq-elems
    (filter (lambda (x)
              (equal? (aplicar-mapa (mor-mapa f) x)
                      (aplicar-mapa (mor-mapa g) x)))
            (conj-elems a)))
  (values (conj eq-elems)
          (mor "eq" (conj eq-elems) a (mapa-identidade eq-elems))))

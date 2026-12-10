#lang racket
;; funtores.rkt — funtores entre categorias concretas.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Um funtor preserva identidades e composição; as leis são verificadas
;; por enumeração nos testes. O funtor Hom(-, A) é contravariante:
;; F(g ∘ f) = F(f) ∘ F(g).

(require "categorias.rkt")

(provide (all-defined-out))

(struct funtor (nome origem destino mapa-obj mapa-mor) #:transparent)
;; mapa-obj : objeto -> objeto
;; mapa-mor : mor -> mor

(struct funtor-contra (nome origem destino mapa-obj mapa-mor) #:transparent)
;; Funtor contravariante: inverte o sentido dos morfismos.

;; ---------- Funtores de esquecimento ----------

(define (esquecer-objeto obj)
  ;; O conjunto subjacente de um monoide, grupo ou poset.
  (conj (elems-de obj)))

(define funtor-esq-grp
  (funtor "U : Grp -> Set" cat-grp-demo cat-set-demo
          esquecer-objeto
          (lambda (f) (mor (mor-nome f)
                           (esquecer-objeto (mor-origem f))
                           (esquecer-objeto (mor-destino f))
                           (mor-mapa f)))))

(define funtor-esq-mon
  (funtor "U : Mon -> Set" cat-mon-demo cat-set-demo
          esquecer-objeto
          (lambda (f) (mor (mor-nome f)
                           (esquecer-objeto (mor-origem f))
                           (esquecer-objeto (mor-destino f))
                           (mor-mapa f)))))

;; ---------- Identidade e constante ----------

(define (funtor-identidade cat)
  (funtor "Id" cat cat values values))

(define (funtor-constante cat objeto)
  (funtor (format "K_~a" objeto) cat cat-set-demo
          (lambda (_) objeto)
          (lambda (f) (identidade cat-set-demo objeto))))

;; ---------- Produto ----------

(define (funtor-produto a b)
  ;; O produto A×B em Set, com as projeções. Não é um funtor no sentido
  ;; usual de uma só variável: é o funtor Set×Set -> Set avaliado em (A,B).
  (values (produto-conj a b) (proj1 a b) (proj2 a b)))

;; ---------- Funtor lista (listas curtas, comprimento <= 2) ----------

(define (listas-curtas elems)
  ;; Todas as listas de comprimento 0, 1 ou 2 sobre `elems`.
  ;; O conjunto é finito, e `map` preserva o comprimento: é um subfuntor
  ;; do funtor lista usual.
  (append (list '())
          (for/list ([x elems]) (list x))
          (for*/list ([x elems] [y elems]) (list x y))))

(define (mapa-lista mapa)
  ;; A ação de `map` sobre listas: aplica a função a cada elemento.
  (lambda (lst) (map (lambda (x) (aplicar-mapa mapa x)) lst)))

(define (funtor-lista-obj a)
  (conj (listas-curtas (conj-elems a))))

(define (funtor-lista-mor f)
  (define origem (funtor-lista-obj (mor-origem f)))
  (define destino (funtor-lista-obj (mor-destino f)))
  (mor (format "List(~a)" (mor-nome f)) origem destino
       (for/list ([lst (conj-elems origem)])
         (cons lst ((mapa-lista (mor-mapa f)) lst)))))

(define funtor-lista
  (funtor "List : Set -> Set" cat-set-demo cat-set-demo
          funtor-lista-obj
          funtor-lista-mor))

;; ---------- Funtor livre (Monóide livre, via propriedade universal) ----------

(struct monoide-livre (geradores) #:transparent)
;; O monoide livre F(X) é infinito: suas palavras não cabem numa tabela.
;; Trabalhamos com a propriedade universal: um homomorfismo de F(X) é
;; determinado pelas imagens dos geradores, e as palavras até comprimento
;; 2 bastam para exibir os cálculos.

(define (palavras-de-comprimento geradores n)
  ;; Palavras de comprimento exatamente n sobre os geradores.
  (if (= n 0)
      (list '())
      (for*/list ([w (palavras-de-comprimento geradores (sub1 n))]
                  [g geradores])
        (append w (list g)))))

(define (palavras-ate geradores n)
  ;; Todas as palavras de comprimento <= n sobre os geradores.
  (apply append
         (for/list ([k (in-range (add1 n))])
           (palavras-de-comprimento geradores k))))

(define (livre-aplicar mapa-geradores palavra)
  ;; F(f) numa palavra: aplica f a cada letra. `mapa-geradores` é a
  ;; tabela da função f : X -> Y entre os conjuntos de geradores.
  (map (lambda (letra) (aplicar-mapa mapa-geradores letra)) palavra))

(define (livre-hom-imagens geradores imagens)
  ;; Um homomorfismo F(X) -> M é determinado pela tabela
  ;; `imagens` : gerador -> elemento de M. Devolve a função que avalia
  ;; uma palavra: multiplica as imagens das letras em M.
  (lambda (palavra mon)
    (foldl (lambda (letra acc)
             (aplicar-op (monoide-op mon)
                         acc
                         (aplicar-mapa imagens letra)))
           (monoide-e mon)
           palavra)))

(define (contar-hom-livre geradores mon)
  ;; |Hom_Mon(F(X), M)| = |M|^|X|: um hom é determinado pelas imagens
  ;; dos geradores, que podem ser escolhidas livremente em M.
  (expt (length (monoide-elems mon)) (length geradores)))

(define (contar-funcoes a b)
  ;; |Hom_Set(A, B)| = |B|^|A|.
  (expt (length (conj-elems b)) (length (conj-elems a))))

;; ---------- Funtor Hom (contravariante) ----------

(define (hom-objeto a b)
  ;; Hom(A, B) como conjunto: seus elementos são as tabelas dos mapas.
  (conj (todas-funcoes (conj-elems a) (conj-elems b))))

(define (funtor-hom-objeto a x)
  ;; Hom(-, A) aplicado a X: o conjunto de todos os mapas X -> A.
  (hom-objeto x a))

(define (funtor-hom-mor a f)
  ;; f : X -> Y  |->  Hom(f, A) : Hom(Y, A) -> Hom(X, A), pré-composição.
  (define origem (funtor-hom-objeto a (mor-destino f)))
  (define destino (funtor-hom-objeto a (mor-origem f)))
  (mor (format "Hom(~a,~a)" (mor-nome f) a) origem destino
       (for/list ([h (conj-elems origem)])
         (cons h (compor-mapas h (mor-mapa f))))))

(define (funtor-hom a)
  (funtor-contra (format "Hom(-, ~a) : Set^op -> Set" a)
                 cat-set-demo cat-set-demo
                 (lambda (x) (funtor-hom-objeto a x))
                 (lambda (f) (funtor-hom-mor a f))))

;; ---------- Verificação das leis de funtor ----------

(define (leis-funtor? fun)
  ;; Verifica F(id) = id e F(g ∘ f) = F(g) ∘ F(f) em todos os morfismos
  ;; da categoria de origem. Devolve a lista de falhas.
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (define cat-o (funtor-origem fun))
  (for ([obj (cat-objetos cat-o)])
    (define f-id ((funtor-mapa-mor fun) (identidade cat-o obj)))
    (define id-dest (identidade (funtor-destino fun)
                                ((funtor-mapa-obj fun) obj)))
    (unless (mor-igual? f-id id-dest)
      (falha! (format "F(id) != id em ~a" obj))))
  (for* ([f (todos-morfismos cat-o)]
         [g (todos-morfismos cat-o)]
         #:when (equal? (mor-destino f) (mor-origem g)))
    (define fg ((funtor-mapa-mor fun) (compor g f)))
    (define gf (compor ((funtor-mapa-mor fun) g)
                       ((funtor-mapa-mor fun) f)))
    (unless (mor-igual? fg gf)
      (falha! (format "F(g∘f) != F(g)∘F(f) para ~a, ~a"
                      (mor-nome f) (mor-nome g)))))
  (reverse falhas))

(define (leis-funtor-contra? fun)
  ;; Leis do funtor contravariante: F(id) = id e
  ;; F(g ∘ f) = F(f) ∘ F(g) (a ordem inverte).
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (define cat-o (funtor-contra-origem fun))
  (for ([obj (cat-objetos cat-o)])
    (define f-id ((funtor-contra-mapa-mor fun) (identidade cat-o obj)))
    (define id-dest (identidade (funtor-contra-destino fun)
                                ((funtor-contra-mapa-obj fun) obj)))
    (unless (mor-igual? f-id id-dest)
      (falha! (format "F(id) != id em ~a" obj))))
  (for* ([f (todos-morfismos cat-o)]
         [g (todos-morfismos cat-o)]
         #:when (equal? (mor-destino f) (mor-origem g)))
    (define fg ((funtor-contra-mapa-mor fun) (compor g f)))
    (define gf (compor ((funtor-contra-mapa-mor fun) f)
                       ((funtor-contra-mapa-mor fun) g)))
    (unless (mor-igual? fg gf)
      (falha! (format "F(g∘f) != F(f)∘F(g) para ~a, ~a"
                      (mor-nome f) (mor-nome g)))))
  (reverse falhas))

(define (funtor-por-nome nome)
  (case nome
    [("esquecimento-grp") funtor-esq-grp]
    [("esquecimento-mon") funtor-esq-mon]
    [("lista") funtor-lista]
    [("hom") (funtor-hom conj-dois)]
    [else #f]))

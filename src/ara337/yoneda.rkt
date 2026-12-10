#lang racket
;; yoneda.rkt — o lema de Yoneda em categorias pequenas.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Para todo funtor F : C^op -> Set e todo objeto A de C, há uma bijeção
;;     Nat(Hom(-, A), F) ≅ F(A)
;; que manda a transformação natural η no elemento η_A(id_A), e manda
;; a ∈ F(A) na transformação η^a com η^a_X(h) = F(h)(a).
;; Aqui C é a subcategoria plena de Set com objetos A = {1} e B = {x, y},
;; e F = Hom(-, B). Então |F(A)| = 2 e há exatamente 2 transformações
;; naturais — verificadas por enumeração exaustiva de todas as famílias.

(require "categorias.rkt" "funtores.rkt")

(provide (all-defined-out))

(define yoneda-a (conj '(1)))
(define yoneda-b (conj '(x y)))

(define cat-yoneda
  (categoria-set (list yoneda-a yoneda-b)))

(define (presheaf-hom-b)
  ;; F = Hom(-, B) : C^op -> Set.
  ;; F(X) = conjunto de mapas X -> B; F(f) = pré-composição por f.
  (values
   (lambda (x) (hom-objeto x yoneda-b))
   (lambda (f) (funtor-hom-mor yoneda-b f))))

(define (yoneda-eta a)
  ;; A transformação natural η^a : Hom(-, A) => F associada a a ∈ F(A):
  ;; η^a_X(h) = F(h)(a) = a ∘ h.
  (define-values (f-obj f-mor) (presheaf-hom-b))
  (define componentes
    (for/list ([x (cat-objetos cat-yoneda)])
      (define hom-xa (funtor-hom-objeto yoneda-a x))
      (define fx (f-obj x))
      (cons x
            (mor (format "η^~a" a) hom-xa fx
                 (for/list ([h (conj-elems hom-xa)])
                   ;; h : X -> A; F(h)(a) = a ∘ h.
                   (cons h (compor-mapas a h)))))))
  (transf-natural-like componentes))

(struct transf-natural-like (componentes) #:transparent)

(define (yoneda-eta-componente eta x)
  (cdr (assoc x (transf-natural-like-componentes eta))))

(define (yoneda-natural? eta)
  ;; Verifica a naturalidade de η : Hom(-, A) => F em todos os morfismos
  ;; de C. Devolve a lista de falhas.
  (define-values (f-obj f-mor) (presheaf-hom-b))
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (for ([f (todos-morfismos cat-yoneda)])
    (define x (mor-origem f))
    (define y (mor-destino f))
    ;; Quadrado: η_X ∘ Hom(f, A) = F(f) ∘ η_Y.
    (define hom-f-a (funtor-hom-mor yoneda-a f))
    (define lado1 (compor (yoneda-eta-componente eta x) hom-f-a))
    (define lado2 (compor (f-mor f) (yoneda-eta-componente eta y)))
    (unless (mor-igual? lado1 lado2)
      (falha! (format "quadrado falha para ~a" (mor-nome f)))))
  (reverse falhas))

(define (todas-familias)
  ;; Todas as famílias de componentes η_X : Hom(X, A) -> F(X), sem
  ;; exigir naturalidade. São |F(A)|^(...) na verdade o produto, sobre
  ;; os objetos, do número de mapas Hom(X,A) -> F(X).
  (define-values (f-obj f-mor) (presheaf-hom-b))
  (define por-objeto
    (for/list ([x (cat-objetos cat-yoneda)])
      (define hom-xa (conj-elems (funtor-hom-objeto yoneda-a x)))
      (define fx (conj-elems (f-obj x)))
      (for/list ([m (todas-funcoes hom-xa fx)])
        (cons x (mor "η" (funtor-hom-objeto yoneda-a x) (f-obj x) m)))))
  (for*/list ([ca (car por-objeto)]
              [cb (cadr por-objeto)])
    (transf-natural-like (list ca cb))))

(define (yoneda-naturais)
  ;; As famílias que são naturais — devem ser exatamente |F(A)| = 2.
  (filter (lambda (eta) (null? (yoneda-natural? eta)))
          (todas-familias)))

(define (yoneda-elementos-fa)
  ;; F(A) = Hom(A, B): os 2 mapas {1} -> {x, y}.
  (conj-elems (hom-objeto yoneda-a yoneda-b)))

(define (yoneda-bijecao)
  ;; A bijeção Nat(Hom(-,A), F) ≅ F(A): para cada a ∈ F(A), η^a;
  ;; para cada η natural, η_A(id_A). Devolve (valores . confere?).
  (define naturais (yoneda-naturais))
  (define fa (yoneda-elementos-fa))
  (define id-a (identidade cat-yoneda yoneda-a))
  (define (eta-em-id eta)
    (aplicar-mapa (mor-mapa (yoneda-eta-componente eta yoneda-a))
                  (mor-mapa id-a)))
  (define imagens (map eta-em-id naturais))
  (values naturais
          fa
          (and (= (length naturais) (length fa))
               (equal? (sort imagens string<? #:key (lambda (x) (format "~a" x)))
                       (sort fa string<? #:key (lambda (x) (format "~a" x)))))))

#lang racket
;; naturais.rkt — transformações naturais entre funtores.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Uma transformação natural η : F => G é uma família de morfismos
;; η_X : F(X) -> G(X) tal que, para todo f : X -> Y, o quadrado
;;       F(X) --η_X--> G(X)
;;        | F(f)        | G(f)
;;        v             v
;;       F(Y) --η_Y--> G(Y)
;; comuta: G(f) ∘ η_X = η_Y ∘ F(f).

(require "categorias.rkt" "funtores.rkt")

(provide (all-defined-out))

(struct transf-natural (nome funtor-f funtor-g componentes) #:transparent)
;; componentes: tabela (objeto . mor), um morfismo F(X) -> G(X) por objeto.

(define (componente eta obj)
  (cdr (assoc obj (transf-natural-componentes eta))))

(define (natural? eta)
  ;; Verifica a condição de naturalidade em todos os morfismos da
  ;; categoria de origem. Devolve a lista de falhas.
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (define f-fun (transf-natural-funtor-f eta))
  (define g-fun (transf-natural-funtor-g eta))
  (define cat-o (funtor-origem f-fun))
  (for ([f (todos-morfismos cat-o)])
    (define x (mor-origem f))
    (define y (mor-destino f))
    (define lado1 (compor ((funtor-mapa-mor g-fun) f) (componente eta x)))
    (define lado2 (compor (componente eta y) ((funtor-mapa-mor f-fun) f)))
    (unless (mor-igual? lado1 lado2)
      (falha! (format "quadrado não comuta para ~a : ~a -> ~a"
                      (mor-nome f) x y))))
  (reverse falhas))

;; ---------- Exemplos clássicos (sobre Set) ----------

(define cat-teste
  ;; Categoria pequena para testar naturalidade: objetos de 1 e 2 elementos.
  (categoria-set (list conj-um conj-dois)))

(define funtor-id-set (funtor-identidade cat-set-demo))

(define funtor-const-n
  ;; K_N : Set -> Set, o funtor constante no conjunto ℕ truncado {0,1,2}.
  (funtor "K_N : Set -> Set" cat-set-demo cat-set-demo
          (lambda (_) (conj '(0 1 2)))
          (lambda (_) (identidade cat-set-demo (conj '(0 1 2))))))

(define (eta-singleton)
  ;; η : Id => List, η_X(x) = (x). A unidade da mônada lista.
  (transf-natural
   "η : Id => List (singleton)"
   funtor-id-set funtor-lista
   (for/list ([obj (cat-objetos cat-set-demo)])
     (cons obj
           (mor "η" obj (funtor-lista-obj obj)
                (for/list ([x (conj-elems obj)]) (cons x (list x))))))))

(define (eta-reverso)
  ;; ρ : List => List, ρ_X = reverse. Natural porque map comuta com reverse.
  (transf-natural
   "ρ : List => List (reverso)"
   funtor-lista funtor-lista
   (for/list ([obj (cat-objetos cat-set-demo)])
     (define lx (funtor-lista-obj obj))
     (cons obj
           (mor "ρ" lx lx
                (for/list ([lst (conj-elems lx)]) (cons lst (reverse lst))))))))

(define (eta-comprimento)
  ;; λ : List => K_N, λ_X = comprimento da lista.
  (transf-natural
   "λ : List => K_N (comprimento)"
   funtor-lista funtor-const-n
   (for/list ([obj (cat-objetos cat-set-demo)])
     (define lx (funtor-lista-obj obj))
     (cons obj
           (mor "λ" lx (conj '(0 1 2))
                (for/list ([lst (conj-elems lx)])
                  (cons lst (length lst))))))))

(define (eta-falsa)
  ;; Uma família que NÃO é natural: η_X(x) = a constante (a) em List(X)
  ;; (quando a ∈ X; para X = {1,2,3} usa (1)). Serve de contraexemplo:
  ;; o quadrado falha para mapas que não fixam o elemento escolhido.
  (transf-natural
   "η falsa : Id => List (constante)"
   funtor-id-set funtor-lista
   (for/list ([obj (cat-objetos cat-set-demo)])
     (define primeiro (if (null? (conj-elems obj)) '() (car (conj-elems obj))))
     (cons obj
           (mor "η?" obj (funtor-lista-obj obj)
                (for/list ([x (conj-elems obj)])
                  (cons x (list primeiro))))))))

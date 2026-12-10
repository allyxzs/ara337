#lang racket
;; monadas.rkt — mônadas Maybe e Lista, com as três leis.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Uma mônada é um endofuntor T com duas transformações naturais,
;; return : Id => T e join : T² => T, satisfazendo as leis:
;;   identidade à esquerda:  join(return(x)) = x        (bind: return(x) >>= f = f(x))
;;   identidade à direita:   join(T(return)(x)) = x     (bind: m >>= return = m)
;;   associatividade:        join(join(m)) = join(T(join)(m))
;;                           (bind: (m >>= f) >>= g = m >>= (λx. f(x) >>= g))

(provide (all-defined-out))

;; ---------- Maybe ----------

(struct just (valor) #:transparent)
(struct nothing () #:transparent)

(define (maybe? m) (or (just? m) (nothing? m)))

(define (maybe-return x) (just x))

(define (maybe-bind m f)
  (if (just? m) (f (just-valor m)) (nothing)))

(define (maybe-map f m)
  (maybe-bind m (lambda (x) (just (f x)))))

(define (maybe-join mm)
  (maybe-bind mm values))

;; ---------- Lista ----------

(define (list-return x) (list x))

(define (list-bind m f)
  (append-map f m))

(define (list-map f m)
  (map f m))

(define (list-join mm)
  (append-map values mm))

;; ---------- Composição de Kleisli ----------

(define (kleisli-comp-maybe g f)
  (lambda (x) (maybe-bind (f x) g)))

(define (kleisli-comp-list g f)
  (lambda (x) (list-bind (f x) g)))

;; ---------- Verificação das leis ----------

(define (leis-monada-maybe valores funcoes)
  ;; `valores`: lista de valores de teste. `funcoes`: lista de funções
  ;; a -> Maybe b. Devolve a lista de falhas.
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (for ([x valores])
    ;; Identidade à esquerda: return(x) >>= f = f(x).
    (for ([f funcoes])
      (unless (equal? (maybe-bind (maybe-return x) f) (f x))
        (falha! (format "Maybe: id esquerda falha em x=~a" x))))
    ;; Identidade à direita: m >>= return = m.
    (unless (equal? (maybe-bind (maybe-return x) maybe-return)
                    (maybe-return x))
      (falha! (format "Maybe: id direita falha em x=~a" x)))
    (unless (equal? (maybe-bind (nothing) maybe-return) (nothing))
      (falha! "Maybe: id direita falha em nothing")))
  ;; Associatividade: (m >>= f) >>= g = m >>= (λx. f(x) >>= g).
  (define ms (append (map maybe-return valores) (list (nothing))))
  (for* ([m ms] [f funcoes] [g funcoes])
    (unless (equal? (maybe-bind (maybe-bind m f) g)
                    (maybe-bind m (lambda (x) (maybe-bind (f x) g))))
      (falha! (format "Maybe: associatividade falha em m=~a" m))))
  (reverse falhas))

(define (leis-monada-lista valores funcoes)
  (define falhas '())
  (define (falha! msg) (set! falhas (cons msg falhas)))
  (for ([x valores])
    (for ([f funcoes])
      (unless (equal? (list-bind (list-return x) f) (f x))
        (falha! (format "Lista: id esquerda falha em x=~a" x))))
    (unless (equal? (list-bind (list-return x) list-return)
                    (list-return x))
      (falha! (format "Lista: id direita falha em x=~a" x)))
    (unless (equal? (list-bind '() list-return) '())
      (falha! "Lista: id direita falha em '()")))
  (define ms (append (map list-return valores)
                     (list '() '(1 2) '(1 2 3))))
  (for* ([m ms] [f funcoes] [g funcoes])
    (unless (equal? (list-bind (list-bind m f) g)
                    (list-bind m (lambda (x) (list-bind (f x) g))))
      (falha! (format "Lista: associatividade falha em m=~a" m))))
  (reverse falhas))

(define (kleisli-associativa-maybe? funcoes valores)
  ;; (h ∘ g) ∘ f = h ∘ (g ∘ f) na categoria de Kleisli de Maybe.
  (for*/and ([f funcoes] [g funcoes] [h funcoes] [x valores])
    (equal? ((kleisli-comp-maybe (kleisli-comp-maybe h g) f) x)
            ((kleisli-comp-maybe h (kleisli-comp-maybe g f)) x))))

(define (kleisli-associativa-lista? funcoes valores)
  (for*/and ([f funcoes] [g funcoes] [h funcoes] [x valores])
    (equal? ((kleisli-comp-list (kleisli-comp-list h g) f) x)
            ((kleisli-comp-list h (kleisli-comp-list g f)) x))))

;; Funções de teste (Maybe e Lista): números -> Maybe/Lista de números.
(define maybe-f1 (lambda (x) (just (+ x 1))))
(define maybe-f2 (lambda (x) (if (even? x) (just (* x 10)) (nothing))))
(define maybe-f3 (lambda (x) (just (list x x))))

(define list-f1 (lambda (x) (list x (+ x 1))))
(define list-f2 (lambda (x) (if (even? x) (list (* x 10)) '())))
(define list-f3 (lambda (x) (list x x x)))

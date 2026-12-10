#lang racket
;; demo.rkt — demonstração determinística do ARA 337.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; A saída é determinística: nenhum relógio, nenhum aleatório.

(require "categorias.rkt"
         "funtores.rkt"
         "naturais.rkt"
         "yoneda.rkt"
         "monadas.rkt")

(provide imprimir-demo)

(define (mostra-maybe m)
  (if (just? m) (format "(just ~a)" (just-valor m)) "nothing"))

(define (imprimir-demo)
  (printf "ARA 337 — Teoria das Categorias\n")
  (printf "Tudo é uma seta.\n")
  (printf "== Categorias ==\n")
  (for ([nome '("set" "mon" "grp" "pos")])
    (define cat (categoria-por-nome nome))
    (define falhas (verificar-axiomas cat))
    (printf "~a: ~a objetos, ~a morfismos, axiomas: ~a\n"
            (cat-nome cat)
            (length (cat-objetos cat))
            (length (todos-morfismos cat))
            (if (null? falhas) "OK" "FALHOU")))
  (printf "Hom(Z/2, S3) = ~a morfismos; Hom(Z/3, S3) = ~a; End(S3) = ~a\n"
          (length (hom-grp grp-z2 grp-s3))
          (length (hom-grp grp-z3 grp-s3))
          (length (hom-grp grp-s3 grp-s3)))
  (printf "Produto {a,b} x {1,2,3} tem ~a elementos; coproduto tem ~a\n"
          (length (conj-elems (produto-conj conj-dois conj-tres)))
          (length (conj-elems (coproduto-conj conj-dois conj-tres))))
  (printf "== Funtores ==\n")
  (for ([nome '("esquecimento-grp" "esquecimento-mon" "lista")])
    (define fun (funtor-por-nome nome))
    (define falhas (leis-funtor? fun))
    (printf "~a: leis ~a\n"
            (funtor-nome fun)
            (if (null? falhas) "OK" "FALHOU")))
  (define falhas-hom (leis-funtor-contra? (funtor-hom conj-dois)))
  (printf "Hom(-, {a b}) : Set^op -> Set: leis ~a\n"
          (if (null? falhas-hom) "OK" "FALHOU"))
  (printf "Adjunção livre -| esquecimento: |Hom_Mon(F({a,b}), Z/2)| = ~a = |Hom_Set({a,b}, {0,1})| = ~a\n"
          (contar-hom-livre '(a b) mon-z2)
          (contar-funcoes conj-dois (conj '(0 1))))
  (printf "== Transformações naturais ==\n")
  (for ([eta (list (eta-singleton) (eta-reverso) (eta-comprimento))])
    (printf "~a: natural ~a\n"
            (transf-natural-nome eta)
            (if (null? (natural? eta)) "sim" "não")))
  (printf "~a: natural ~a (contraexemplo)\n"
          (transf-natural-nome (eta-falsa))
          (if (null? (natural? (eta-falsa))) "sim" "não"))
  (printf "== Lema de Yoneda ==\n")
  (define-values (naturais fa ok) (yoneda-bijecao))
  (printf "F = Hom(-, {x y}), A = {1}: |F(A)| = ~a, |Nat(Hom(-,A), F)| = ~a, bijeção: ~a\n"
          (length fa) (length naturais) (if ok "OK" "FALHOU"))
  (printf "== Mônadas ==\n")
  (define valores '(0 1 2 3))
  (define f-maybe (list maybe-f1 maybe-f2))
  (define f-lista (list list-f1 list-f2))
  (printf "Maybe: 3 leis ~a; Kleisli associativa: ~a\n"
          (if (null? (leis-monada-maybe valores f-maybe)) "OK" "FALHOU")
          (if (kleisli-associativa-maybe? f-maybe valores) "sim" "não"))
  (printf "Lista: 3 leis ~a; Kleisli associativa: ~a\n"
          (if (null? (leis-monada-lista valores f-lista)) "OK" "FALHOU")
          (if (kleisli-associativa-lista? f-lista valores) "sim" "não"))
  (printf "(just 2) >>= (λx. just (x+1)) = ~a\n"
          (mostra-maybe (maybe-bind (just 2) (lambda (x) (just (+ x 1))))))
  (printf "(list 1 2) >>= (λx. (list x (+ x 1))) = ~a\n"
          (list-bind '(1 2) (lambda (x) (list x (+ x 1))))))

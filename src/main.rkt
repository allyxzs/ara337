#lang racket
;; main.rkt — CLI do ARA 337.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; Uso: bin/ara337 <comando> [argumentos]
;; Comandos: demo, --version, categoria, funtor, yoneda, monada, serve.
;; Uso inválido sai com código 1 e mensagem em português.

;; Linguagem principal: Racket.

(require "ara337/categorias.rkt"
         "ara337/funtores.rkt"
         "ara337/naturais.rkt"
         "ara337/yoneda.rkt"
         "ara337/monadas.rkt"
         "ara337/demo.rkt"
         "ara337/web.rkt")

(define versao "ARA 337 1.0.0")

(define (uso)
  (eprintf "Uso: bin/ara337 <comando> [argumentos]\n")
  (eprintf "\n")
  (eprintf "Comandos:\n")
  (eprintf "  demo                  mostra a demonstração do ARA 337\n")
  (eprintf "  --version             mostra a versão\n")
  (eprintf "  categoria <nome>      axiomas de uma categoria (set, mon, grp, pos)\n")
  (eprintf "  funtor <nome>         leis de um funtor (esquecimento-grp, esquecimento-mon, lista, hom)\n")
  (eprintf "  yoneda                o lema de Yoneda em uma categoria pequena\n")
  (eprintf "  monada <nome>         leis de uma mônada (maybe, lista)\n")
  (eprintf "  serve [--port 3370]   sobe o servidor web local\n")
  (eprintf "\n")
  (eprintf "Exemplo: bin/ara337 categoria grp\n"))

(define (cmd-categoria args)
  (if (null? args)
      (begin (eprintf "Erro: informe o nome da categoria: set, mon, grp ou pos.\n")
             (exit 1))
      (let ([cat (categoria-por-nome (car args))])
        (if (not cat)
            (begin (eprintf "Erro: categoria desconhecida: ~a (use set, mon, grp ou pos).\n"
                            (car args))
                   (exit 1))
            (let ([falhas (verificar-axiomas cat)])
              (printf "Categoria ~a\n" (cat-nome cat))
              (printf "Objetos: ~a\n" (length (cat-objetos cat)))
              (printf "Morfismos: ~a\n" (length (todos-morfismos cat)))
              (printf "Axiomas (identidade e associatividade): ~a\n"
                      (if (null? falhas) "OK" "FALHOU"))
              (for ([f falhas]) (printf "  - ~a\n" f)))))))

(define (cmd-funtor args)
  (if (null? args)
      (begin (eprintf "Erro: informe o nome do funtor: esquecimento-grp, esquecimento-mon, lista ou hom.\n")
             (exit 1))
      (let ([nome (car args)])
        (cond
          [(equal? nome "hom")
           (define falhas (leis-funtor-contra? (funtor-hom conj-dois)))
           (printf "Funtor Hom(-, {a b}) : Set^op -> Set (contravariante)\n")
           (printf "Leis (F(id) = id, F(g∘f) = F(f)∘F(g)): ~a\n"
                   (if (null? falhas) "OK" "FALHOU"))
           (for ([f falhas]) (printf "  - ~a\n" f))]
          [else
           (define fun (funtor-por-nome nome))
           (if (not fun)
               (begin (eprintf "Erro: funtor desconhecido: ~a.\n" nome)
                      (exit 1))
               (let ([falhas (leis-funtor? fun)])
                 (printf "Funtor ~a\n" (funtor-nome fun))
                 (printf "Leis (F(id) = id, F(g∘f) = F(g)∘F(f)): ~a\n"
                         (if (null? falhas) "OK" "FALHOU"))
                 (for ([f falhas]) (printf "  - ~a\n" f))))]))))

(define (cmd-yoneda)
  (define-values (naturais fa ok) (yoneda-bijecao))
  (printf "Lema de Yoneda: Nat(Hom(-,A), F) ≅ F(A)\n")
  (printf "Categoria C: objetos A = {1}, B = {x, y} (subcategoria plena de Set)\n")
  (printf "F = Hom(-, B); F(A) = Hom(A, B) tem ~a elementos\n" (length fa))
  (printf "Transformações naturais Hom(-,A) => F: ~a\n" (length naturais))
  (printf "Bijeção: ~a\n" (if ok "OK" "FALHOU"))
  (printf "Cada η é determinada por η_A(id_A) ∈ F(A):\n")
  (for ([a fa])
    (printf "  a = ~a  ->  η^a\n" a)))

(define (cmd-monada args)
  (if (null? args)
      (begin (eprintf "Erro: informe o nome da mônada: maybe ou lista.\n")
             (exit 1))
      (let ([nome (car args)]
            [valores '(0 1 2 3)])
        (cond
          [(equal? nome "maybe")
           (define falhas (leis-monada-maybe valores (list maybe-f1 maybe-f2)))
           (printf "Mônada Maybe\n")
           (printf "Leis (id esquerda, id direita, associatividade): ~a\n"
                   (if (null? falhas) "OK" "FALHOU"))
           (printf "Kleisli associativa: ~a\n"
                   (if (kleisli-associativa-maybe? (list maybe-f1 maybe-f2) valores)
                       "sim" "não"))
           (for ([f falhas]) (printf "  - ~a\n" f))]
          [(equal? nome "lista")
           (define falhas (leis-monada-lista valores (list list-f1 list-f2)))
           (printf "Mônada Lista\n")
           (printf "Leis (id esquerda, id direita, associatividade): ~a\n"
                   (if (null? falhas) "OK" "FALHOU"))
           (printf "Kleisli associativa: ~a\n"
                   (if (kleisli-associativa-lista? (list list-f1 list-f2) valores)
                       "sim" "não"))
           (for ([f falhas]) (printf "  - ~a\n" f))]
          [else
           (eprintf "Erro: mônada desconhecida: ~a (use maybe ou lista).\n" nome)
           (exit 1)]))))

(define (cmd-serve args)
  (define porta 3370)
  (let loop ([rest args])
    (cond
      [(null? rest) (void)]
      [(equal? (car rest) "--port")
       (if (null? (cdr rest))
           (begin (eprintf "Erro: --port precisa de um número.\n") (exit 1))
           (let ([p (string->number (cadr rest))])
             (if (not p)
                 (begin (eprintf "Erro: porta inválida: ~a.\n" (cadr rest)) (exit 1))
                 (begin (set! porta p) (loop (cddr rest))))))]
      [else
       (eprintf "Erro: argumento desconhecido para serve: ~a.\n" (car rest))
       (exit 1)]))
  (servir porta))

(define (main)
  (define args (vector->list (current-command-line-arguments)))
  (cond
    [(null? args) (uso) (exit 1)]
    [(equal? (car args) "--version") (printf "~a\n" versao)]
    [(equal? (car args) "demo") (imprimir-demo)]
    [(equal? (car args) "categoria") (cmd-categoria (cdr args))]
    [(equal? (car args) "funtor") (cmd-funtor (cdr args))]
    [(equal? (car args) "yoneda") (cmd-yoneda)]
    [(equal? (car args) "monada") (cmd-monada (cdr args))]
    [(equal? (car args) "serve") (cmd-serve (cdr args))]
    [else
     (eprintf "Erro: comando desconhecido: ~a.\n" (car args))
     (uso)
     (exit 1)]))

(main)

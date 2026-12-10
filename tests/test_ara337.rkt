#lang racket
;; test_ara337.rkt — suíte de testes do ARA 337.
;; Rode na raiz do projeto: racket tests/test_ara337.rkt
;; Sai com status 1 se algum teste falhar; imprime "N/M testes passaram".

(require "../src/ara337/categorias.rkt"
         "../src/ara337/funtores.rkt"
         "../src/ara337/naturais.rkt"
         "../src/ara337/yoneda.rkt"
         "../src/ara337/monadas.rkt"
         "../src/ara337/json.rkt"
         "../src/ara337/web.rkt"
         "../src/ara337/demo.rkt")

(define total 0)
(define passou 0)
(define falhas '())

(define (teste nome ok?)
  (set! total (+ total 1))
  (if ok?
      (set! passou (+ passou 1))
      (set! falhas (cons nome falhas))))

(define (saida-de-comando cmd arquivo-tmp)
  (system (format "~a > ~a" cmd arquivo-tmp))
  (file->string arquivo-tmp))

;; ---------- Set ----------

(teste "Set: |Hom({a,b}, {1,2,3})| = 9"
       (= (length (hom-set conj-dois conj-tres)) 9))
(teste "Set: |Hom({a,b}, {a,b})| = 4"
       (= (length (hom-set conj-dois conj-dois)) 4))
(teste "Set: |Hom(∅, {a,b})| = 1 (objeto inicial)"
       (= (length (hom-set conj-vazio conj-dois)) 1))
(teste "Set: |Hom({a,b}, ∅)| = 0"
       (= (length (hom-set conj-dois conj-vazio)) 0))
(teste "Set: |Hom({x}, {a,b})| = 2"
       (= (length (hom-set conj-um conj-dois)) 2))
(teste "Set: |Hom(X, {x})| = 1 (objeto terminal)"
       (and (= (length (hom-set conj-dois conj-um)) 1)
            (= (length (hom-set conj-tres conj-um)) 1)))
(teste "Set: 4 objetos, 60 morfismos"
       (and (= (length (cat-objetos cat-set-demo)) 4)
            (= (length (todos-morfismos cat-set-demo)) 60)))
(teste "Set: axiomas (identidade e associatividade) OK"
       (null? (verificar-axiomas cat-set-demo)))
(teste "Mon: axiomas OK"
       (null? (verificar-axiomas cat-mon-demo)))
(teste "Grp: axiomas OK"
       (null? (verificar-axiomas cat-grp-demo)))
(teste "Pos: axiomas OK"
       (null? (verificar-axiomas cat-pos-demo)))
(teste "Mon: 3 objetos, 12 morfismos"
       (and (= (length (cat-objetos cat-mon-demo)) 3)
            (= (length (todos-morfismos cat-mon-demo)) 12)))
(teste "Grp: 3 objetos, 27 morfismos"
       (and (= (length (cat-objetos cat-grp-demo)) 3)
            (= (length (todos-morfismos cat-grp-demo)) 27)))
(teste "Pos: 4 objetos, 55 morfismos"
       (and (= (length (cat-objetos cat-pos-demo)) 4)
            (= (length (todos-morfismos cat-pos-demo)) 55)))

(teste "Set: composição de mapas (g após f)"
       (let ([f (mor "f" conj-dois conj-tres '((a . 1) (b . 2)))]
             [g (mor "g" conj-tres conj-dois '((1 . a) (2 . b) (3 . a)))])
         (equal? (mor-mapa (compor g f)) '((a . a) (b . b)))))
(teste "Set: identidade compõe como neutro"
       (let ([f (mor "f" conj-dois conj-tres '((a . 1) (b . 2)))])
         (and (mor-igual? (compor (identidade cat-set-demo conj-tres) f) f)
              (mor-igual? (compor f (identidade cat-set-demo conj-dois)) f))))
(teste "Set: produto {a,b} x {1,2,3} tem 6 elementos"
       (= (length (conj-elems (produto-conj conj-dois conj-tres))) 6))
(teste "Set: coproduto {a,b} + {1,2,3} tem 5 elementos"
       (= (length (conj-elems (coproduto-conj conj-dois conj-tres))) 5))
(teste "Set: propriedade universal do produto (π₁∘<f,g> = f)"
       (let* ([f (mor "f" conj-dois conj-dois '((a . b) (b . a)))]
              [g (mor "g" conj-dois conj-tres '((a . 1) (b . 2)))]
              [h (mediar-produto conj-dois conj-tres conj-dois f g)])
         (and (mor-igual? (compor (proj1 conj-dois conj-tres) h) f)
              (mor-igual? (compor (proj2 conj-dois conj-tres) h) g))))
(teste "Set: equalizador de f,g : {1,2,3} -> {a,b} é {1,3}"
       (let-values ([(eq inc)
                     (equalizador (mor "f" conj-tres conj-dois '((1 . a) (2 . a) (3 . b)))
                                  (mor "g" conj-tres conj-dois '((1 . a) (2 . b) (3 . b))))])
         (equal? (conj-elems eq) '(1 3))))

;; ---------- Monoides e grupos ----------

(teste "Mon: |Hom(Z/2, Z/2)| = 2"
       (= (length (hom-mon mon-z2 mon-z2)) 2))
(teste "Mon: |Hom(Z/2, Z/3)| = 1 (só o trivial)"
       (= (length (hom-mon mon-z2 mon-z3)) 1))
(teste "Mon: |Hom(Z/3, Z/3)| = 3"
       (= (length (hom-mon mon-z3 mon-z3)) 3))
(teste "Grp: |Hom(Z/2, S3)| = 4 (e + 3 transposições)"
       (= (length (hom-grp grp-z2 grp-s3)) 4))
(teste "Grp: |Hom(Z/3, S3)| = 3 (e + 2 3-ciclos)"
       (= (length (hom-grp grp-z3 grp-s3)) 3))
(teste "Grp: |Hom(S3, Z/2)| = 2 (trivial e sinal)"
       (= (length (hom-grp grp-s3 grp-z2)) 2))
(teste "Grp: |Hom(S3, Z/3)| = 1 (só o trivial)"
       (= (length (hom-grp grp-s3 grp-z3)) 1))
(teste "Grp: |End(S3)| = 10"
       (= (length (hom-grp grp-s3 grp-s3)) 10))
(teste "Grp: |Hom(Z/3, Z/3)| = 3"
       (= (length (hom-grp grp-z3 grp-z3)) 3))
(teste "Grp: Z/2 tem 1+1 = 0"
       (= (aplicar-op (grupo-op grp-z2) 1 1) 0))
(teste "Grp: Z/3 tem 2+2 = 1"
       (= (aplicar-op (grupo-op grp-z3) 2 2) 1))
(teste "Grp: S3 tem 6 elementos e (1 3 2)² = id"
       (and (= (length (grupo-elems grp-s3)) 6)
            (equal? (aplicar-op (grupo-op grp-s3) '(1 3 2) '(1 3 2))
                    '(1 2 3))))
(teste "Grp: inverso de (2 3 1) em S3 é (3 1 2)"
       (equal? (aplicar-mapa (grupo-inv grp-s3) '(2 3 1)) '(3 1 2)))

;; ---------- Posets ----------

(teste "Pos: |Hom(C2, C2)| = 3"
       (= (length (hom-pos pos-c2 pos-c2)) 3))
(teste "Pos: |Hom(C2, C3)| = 6"
       (= (length (hom-pos pos-c2 pos-c3)) 6))
(teste "Pos: |Hom(C3, C3)| = 10"
       (= (length (hom-pos pos-c3 pos-c3)) 10))
(teste "Pos: |Hom(C2, A2)| = 2 (só constantes)"
       (= (length (hom-pos pos-c2 pos-a2)) 2))
(teste "Pos: |Hom(A2, C2)| = 4"
       (= (length (hom-pos pos-a2 pos-c2)) 4))
(teste "Pos: |Hom(A2, A2)| = 4"
       (= (length (hom-pos pos-a2 pos-a2)) 4))

;; ---------- Funtores ----------

(teste "Funtor: U : Grp -> Set preserva id e comp"
       (null? (leis-funtor? funtor-esq-grp)))
(teste "Funtor: U : Mon -> Set preserva id e comp"
       (null? (leis-funtor? funtor-esq-mon)))
(teste "Funtor: List : Set -> Set preserva id e comp"
       (null? (leis-funtor? funtor-lista)))
(teste "Funtor: Hom(-, {a b}) contravariante preserva as leis"
       (null? (leis-funtor-contra? (funtor-hom conj-dois))))
(teste "Funtor: List({a,b}) tem 7 listas curtas"
       (= (length (conj-elems (funtor-lista-obj conj-dois))) 7))
(teste "Funtor: List({1}) tem 3 listas curtas"
       (= (length (conj-elems (funtor-lista-obj conj-um))) 3))
(teste "Funtor: |Hom_Mon(F({a,b}), Z/2)| = 4"
       (= (contar-hom-livre '(a b) mon-z2) 4))
(teste "Adjunção: |Hom_Mon(F({a,b}), Z/2)| = |Hom_Set({a,b}, {0,1})|"
       (= (contar-hom-livre '(a b) mon-z2)
          (contar-funcoes conj-dois (conj '(0 1)))))
(teste "Funtor livre: F(f) na palavra (a b a) = (1 2 1)"
       (equal? (livre-aplicar '((a . 1) (b . 2)) '(a b a)) '(1 2 1)))
(teste "Funtor livre: hom avalia (a b) em Z/2 com imagens 1,1 -> 0"
       (= ((livre-hom-imagens '(a b) '((a . 1) (b . 1))) '(a b) mon-z2) 0))
(teste "Funtor livre: palavras até comprimento 2 sobre {a,b} são 7"
       (= (length (palavras-ate '(a b) 2)) 7))
(teste "Funtor: |Hom({a,b}, {a,b})| = 4 como conjunto"
       (= (length (conj-elems (hom-objeto conj-dois conj-dois))) 4))
(teste "Funtor: nome desconhecido devolve #f"
       (not (funtor-por-nome "inexistente")))
(teste "Categoria: nome desconhecido devolve #f"
       (not (categoria-por-nome "inexistente")))

;; ---------- Transformações naturais ----------

(teste "Natural: η : Id => List (singleton) é natural"
       (null? (natural? (eta-singleton))))
(teste "Natural: ρ : List => List (reverso) é natural"
       (null? (natural? (eta-reverso))))
(teste "Natural: λ : List => K_N (comprimento) é natural"
       (null? (natural? (eta-comprimento))))
(teste "Natural: a família constante NÃO é natural (contraexemplo)"
       (not (null? (natural? (eta-falsa)))))
(teste "Natural: componente do singleton em {a,b} leva a em (a)"
       (equal? (aplicar-mapa (mor-mapa (componente (eta-singleton) conj-dois)) 'a)
               '(a)))

;; ---------- Lema de Yoneda ----------

(teste "Yoneda: |F(A)| = |Hom({1}, {x,y})| = 2"
       (= (length (yoneda-elementos-fa)) 2))
(teste "Yoneda: |Nat(Hom(-,A), F)| = 2"
       (= (length (yoneda-naturais)) 2))
(teste "Yoneda: a bijeção Nat ≅ F(A) confere"
       (let-values ([(n f ok) (yoneda-bijecao)]) ok))
(teste "Yoneda: há 8 famílias de componentes no total"
       (= (length (todas-familias)) 8))
(teste "Yoneda: cada η^a é natural"
       (for/and ([a (yoneda-elementos-fa)])
         (null? (yoneda-natural? (yoneda-eta a)))))
(teste "Yoneda: η^a avaliada em id_A devolve a"
       (for/and ([a (yoneda-elementos-fa)])
         (let* ([eta (yoneda-eta a)]
                [id-a (identidade cat-yoneda yoneda-a)]
                [comp-a (yoneda-eta-componente eta yoneda-a)])
           (equal? (aplicar-mapa (mor-mapa comp-a) (mor-mapa id-a)) a))))

;; ---------- Mônadas ----------

(teste "Mônada: Maybe satisfaz as 3 leis"
       (null? (leis-monada-maybe '(0 1 2 3) (list maybe-f1 maybe-f2))))
(teste "Mônada: Lista satisfaz as 3 leis"
       (null? (leis-monada-lista '(0 1 2 3) (list list-f1 list-f2))))
(teste "Mônada: composição de Kleisli de Maybe é associativa"
       (kleisli-associativa-maybe? (list maybe-f1 maybe-f2) '(0 1 2 3)))
(teste "Mônada: composição de Kleisli de Lista é associativa"
       (kleisli-associativa-lista? (list list-f1 list-f2) '(0 1 2 3)))
(teste "Mônada: (just 2) >>= (+1) = (just 3)"
       (equal? (maybe-bind (just 2) (lambda (x) (just (+ x 1)))) (just 3)))
(teste "Mônada: nothing >>= f = nothing"
       (equal? (maybe-bind (nothing) (lambda (x) (just x))) (nothing)))
(teste "Mônada: (list 1 2) >>= dup = (1 2 2 3)"
       (equal? (list-bind '(1 2) (lambda (x) (list x (+ x 1)))) '(1 2 2 3)))
(teste "Mônada: '() >>= f = '()"
       (equal? (list-bind '() (lambda (x) (list x))) '()))
(teste "Mônada: join (just (just 5)) = (just 5)"
       (equal? (maybe-join (just (just 5))) (just 5)))
(teste "Mônada: join ((1 2) (3)) = (1 2 3)"
       (equal? (list-join '((1 2) (3))) '(1 2 3)))
(teste "Mônada: map (+1) (just 2) = (just 3)"
       (equal? (maybe-map add1 (just 2)) (just 3)))
(teste "Mônada: map (+1) nothing = nothing"
       (equal? (maybe-map add1 (nothing)) (nothing)))

;; ---------- JSON ----------

(teste "JSON: escapa aspas e barra invertida"
       (equal? (json-escape "a\"b\\c") "a\\\"b\\\\c"))
(teste "JSON: string com quebra de linha"
       (equal? (json-string "a\nb") "\"a\\nb\""))
(teste "JSON: objeto simples"
       (equal? (json-obj (list (cons "a" "1") (cons "b" "true")))
               "{\"a\": 1, \"b\": true}"))
(teste "JSON: erro tem ok=false"
       (let-values ([(s b) (json-erro 400 "x")])
         (and (= s 400) (string-contains? b "\"ok\": false"))))

;; ---------- Web (despachante puro) ----------

(teste "web: GET / retorna 200 com o título"
       (let ([r (responder "GET" "/")])
         (and (= (car r) 200) (string-contains? (caddr r) "ARA 337"))))
(teste "web: GET /api/categoria?nome=set retorna 200"
       (let ([r (responder "GET" "/api/categoria?nome=set")])
         (and (= (car r) 200) (string-contains? (caddr r) "axiomas_ok"))))
(teste "web: GET /api/categoria sem nome retorna 400"
       (= (car (responder "GET" "/api/categoria")) 400))
(teste "web: GET /api/categoria?nome=xyz retorna 400"
       (= (car (responder "GET" "/api/categoria?nome=xyz")) 400))
(teste "web: GET /api/categoria?nome=grp retorna 200"
       (= (car (responder "GET" "/api/categoria?nome=grp")) 200))
(teste "web: GET /api/funtor?nome=lista retorna 200"
       (let ([r (responder "GET" "/api/funtor?nome=lista")])
         (and (= (car r) 200) (string-contains? (caddr r) "leis_ok"))))
(teste "web: GET /api/funtor sem nome retorna 400"
       (= (car (responder "GET" "/api/funtor")) 400))
(teste "web: GET /api/funtor?nome=hom retorna 200"
       (= (car (responder "GET" "/api/funtor?nome=hom")) 200))
(teste "web: GET /api/yoneda retorna 200 com bijecao_ok"
       (let ([r (responder "GET" "/api/yoneda")])
         (and (= (car r) 200) (string-contains? (caddr r) "bijecao_ok"))))
(teste "web: GET /api/grafico.svg retorna 200 e é um SVG"
       (let ([r (responder "GET" "/api/grafico.svg")])
         (and (= (car r) 200) (string-contains? (caddr r) "<svg"))))
(teste "web: rota desconhecida retorna 404"
       (= (car (responder "GET" "/inexistente")) 404))
(teste "web: POST retorna 405"
       (= (car (responder "POST" "/")) 405))
(teste "web: POST /api/yoneda retorna 405"
       (= (car (responder "POST" "/api/yoneda")) 405))

;; ---------- SVG ----------

(teste "assets/grafico.svg é igual à saída do gerador"
       (equal? (file->string "assets/grafico.svg") (grafico-svg-texto)))
(teste "SVG do gerador é determinístico"
       (equal? (grafico-svg-texto) (grafico-svg-texto)))

;; ---------- CLI ----------

(teste "CLI: bin/ara337 é executável"
       (system "test -x ./bin/ara337"))
(teste "CLI: --version imprime ARA 337 1.0.0"
       (equal? (string-trim
                (saida-de-comando "./bin/ara337 --version" "/tmp/ara337-ver-teste.txt"))
               "ARA 337 1.0.0"))
(teste "CLI: demo é determinístico"
       (equal? (with-output-to-string imprimir-demo)
               (with-output-to-string imprimir-demo)))
(teste "CLI: demo tem 27 linhas"
       (= (length (string-split (with-output-to-string imprimir-demo) "\n")) 27))
(teste "CLI: comando inválido sai com status diferente de zero"
       (not (system "./bin/ara337 comando-invalido 2>/dev/null")))
(teste "CLI: sem comando sai com status diferente de zero"
       (not (system "./bin/ara337 2>/dev/null")))

;; ---------- Resumo ----------

(printf "\n~a/~a testes passaram\n" passou total)
(when (not (null? falhas))
  (printf "Falhas:\n")
  (for ([f (reverse falhas)]) (printf "  - ~a\n" f))
  (exit 1))

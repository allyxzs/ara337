#lang racket
;; web.rkt — despachante HTTP puro + servidor com racket/tcp.
;; ARA 337 — Teoria das Categorias, por allyxzs.
;; O despachante `responder` é puro e testável sem socket: recebe o
;; método, o caminho e a tabela de consulta e devolve (status tipo corpo).
;; O servidor escuta apenas em 127.0.0.1 (o argumento `hostname` de
;; `tcp-listen` restringe a interface de loopback).

(require "categorias.rkt"
         "funtores.rkt"
         "naturais.rkt"
         "yoneda.rkt"
         "monadas.rkt"
         "json.rkt")

(provide (all-defined-out))

;; ---------- Gráfico SVG (diagrama comutativo, gerado pelo projeto) ----------

(define (grafico-svg-texto)
  ;; Triângulo comutativo: A --f--> B --g--> C, com h = g ∘ f : A -> C.
  ;; Determinístico: nenhuma data, nenhum número aleatório.
  (string-append
   "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
   "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"640\" height=\"360\" viewBox=\"0 0 640 360\">\n"
   "<rect width=\"640\" height=\"360\" fill=\"#ffffff\"/>\n"
   "<text x=\"320\" y=\"34\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"20\" text-anchor=\"middle\" fill=\"#1a5276\">Diagrama comutativo: h = g &#x2218; f</text>\n"
   "<circle cx=\"120\" cy=\"120\" r=\"34\" fill=\"#d6eaf8\" stroke=\"#1a5276\" stroke-width=\"2\"/>\n"
   "<text x=\"120\" y=\"127\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"20\" text-anchor=\"middle\" fill=\"#1a5276\">A</text>\n"
   "<circle cx=\"520\" cy=\"120\" r=\"34\" fill=\"#d6eaf8\" stroke=\"#1a5276\" stroke-width=\"2\"/>\n"
   "<text x=\"520\" y=\"127\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"20\" text-anchor=\"middle\" fill=\"#1a5276\">B</text>\n"
   "<circle cx=\"320\" cy=\"280\" r=\"34\" fill=\"#d5f5e3\" stroke=\"#27ae60\" stroke-width=\"2\"/>\n"
   "<text x=\"320\" y=\"287\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"20\" text-anchor=\"middle\" fill=\"#27ae60\">C</text>\n"
   "<line x1=\"158\" y1=\"112\" x2=\"478\" y2=\"112\" stroke=\"#1a5276\" stroke-width=\"2\"/>\n"
   "<polygon points=\"478,112 462,104 462,120\" fill=\"#1a5276\"/>\n"
   "<text x=\"320\" y=\"100\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"18\" text-anchor=\"middle\" fill=\"#1a5276\">f : A &#x2192; B</text>\n"
   "<line x1=\"492\" y1=\"148\" x2=\"352\" y2=\"252\" stroke=\"#1a5276\" stroke-width=\"2\"/>\n"
   "<polygon points=\"352,252 370,246 360,262\" fill=\"#1a5276\"/>\n"
   "<text x=\"470\" y=\"215\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"18\" text-anchor=\"middle\" fill=\"#1a5276\">g : B &#x2192; C</text>\n"
   "<line x1=\"148\" y1=\"148\" x2=\"288\" y2=\"252\" stroke=\"#27ae60\" stroke-width=\"2\"/>\n"
   "<polygon points=\"288,252 280,262 270,246\" fill=\"#27ae60\"/>\n"
   "<text x=\"170\" y=\"215\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"18\" text-anchor=\"middle\" fill=\"#27ae60\">h = g &#x2218; f</text>\n"
   "<text x=\"320\" y=\"335\" font-family=\"DejaVu Sans, sans-serif\" font-size=\"14\" text-anchor=\"middle\" fill=\"#555555\">ARA 337 — Teoria das Categorias: tudo é uma seta.</text>\n"
   ;; O arquivo termina com quebra de linha (convenção POSIX): o editor
   ;; web do GitHub sempre salva assim, então o gerador emite igual.
   "</svg>\n"))

;; ---------- Utilidades de requisição ----------

(define (decodificar-url s)
  ;; Decodifica %XX e + (espaço) de forma mínima.
  (define (hex->n c)
    (cond [(char<=? #\0 c #\9) (- (char->integer c) (char->integer #\0))]
          [(char<=? #\a c #\f) (+ 10 (- (char->integer c) (char->integer #\a)))]
          [(char<=? #\A c #\F) (+ 10 (- (char->integer c) (char->integer #\A)))]
          [else 0]))
  (define out (open-output-string))
  (let loop ([i 0])
    (when (< i (string-length s))
      (define c (string-ref s i))
      (cond [(and (char=? c #\%)
                  (< (+ i 2) (string-length s)))
             (write-char (integer->char
                          (+ (* 16 (hex->n (string-ref s (+ i 1))))
                             (hex->n (string-ref s (+ i 2)))))
                         out)
             (loop (+ i 3))]
            [(char=? c #\+) (write-char #\space out) (loop (+ i 1))]
            [else (write-char c out) (loop (+ i 1))])))
  (get-output-string out))

(define (parse-query q)
  ;; "a=1&b=2" -> (("a" . "1") ("b" . "2")).
  (if (or (not q) (string=? q ""))
      '()
      (for/list ([par (string-split q "&")])
        (define partes (string-split par "="))
        (cons (decodificar-url (car partes))
              (decodificar-url (if (null? (cdr partes)) "" (cadr partes)))))))

(define (query-ref query chave)
  (define par (assoc chave query))
  (and par (cdr par)))

;; ---------- Páginas ----------

(define (pagina-inicial)
  (string-append
   "<!DOCTYPE html>\n<html lang=\"pt-BR\">\n<head>\n<meta charset=\"utf-8\">\n"
   "<title>ARA 337 — Teoria das Categorias</title>\n</head>\n<body>\n"
   "<h1>ARA 337 — Teoria das Categorias</h1>\n"
   "<p><em>“Tudo é uma seta.”</em> — agente de teoria das categorias em Racket, por allyxzs.</p>\n"
   "<img src=\"/api/grafico.svg\" alt=\"Diagrama comutativo\" width=\"640\" height=\"360\">\n"
   "<h2>API</h2>\n<ul>\n"
   "<li><a href=\"/api/categoria?nome=set\">/api/categoria?nome=set</a> — axiomas de Set (set, mon, grp, pos)</li>\n"
   "<li><a href=\"/api/funtor?nome=esquecimento-grp\">/api/funtor?nome=esquecimento-grp</a> — leis de funtor</li>\n"
   "<li><a href=\"/api/yoneda\">/api/yoneda</a> — lema de Yoneda</li>\n"
   "<li><a href=\"/api/grafico.svg\">/api/grafico.svg</a> — diagrama comutativo em SVG</li>\n"
   "</ul>\n</body>\n</html>"))

(define (resumo-categoria nome)
  (define cat (categoria-por-nome nome))
  (if (not cat)
      (json-erro 400 (format "categoria desconhecida: ~a (use set, mon, grp ou pos)" nome))
      (let ([falhas (verificar-axiomas cat)])
        (values 200
                (json-ok
                 (cons "categoria" (json-string (cat-nome cat)))
                 (cons "objetos" (json-num (length (cat-objetos cat))))
                 (cons "morfismos" (json-num (length (todos-morfismos cat))))
                 (cons "axiomas_ok" (json-bool (null? falhas)))
                 (cons "falhas" (json-num (length falhas))))))))

(define (resumo-funtor nome)
  (define fun (funtor-por-nome nome))
  (cond
    [(not fun)
     (json-erro 400 (format "funtor desconhecido: ~a (use esquecimento-grp, esquecimento-mon, lista ou hom)" nome))]
    [(equal? nome "hom")
     (let ([falhas (leis-funtor-contra? (funtor-hom conj-dois))])
       (values 200
               (json-ok
                (cons "funtor" (json-string "Hom(-, {a b}) : Set^op -> Set"))
                (cons "contravariante" "true")
                (cons "leis_ok" (json-bool (null? falhas)))
                (cons "falhas" (json-num (length falhas))))))]
    [else
     (let ([falhas (leis-funtor? fun)])
       (values 200
               (json-ok
                (cons "funtor" (json-string (funtor-nome fun)))
                (cons "contravariante" "false")
                (cons "leis_ok" (json-bool (null? falhas)))
                (cons "falhas" (json-num (length falhas))))))]))

(define (resumo-yoneda)
  (define-values (naturais fa ok) (yoneda-bijecao))
  (values 200
          (json-ok
           (cons "lema" (json-string "Nat(Hom(-,A), F) ≅ F(A)"))
           (cons "objeto_a" (json-string "{1}"))
           (cons "objeto_b" (json-string "{x, y}"))
           (cons "f_de_a" (json-num (length fa)))
           (cons "naturais" (json-num (length naturais)))
           (cons "bijecao_ok" (json-bool ok)))))

;; ---------- Despachante puro ----------

(define (responder metodo caminho-raw)
  ;; Devolve (list status tipo corpo). `caminho-raw` pode conter "?query".
  (define partes (string-split caminho-raw "?"))
  (define caminho (car partes))
  (define query (parse-query (if (null? (cdr partes)) "" (cadr partes))))
  (cond
    [(not (equal? metodo "GET"))
     (list 405 "application/json; charset=utf-8"
           (json-obj (list (cons "ok" "false")
                           (cons "erro" (json-string "método não permitido: use GET")))))]
    [(equal? caminho "/")
     (list 200 "text/html; charset=utf-8" (pagina-inicial))]
    [(equal? caminho "/api/categoria")
     (define nome (query-ref query "nome"))
     (if (not nome)
         (let-values ([(s b) (json-erro 400 "parâmetro 'nome' obrigatório (set, mon, grp ou pos)")])
           (list s "application/json; charset=utf-8" b))
         (let-values ([(s b) (resumo-categoria nome)])
           (list s "application/json; charset=utf-8" b)))]
    [(equal? caminho "/api/funtor")
     (define nome (query-ref query "nome"))
     (if (not nome)
         (let-values ([(s b) (json-erro 400 "parâmetro 'nome' obrigatório")])
           (list s "application/json; charset=utf-8" b))
         (let-values ([(s b) (resumo-funtor nome)])
           (list s "application/json; charset=utf-8" b)))]
    [(equal? caminho "/api/yoneda")
     (let-values ([(s b) (resumo-yoneda)])
       (list s "application/json; charset=utf-8" b))]
    [(equal? caminho "/api/grafico.svg")
     (list 200 "image/svg+xml; charset=utf-8" (grafico-svg-texto))]
    [else
     (list 404 "application/json; charset=utf-8"
           (json-obj (list (cons "ok" "false")
                           (cons "erro" (json-string "rota desconhecida")))))]))

;; ---------- Servidor (racket/tcp, só 127.0.0.1) ----------

(define (razao-status status)
  (case status
    [(200) "OK"] [(400) "Bad Request"] [(404) "Not Found"] [(405) "Method Not Allowed"]
    [else "OK"]))

(define (atender-conexao in out)
  (define linha (read-line in 'any))
  (when (and (string? linha) (not (string=? linha "")))
    (define partes (string-split linha))
    (when (>= (length partes) 2)
      (define metodo (car partes))
      (define caminho (cadr partes))
      ;; Descarta os cabeçalhos até a linha vazia.
      (let loop ([h (read-line in 'any)])
        (when (and (string? h) (not (string=? h "")) (not (eof-object? h)))
          (loop (read-line in 'any))))
      (define resp (responder metodo caminho))
      (define corpo (list-ref resp 2))
      (define cabecalhos
        (format "HTTP/1.1 ~a ~a\r\nContent-Type: ~a\r\nContent-Length: ~a\r\nConnection: close\r\n\r\n"
                (list-ref resp 0) (razao-status (list-ref resp 0))
                (list-ref resp 1) (bytes-length (string->bytes/utf-8 corpo))))
      (write-string cabecalhos out)
      (write-string corpo out)
      (flush-output out)))
  (close-input-port in)
  (close-output-port out))

(define (servir porta)
  (define ouvinte (tcp-listen porta 4 #t "127.0.0.1"))
  (printf "ARA 337 servindo em http://127.0.0.1:~a/ (Ctrl+C para parar)\n" porta)
  (flush-output)
  (let loop ()
    (define-values (in out) (tcp-accept ouvinte))
    (thread (lambda () (atender-conexao in out)))
    (loop)))

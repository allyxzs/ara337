#lang racket
;; gerar_svg.rkt — gera assets/grafico.svg com o próprio projeto.
;; Rode na raiz do projeto: racket tools/gerar_svg.rkt
;; O arquivo é escrito byte a byte igual à saída de grafico-svg-texto,
;; que termina com quebra de linha (convenção POSIX, como o editor web
;; do GitHub salva), para o teste de igualdade passar.

(require "../src/ara337/web.rkt")

(call-with-output-file "assets/grafico.svg"
  #:exists 'truncate
  (lambda (out) (display (grafico-svg-texto) out)))

(display "assets/grafico.svg gerado\n")

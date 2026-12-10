#lang racket
;; json.rkt — JSON montado à mão, sem pacotes externos.
;; ARA 337 — Teoria das Categorias, por allyxzs.

(provide (all-defined-out))

(define (json-escape s)
  ;; Escapa uma string para JSON.
  (define out (open-output-string))
  (for ([c s])
    (case c
      [(#\") (write-string "\\\"" out)]
      [(#\\) (write-string "\\\\" out)]
      [(#\newline) (write-string "\\n" out)]
      [(#\return) (write-string "\\r" out)]
      [(#\tab) (write-string "\\t" out)]
      [else (write-char c out)]))
  (get-output-string out))

(define (json-string s)
  (format "\"~a\"" (json-escape s)))

(define (json-num n)
  (cond [(integer? n) (number->string n)]
        [(real? n) (format "~a" n)]
        [else (error 'json-num "não é número: ~a" n)]))

(define (json-bool b) (if b "true" "false"))

(define (json-list xs)
  (format "[~a]" (string-join xs ", ")))

(define (json-obj pares)
  ;; `pares`: lista de (chave . valor-json-pronto).
  (format "{~a}"
          (string-join
           (for/list ([p pares])
             (format "~a: ~a" (json-string (car p)) (cdr p)))
           ", ")))

(define (json-ok . pares)
  (json-obj (cons (cons "ok" "true") pares)))

(define (json-erro status mensagem)
  (values status
          (json-obj (list (cons "ok" "false")
                          (cons "erro" (json-string mensagem))))))

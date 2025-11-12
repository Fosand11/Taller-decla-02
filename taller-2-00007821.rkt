#lang racket

; Ejercicio 1 - Contar elementos positivos en una lista
; Función que cuenta cuántos elementos positivos hay en una lista
(define (contar-positivos lista)
  (length (filter positive? lista)))

(define entrada '(3 -2 7 0 -5 9))
(define resultado (contar-positivos entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (number->string resultado) " elementos positivos"))

; Ejercicio 2 - Generar lista de cuadrados pares
; Funcion que cuenta los cuadrados de los números pares en una lista
(define (cuadrados-pares lista)
  (map (lambda (x) (* x x)) ; Aplicar el cuadrado
       (filter even? lista))) ; Filtrar solo los números pares

(define entrada '(1 2 3 4 5 6 7 8))
(define resultado (cuadrados-pares entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 3 - Calcular el factorial de un número
; Función recursiva que calcula el factorial
(define (factorial n)
  (if (zero? n)        ; Caso base: si n es 0
      1                ; entonces el factorial es 1
      (* n (factorial (sub1 n))))) ; Llamada recursiva con n-1

(define n 5)
(define resultado (factorial n))

(displayln (string-append "Entrada: n = " (number->string n)))
(displayln (string-append "Salida: " (number->string resultado)))

; Ejercicio 4 - Elevar cada número al cubo
; Función que eleva cada número de una lista al cubo
(define (cubos lista)
  (map (λ (x) (* x x x)) lista))

(define entrada '(2 3 4))
(define resultado (cubos entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 5 - Sumar todos los elementos impares
; Función que suma los números impares de una lista
(define (sumar-impares lista)
  (foldl + 0 (filter odd? lista)))

(define entrada '(1 2 3 4 5 6 7))
(define resultado (sumar-impares entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (number->string resultado)))

; Ejercicio 6 - Determinar si una lista contiene números negativos
; Función que verifica si la lista contiene números negativos
(define (contiene-negativos? lista)
  (ormap (λ (x) (< x 0)) lista))

(define entrada '(5 9 -3 2))
(define resultado (contiene-negativos? entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 7 - Calcular la suma acumulada de una lista
; Función que genera la lista de sumas acumuladas
(define (suma-acumulada lista)
  (reverse                               
   (foldl (λ (x acc)
            (cons (+ x (if (null? acc) 0 (car acc))) acc))
          '()                             ; Acumulador inicial vacío
          lista)))

(define entrada '(1 2 3 4))
(define resultado (suma-acumulada entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 8 - Concatenar cadenas de texto en una lista
; Función que concatena todas las cadenas en una lista
(define (concatenar-cadenas lista)
  (foldl string-append "" lista))

(define entrada '("Hola" " " "Mundo"))
(define resultado (concatenar-cadenas entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: \"" resultado "\""))

; Ejercicio 9 - Generar lista con el doble de los números mayores que 5
; Función que genera una lista con el doble de los números mayores que 5
(define (dobles-mayores-que-cinco lista)
  (map (λ (x) (* 2 x))                ; Duplicar cada número
       (filter (λ (x) (> x 5)) lista))) ; Filtrar los mayores que 5

(define entrada '(3 6 8 2 10))
(define resultado (dobles-mayores-que-cinco entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 10 - Invertir el orden de una lista
; Función que invierte una lista usando foldl
(define (invertir-lista lista)
  (foldl (λ (x acc) (cons x acc)) '() lista))

(define entrada '(1 2 3 4))
(define resultado (invertir-lista entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 11 - Crear una función que reciba una función como parámetro
; Función principal que aplica otra función a todos los elementos de una lista
(define (aplicar-funcion f lista)
  (map f lista))

; Definimos la función cuadrado
(define (cuadrado x)
  (* x x))

(define entrada '(1 2 3 4))
(define resultado (aplicar-funcion cuadrado entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (format "~a" resultado)))

; Ejercicio 12 - Reto integrador
; Función que calcula el promedio de los números mayores a 5 en una lista
(define (promedio-mayores-a-5 lista)
  (let* ([mayores (filter (λ (x) (> x 5)) lista)]
         [suma (foldl + 0 mayores)]
         [cantidad (length mayores)])
    (if (zero? cantidad)
        0
        (exact->inexact (/ suma cantidad)))))  ; convierte a decimal

(define entrada '(3 8 10 4 9 2 7))
(define resultado (promedio-mayores-a-5 entrada))

(displayln (string-append "Entrada: " (format "~a" entrada)))
(displayln (string-append "Salida: " (number->string resultado)))
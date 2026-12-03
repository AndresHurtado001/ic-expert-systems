;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;   Sistema Difuso Modificado - Dosis de Medicamento   ;;;;;;;;;;;;;;;;;;;;;
;;;;;       MODULO CALCULO FUZZY (modulo calculo_fuzzy)      ;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;  Modificado por: Andres Hurtado  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;  Basado en: Juan Luis Castro     ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;;;;;;;;;; FUNCIONES NECESARIAS  ;;;;;;;;;;;;;;;;;;;;;;;

; Membership es una funcion que calcula el grado de pertenencia de value al conjunto difuso 
;trapezoidal (a b c d). 
(deffunction membership (?value ?a ?b ?c ?d)
(if  (< ?value ?a) then (bind ?rv 0)
	else 
	   (if (< ?value ?b) then (bind ?rv (/ (- ?value ?a) (- ?b ?a)))
           else
             (if  (< ?value ?c) then (bind ?rv 1)
                 else
                   (if (< ?value ?d) then (bind ?rv (/ (- ?d ?value) (- ?d ?c)))
                        else (bind ?rv 0)
                   )				   
             )			  
       )
)
?rv
)

; center_of_gravity es una función que calcula el centro de gravedad del conjunto difuso
;trapezoidal (a b c d).
(deffunction center_of_gravity (?a ?b ?c ?d)
(bind ?ati (/ (- ?b ?a) 2))
(bind ?atd (/ (- ?d ?c) 2))
(bind ?rv (/ (+ (+ ?b ?c) (- ?atd ?ati)) 2))
?rv
)

(deffunction conjuncion (?x ?y)
(bind ?rv (* ?x ?y))
?rv
)

 
;;;;;;;;;;;;;;;;;;;;;;;;;; CONOCIMIENTO MODIFICADO ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Entradas: Peso, Temperatura y Edad de un enfermo  (dato ?variable ?valor)
; Salidad: dosis de medicamento a administrar (fuzzy inference ?variable ?valor)
;;;;;;;;;;;;Conocimiento Modificado ;;;;;;;;;;;;;;;;; 
;; Si la temperatura es normal no administrar medicamento
;; Si está destemplado y el peso es medio o alto administrar dosis media
;; Si está destemplado y el peso es bajo administrar dosis baja
;; Si la temperatura es alta administrar dosis alta 
;; NUEVA: Si está destemplado, peso bajo y es anciano administrar dosis media (mayor precaución)
;; NUEVA: Si es joven y temperatura alta, peso bajo administrar dosis media (menor dosis para jóvenes)

;; Definimos las variables del sistema (MODIFICADO: añadida edad)

(deffacts variables_difusas
(variable temperatura)
(variable peso)
(variable edad)
(variable dosis)
)

;;  Definimos los conjuntos difusos que usará el sistema (MODIFICADO)

(deffacts conjuntos_difusos
;; TEMPERATURA - Funciones de pertenencia MODIFICADAS
(cd temperatura normal 35.5 36.2 36.8 37.3)   ; MODIFICADO: rango más amplio para normal
(cd temperatura destemplada 36.8 37.2 38.0 38.5)  ; MODIFICADO: rango ajustado
(cd temperatura alta 38.0 38.8 42 42)  ; MODIFICADO: límite superior más realista

;; PESO - Funciones de pertenencia MODIFICADAS  
(cd peso bajo 0 0 45 55)     ; MODIFICADO: límite superior reducido
(cd peso medio 50 60 75 85)  ; MODIFICADO: rango ampliado
(cd peso alto 75 90 150 150) ; MODIFICADO: límite inferior aumentado

;; EDAD - NUEVA VARIABLE DE ENTRADA
(cd edad joven 0 0 25 35)    ; NUEVO: jóvenes hasta 35 años
(cd edad adulto 30 40 55 65) ; NUEVO: adultos entre 40-55 años  
(cd edad anciano 60 70 120 120) ; NUEVO: ancianos desde 70 años

;; DOSIS - Sin modificar pero con nueva opción
(cd dosis cero 0 0 0 0)
(cd dosis baja 3 4 5 6)      ; MODIFICADO: rango ligeramente ajustado
(cd dosis media 5.5 6.5 7.5 8.5) ; MODIFICADO: rango centrado diferente
(cd dosis alta 8 9.5 10.5 12)    ; MODIFICADO: límite superior aumentado
)

;; Definimos las reglas y las explicaciones asociadas (MODIFICADO: nuevas reglas)

(deffacts reglas
;; Reglas originales modificadas
(regla 1 antecedente temperatura normal)
(regla 1 consecuente dosis cero)
(regla 1 explicacion "Si la temperatura es normal, la dosis a aplicar es cero")

(regla 2 antecedente temperatura destemplada)
(regla 2 antecedente peso medio)
(regla 2 consecuente dosis media)
(regla 2 explicacion "Si esta destemplado y el peso es medio, la dosis a aplicar es media")

(regla 2bis antecedente temperatura destemplada)
(regla 2bis antecedente peso alto)
(regla 2bis consecuente dosis media)
(regla 2bis explicacion "Si esta destemplado y el peso es alto, la dosis a aplicar es media")

(regla 3 antecedente temperatura destemplada)
(regla 3 antecedente peso bajo)
(regla 3 consecuente dosis baja)
(regla 3 explicacion "Si esta destemplado y el peso es bajo, la dosis a aplicar es baja")

(regla 4 antecedente temperatura alta)
(regla 4 consecuente dosis alta)
(regla 4 explicacion "Si la temperatura es alta, la dosis a aplicar es alta")

;; NUEVAS REGLAS QUE INCLUYEN LA EDAD
(regla 5 antecedente temperatura destemplada)
(regla 5 antecedente peso bajo)
(regla 5 antecedente edad anciano)
(regla 5 consecuente dosis media)
(regla 5 explicacion "Si esta destemplado, peso bajo y es anciano, dosis media por precaucion")

(regla 6 antecedente temperatura alta)
(regla 6 antecedente peso bajo)
(regla 6 antecedente edad joven)
(regla 6 consecuente dosis media)
(regla 6 explicacion "Si temperatura alta, peso bajo y es joven, dosis media por tolerancia juvenil")

(regla 7 antecedente temperatura alta)
(regla 7 antecedente edad anciano)
(regla 7 consecuente dosis alta)
(regla 7 explicacion "Si temperatura alta y es anciano, dosis alta por mayor vulnerabilidad")

(regla 8 antecedente temperatura normal)
(regla 8 antecedente edad anciano)
(regla 8 antecedente peso bajo)
(regla 8 consecuente dosis baja)
(regla 8 explicacion "Si temperatura normal pero es anciano con peso bajo, dosis baja preventiva")
)


; Obtenemos el cumplimiento de cada conjunto difuso

(defrule cumplimiento_predicado_difuso
(declare (salience 3))
(modulo calculo_fuzzy)
(cd ?v ?l ?a ?b ?c ?d)
(dato ?v ?x)
=>
(bind ?g (membership ?x ?a ?b ?c ?d))
(assert (fuzzy cumplimiento ?v ?l ?g))
(if (> ?g 0) then (printout t ?v " es " ?l " en grado " ?g crlf))
)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Obtenemos el matching de cada antecedente de cada regla
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule matching_antecedente_simple
(declare (salience 2))
(modulo calculo_fuzzy)
(regla ?r antecedente ?v ?l)
(fuzzy cumplimiento ?v ?l ?g)
=>
(assert (fuzzy matching ?r ?g ?v))
)

(defrule matching_antecedente_1
(declare (salience 2))
(modulo calculo_fuzzy)
?f <- (fuzzy matching ?r ?g ?v)
(not (fuzzy matching_antecedente_regla ?r ?))
=>
(assert (fuzzy matching_antecedente_regla ?r ?g))
(retract ?f)
)

(defrule matching_antecedente
(declare (salience 2))
(modulo calculo_fuzzy)
?f <- (fuzzy matching ?r ?g ?v)
?h<- (fuzzy matching_antecedente_regla ?r ?g1)
=>
(retract ?f ?h)
(assert (fuzzy matching_antecedente_regla ?r (conjuncion ?g1 ?g)))
)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
; Inferimos con su correspondiente grado los consecuentes de las reglas que hacen algun matching
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule inferencia_difusa
(declare (salience 1))
(modulo calculo_fuzzy)
(fuzzy matching_antecedente_regla ?r ?g1)
(test (> ?g1 0))
(regla ?r consecuente ?v ?l)
(regla ?r explicacion ?text)
=>
(assert (fuzzy inferido ?v ?l ?g1))
(printout t "Se va a aplicar la regla " ?r ": " ?text  crlf)
)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Obtenemos el valor deducido como la media ponderada (por los grados de cada consecuente) 
;;;  de los centros de gravedad de los consecuentes inferidos
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule concrecion_individual
(modulo calculo_fuzzy)
(fuzzy inferido ?v ?l ?g1)
(cd ?v ?l ?a ?b ?c ?d)
=>
(assert (fuzzy sumando_numerador ?v (* ?g1 (center_of_gravity ?a ?b ?c ?d))))
(assert (fuzzy sumando_denominador ?v ?g1))
)

(defrule concrecion_numerador
(modulo calculo_fuzzy)
?g<- (fuzzy numerador ?v ?x)
?f <- (fuzzy sumando_numerador ?v ?y)
=>
(assert (fuzzy numerador ?v (+ ?x ?y)))
(retract ?f ?g)
)

(defrule concrecion_denominador
(modulo calculo_fuzzy)
?g<- (fuzzy denominador ?v ?x)
?f <- (fuzzy sumando_denominador ?v ?y)
=>
(assert (fuzzy denominador ?v (+ ?x ?y)))
(retract ?f ?g)
)

(defrule respuesta
(declare (salience -1))
(modulo calculo_fuzzy)
(fuzzy numerador ?v ?n)
(fuzzy denominador ?v ?d)
(test (> ?d 0))
=>
(assert (fuzzy valor_inferido ?v (/ ?n ?d)))
(printout t crlf "========================================" crlf)
(printout t "RESULTADO FINAL:" crlf)
(printout t "Aplicando las reglas activadas, el valor de " ?v " es " (/ ?n ?d) crlf)
(printout t "========================================" crlf)
)


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;  Una vez inferido el valor salimos del modulo
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule salir
(declare (salience -2))
?f <- (modulo calculo_fuzzy)
=>
(retract ?f)
)

;;;;;;;;;;;;;;;;;;;; INICIALIZACION DE LOS VALORES CUANDO SE ENTRA AL MODULO  ;;;;;;;;;;

(defrule iniciar_proceso
(declare (salience 5))
(modulo calculo_fuzzy)
=>
(assert (borrar_datos_ejecucion_anterior))
)

(defrule borrar_datos_ejecucion_anterior
(declare (salience 5))
(modulo calculo_fuzzy)
(borrar_datos_ejecucion_anterior)
?f <- (fuzzy $?)
=>
(retract ?f)
)

(defrule borrar_borrar_datos
(declare (salience 5))
(modulo calculo_fuzzy)
?f<- (borrar_datos_ejecucion_anterior)
(not (fuzzy $?))
=>
(retract ?f)
)

(defrule inicializar_fuzzy_inference
(declare (salience 4))
(modulo calculo_fuzzy)
(regla ? consecuente ?v ?)
=>
(assert (fuzzy numerador ?v 0))
(assert (fuzzy denominador ?v 0))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;  PARA COMPROBARLO - MODIFICADO PARA INCLUIR EDAD   ;;;;;;;;;;;;;;;;;;;
;;;;;;;  Reglas para pedir los datos y entrar en el modulo ;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule mostrar_bienvenida
(declare (salience 10))
=>
(printout t crlf "========================================" crlf)
(printout t "SISTEMA DIFUSO DE DOSIFICACION MEDICAMENTO" crlf)
(printout t "Version Modificada - Con Variable Edad" crlf)
(printout t "========================================" crlf)
(printout t "Por favor, introduzca los siguientes datos:" crlf crlf)
)

(defrule pregunta1
(declare (salience 9)) 
=>
(printout t "Temperatura corporal (grados Celsius): ")
(assert (dato temperatura (read)))
) 

(defrule pregunta2 
(declare (salience 8)) 
=>
(printout t "Peso (kilogramos): ")
(assert (dato peso (read)))
)

(defrule pregunta3
(declare (salience 7))
=>
(printout t "Edad (años): ")
(assert (dato edad (read)))
)

(defrule iniciar_calculo
(declare (salience 6))
(dato temperatura ?)
(dato peso ?)
(dato edad ?)
=>
(printout t crlf "Iniciando análisis difuso..." crlf crlf)
(assert (modulo calculo_fuzzy))
)

;; Función para casos de prueba
(deffunction caso_prueba (?temp ?peso ?edad ?descripcion)
   (reset)
   (printout t crlf "=== CASO DE PRUEBA: " ?descripcion " ===" crlf)
   (printout t "Temperatura: " ?temp "°C, Peso: " ?peso "kg, Edad: " ?edad " años" crlf)
   (assert (dato temperatura ?temp))
   (assert (dato peso ?peso))
   (assert (dato edad ?edad))
   (assert (modulo calculo_fuzzy))
   (run))

;; Función para ejecutar ejemplos
(deffunction ejemplos ()
   (printout t crlf "=== EJECUTANDO CASOS DE PRUEBA ===" crlf)
   
   (caso_prueba 36.5 70 30 "Adulto sano")
   (caso_prueba 37.8 45 75 "Anciano destemplado peso bajo")
   (caso_prueba 39.2 50 25 "Joven con fiebre alta peso bajo")
   (caso_prueba 38.5 80 65 "Anciano con fiebre peso alto")
   (caso_prueba 36.8 40 80 "Anciano temperatura normal peso bajo")
   
   (printout t crlf "=== CASOS DE PRUEBA COMPLETADOS ===" crlf))

;; Función de ayuda
(deffunction ayuda ()
   (printout t crlf "=== SISTEMA DIFUSO MODIFICADO ===" crlf)
   (printout t "Comandos disponibles:" crlf)
   (printout t "- (reset)(run)  : Ejecutar análisis interactivo" crlf)
   (printout t "- (ejemplos)    : Ejecutar casos de prueba predefinidos" crlf)
   (printout t "- (ayuda)       : Mostrar esta ayuda" crlf crlf)
   (printout t "Variables de entrada:" crlf)
   (printout t "- Temperatura: normal(35.5-37.3), destemplada(36.8-38.5), alta(38.0+)" crlf)
   (printout t "- Peso: bajo(0-55), medio(50-85), alto(75+)" crlf)
   (printout t "- Edad: joven(0-35), adulto(30-65), anciano(60+)" crlf crlf)
   (printout t "Reglas principales:" crlf)
   (printout t "1. Temperatura normal → dosis cero" crlf)
   (printout t "2-3. Destemplado + peso → dosis según peso" crlf)
   (printout t "4. Temperatura alta → dosis alta" crlf)
   (printout t "5. Destemplado + peso bajo + anciano → dosis media" crlf)
   (printout t "6. Temperatura alta + peso bajo + joven → dosis media" crlf)
   (printout t "7. Temperatura alta + anciano → dosis alta" crlf)
   (printout t "8. Normal + anciano + peso bajo → dosis baja preventiva" crlf))

;; Mensaje inicial del sistema
(defrule mensaje_inicial
(declare (salience 15))
=>
(printout t crlf "Sistema difuso modificado cargado correctamente." crlf)
(printout t "Escriba (reset)(run) para análisis interactivo o (ejemplos) para casos de prueba." crlf)
(printout t "Escriba (ayuda) para más información." crlf)) 
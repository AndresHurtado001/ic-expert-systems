;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;   RAZONAMIENTO BAYESIANO   ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;  SISTEMA EXPERTO PARA DIAGNOSTICO DE COVID-19 ;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;; Adaptado del ejemplo de Juan Luis Castro Peña ;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deffacts relaciones_causa_efecto
(influye zona_incidencia COVID19)    ; zona de incidencia influye en la probabilidad de COVID19
(influye vacunacion COVID19)         ; vacunación influye en la probabilidad de COVID19
(efecto fiebre COVID19)              ; fiebre es un efecto o síntoma común de COVID19
(efecto tos COVID19)                 ; tos es un efecto o síntoma común de COVID19
)

(deffacts probabilidad_variables_que_influyen
(prob zona_incidencia alta 0.15)
(prob zona_incidencia media 0.25)
(prob zona_incidencia baja 0.60)
(prob vacunacion vacunado 0.70)
(prob vacunacion no_vacunado 0.30)
)

(deffacts distribucion_segun_valores_variables_que_influyen
; Probabilidades condicionales P(COVID19|zona_incidencia, vacunacion)
(probcond2 COVID19 SI zona_incidencia alta vacunacion vacunado 0.08)
(probcond2 COVID19 SI zona_incidencia alta vacunacion no_vacunado 0.25)
(probcond2 COVID19 SI zona_incidencia media vacunacion vacunado 0.03)
(probcond2 COVID19 SI zona_incidencia media vacunacion no_vacunado 0.12)
(probcond2 COVID19 SI zona_incidencia baja vacunacion vacunado 0.008)
(probcond2 COVID19 SI zona_incidencia baja vacunacion no_vacunado 0.04)
)

(deffacts probabilidad_efectos
; Probabilidades de síntomas dado COVID19
(probcond fiebre sin_fiebre COVID19 SI 0.15)
(probcond fiebre fiebre_moderada COVID19 SI 0.45)
(probcond fiebre fiebre_alta COVID19 SI 0.40)
(probcond fiebre sin_fiebre COVID19 NO 0.85)
(probcond fiebre fiebre_moderada COVID19 NO 0.12)
(probcond fiebre fiebre_alta COVID19 NO 0.03)

(probcond tos con_tos COVID19 SI 0.75)
(probcond tos sin_tos COVID19 SI 0.25)
(probcond tos con_tos COVID19 NO 0.20)
(probcond tos sin_tos COVID19 NO 0.80)
)

; Probabilidades del test
(deffacts probabilidad_test
(probcond test positivo COVID19 SI 0.90)
(probcond test negativo COVID19 SI 0.10)
(probcond test positivo COVID19 NO 0.01)
(probcond test negativo COVID19 NO 0.99)
)

; Inicializamos valores para calculos a partir de probcond2
(deffacts inicializacion_probabilidades
(probconj2 COVID19 SI zona_incidencia alta 0)
(probconj2 COVID19 SI zona_incidencia media 0)
(probconj2 COVID19 SI zona_incidencia baja 0)
(probconj2 COVID19 SI vacunacion vacunado 0)
(probconj2 COVID19 SI vacunacion no_vacunado 0)
(prob COVID19 SI 0)
)

(defrule inicio
=>
(printout t "Sistema Experto para Diagnostico de COVID-19" crlf)
(printout t "Basado en Razonamiento Bayesiano" crlf)
(assert (informar datos))
(printout t crlf crlf "DATOS: Los datos estadísticos de que dispongo son:" crlf)
)

;;;; MODULO INFORMAR DATOS ;;;;

(defrule mostrar_prob_simples
(declare (salience 10))
(informar datos)
(influye ?i ?X) 
(prob ?i ?v  ?p)
=>
(printout t "Probabilidad de " ?i "=" ?v " es " ?p crlf)
)

(defrule mostrar_prob_condicionales
(declare (salience 9))
(informar datos)
(efecto ?e ?X) 
(probcond ?e ?v ?X SI ?p)
=>
(printout t "Probabilidad de " ?e "=" ?v " si " ?X " es " ?p crlf)
)

(defrule mostrar_prob_condicionales_bis
(declare (salience 9))
(informar datos)
(efecto ?e ?X) 
(probcond ?e ?v ?X NO ?p)
=>
(printout t "Probabilidad de " ?e "=" ?v " si no " ?X " es " ?p crlf)
)

(defrule mostrar_prob_condicionales2
(declare (salience 8))
(informar datos)
(probcond2 ?X SI ?i1 ?v1 ?i2 ?v2 ?p)
=>
(printout t "Probabilidad de " ?X " si " ?i1 "=" ?v1 " y " ?i2 "=" ?v2 " es " ?p crlf)
)

(defrule mostrar_prob_test
(declare (salience 8))
(informar datos)
(probcond test ?resultado ?X ?estado ?p)
=>
(printout t "Probabilidad de test " ?resultado " si " ?X " " ?estado " es " ?p crlf)
)

(defrule ir_a_deducciones_simples
(informar datos)
=>
(printout t crlf crlf "DEDUCCIONES SIMPLES:" crlf)
(assert (deducciones simples))
)

;;;;;;;  MODULO DEDUCCIONES SIMPLES

(defrule calcula_condicionada_negado
(declare (salience 3))
(deducciones simples)
(probcond ?e si ?X ?v ?p)
=>
(assert (probcond ?e no ?X ?v (- 1 ?p)))
)

(defrule probconj3
(declare (salience 2))
(deducciones simples)
(probcond2 ?X SI ?c1 ?v1 ?c2 ?v2 ?pc)
(prob ?c1 ?v1 ?p1)
(prob ?c2 ?v2 ?p2)
=>
(bind ?p (* (* ?pc ?p1) ?p2))
(assert (probconj3 ?X SI ?c1 ?v1 ?c2 ?v2 ?p))
(assert (sumar probconj2 ?X SI ?c1 ?v1 ?p))
(assert (sumar probconj2 ?X SI ?c2 ?v2 ?p))
(assert (sumar prob ?X SI ?p))
)

(defrule probconj2
(declare (salience 3))
(deducciones simples)
?f <- (probconj2 ?X SI ?c ?v ?p)
?g <- (sumar probconj2 ?X SI ?c ?v ?p1)
=>
(assert (probconj2 ?X SI ?c ?v (+ ?p ?p1)))
(retract ?f ?g)
)

(defrule calcula_probabilidad_condicionada
(declare (salience 1))
(deducciones simples)
(probconj2 ?X SI ?c ?v ?p)
(prob ?c ?v ?pc)
=>
(assert (probcond ?X SI ?c ?v (/ ?p ?pc)))
)

(defrule calcula_probabilidad
(declare (salience 2))
(deducciones simples)
?f <- (prob ?X SI ?p)
?g <- (sumar prob ?X SI ?pc)
=>
(assert (prob ?X SI (+ ?p ?pc)))
(retract ?f ?g)
)

(defrule mostrar_prob_condicionales_tris
(deducciones simples)
(probcond ?X SI ?i ?v ?p)
=>
(printout t "Probabilidad de " ?X " si " ?i "=" ?v " es " ?p crlf)
)

(defrule Informa_probabilidad_a_priori
(declare (salience -1))
(deducciones simples)
(prob ?X SI ?p)
=>
(printout t crlf crlf "--> Segun los datos estadisticos: " crlf)
(printout t crlf "A PRIORI: la probabilidad de " ?X " es: " ?p crlf)
(printout t crlf)
)

(defrule ir_a_red_causal_causas
(declare (salience -2))
?f <- (deducciones simples)
=>
(printout t crlf crlf "INDAGANDO: Vamos a indagar en base a esos datos" crlf)
(retract ?f)
(assert (red causal causas))
)

;;;;;; MODULO RED CAUSAL CAUSAS

(defrule inferencia0causas
(red causal causas)
(influye ?c1 ?X)
(influye ?c2 ?X)
(test (neq ?c1 ?c2))
(valor ?c1 Desconocido)
(valor ?c2 Desconocido)
(prob ?X SI ?p)
=>
(assert (prob_posteriori_causas ?X ?p))
(assert (prob_conjunta ?X ?p))
(assert (prob_conjunta_negativo ?X (- 1 ?p)))
)

(defrule inferencia1causas
(red causal causas)
(influye ?c1 ?X)
(influye ?c2 ?X)
(valor ?c1 ?v1)
(valor ?c2 Desconocido)
(probcond ?X SI ?c1 ?v1 ?p+x/c)
(prob ?c1 ?v1 ?p)
=>
(assert (prob_posteriori_causas ?X ?p+x/c))
(assert (prob_conjunta ?X (* ?p ?p+x/c)))
(assert (prob_conjunta_negativo ?X (* ?p (- 1 ?p+x/c))))
(printout t  "--> " ?c1 " influye en la probabilidad de " ?X crlf)
(printout t "--> Como " ?c1 " toma el valor " ?v1 ":" crlf)
(printout t crlf "CON ESOS FACTORES: La probabilidad de " ?X " ha cambiado a " ?p+x/c crlf)
(printout t crlf)
)

(defrule inferencia2causas
(red causal causas)
(influye ?c1 ?X)
(influye ?c2 ?X)
(test (neq ?c1 ?c2))
(valor ?c1 ?v1)
(valor ?c2 ?v2)
(probcond2 ?X SI ?c1 ?v1 ?c2 ?v2 ?p+x/c1c2)
(prob ?c1 ?v1 ?p1)
(prob ?c2 ?v2 ?p2)
=>
(assert (prob_posteriori_causas ?X  ?p+x/c1c2))
(assert (prob_conjunta ?X (* ?p2 (* ?p1 ?p+x/c1c2))))
(assert (prob_conjunta_negativo ?X (* ?p2 (* ?p1 (- 1 ?p+x/c1c2)))))
(printout t  "---> " ?c1 " y " ?c2 " influyen la probabilidad de " ?X crlf)
(printout t "--->  Como " ?c1 " toma el valor " ?v1 " y " ?c2 " toma el valor " ?v2 ":" crlf)
(printout t crlf "CON ESOS FACTORES: La probabilidad de " ?X " ha cambiado a " ?p+x/c1c2 crlf)
(printout t crlf)
)

(defrule ir_a_red_causal_efectos
(declare (salience -1))
?f <- (red causal causas)
=>
(printout t crlf crlf "BUSCANDO INDICIOS" crlf)
(retract ?f)
(assert (red causal efectos))
)
  
;;;;; MODULO RED CAUSAL EFECTOS   
  
(defrule redcausal1efecto
(red causal efectos)
(efecto ?e ?X) 
(valor ?e ?v & ~Desconocido)
(probcond ?e ?v ?X SI ?pe/+x)
(probcond ?e ?v ?X NO ?pe/-x)
=>
(assert (multiplicar prob_conjunta ?pe/+x)) 
(assert (multiplicar prob_conjunta_negativo ?pe/-x)) 
(printout t "--> " ?e " es un efecto de " ?X ". Como " ?e " toma el valor " ?v ":" crlf)
(printout t "--> vamos a utilizarlo para actualizar la probabilidad de " ?X crlf)
(printout t crlf)
)

(defrule actualizar_prob_conjunta
(red causal efectos)
?f <- (prob_conjunta ?X ?p+x)
?g <- (multiplicar prob_conjunta ?pe/+x)
=>
(bind ?p+x+e (* ?pe/+x ?p+x))
(assert (prob_conjunta ?X ?p+x+e))
(retract ?f ?g) 
)

(defrule actualizar_prob_conjunta_negativa
(red causal efectos)
?f <- (prob_conjunta_negativo ?X ?p)
?g <- (multiplicar prob_conjunta_negativo ?pe)
=>
(assert (prob_conjunta_negativo ?X (* ?p ?pe)))
(retract ?f ?g) 
)

(defrule prob_posteriori
(declare (salience -1))
(red causal efectos)
(prob_conjunta ?X ?p+x)
(prob_conjunta_negativo ?X ?p-x)
=>
(bind ?pc (+ ?p+x ?p-x))
(bind ?p (/ ?p+x ?pc))
(assert (prob_posteriori ?X ?p))
(printout t "FINALMENTE: Por el teorema de bayes la probabilidad de " ?X " ha cambiado a " ?p crlf)
(printout t crlf)
)

; Regla para aplicar test adicional
(defrule aplicar_test
(declare (salience -2))
(red causal efectos)
(prob_posteriori ?X ?p_antes_test)
(valor test ?resultado_test & ~no_realizado)
(probcond test ?resultado_test ?X SI ?p_test_si)
(probcond test ?resultado_test ?X NO ?p_test_no)
=>
(bind ?p_conjunta_test_si (* ?p_antes_test ?p_test_si))
(bind ?p_conjunta_test_no (* (- 1 ?p_antes_test) ?p_test_no))
(bind ?p_total_test (+ ?p_conjunta_test_si ?p_conjunta_test_no))
(bind ?p_final (/ ?p_conjunta_test_si ?p_total_test))
(printout t "APLICANDO TEST: Resultado del test: " ?resultado_test crlf)
(printout t "Probabilidad final de " ?X " despues del test: " ?p_final crlf)
(printout t crlf)
)

; Regla para cuando no se realiza test
(defrule sin_test
(declare (salience -2))
(red causal efectos)
(prob_posteriori ?X ?p_final)
(valor test no_realizado)
=>
(printout t "SIN TEST: No se ha realizado test adicional" crlf)
(printout t "Probabilidad final de " ?X ": " ?p_final crlf)
(printout t crlf)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;   PREGUNTAS AL USUARIO  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule preguntar_zona_incidencia
(red causal causas)
=>
(printout t "Escribe una opcion: La zona de incidencia es (1=alta 2=media 3=baja 4=Desconocido): " )
(bind ?respuesta (read))
(if (= ?respuesta 1) then (assert (valor zona_incidencia alta))
  else (if (= ?respuesta 2) then (assert (valor zona_incidencia media))
    else (if (= ?respuesta 3) then (assert (valor zona_incidencia baja))
	 else (assert (valor zona_incidencia Desconocido)))))
(printout t crlf)	 
)

(defrule preguntar_vacunacion
(red causal causas)
=>
(printout t "Escribe una opcion: Estado de vacunacion (1=vacunado 2=no_vacunado 3=Desconocido): " )
(bind ?respuesta (read))
(if (= ?respuesta 1) then (assert (valor vacunacion vacunado))
  else (if (= ?respuesta 2) then (assert (valor vacunacion no_vacunado))
	 else (assert (valor vacunacion Desconocido))))
(printout t crlf)
)

(defrule preguntar_fiebre
(red causal efectos)
=>
(printout t "Escribe una opcion: Nivel de fiebre (1=sin_fiebre 2=fiebre_moderada 3=fiebre_alta 4=Desconocido): " )
(bind ?respuesta (read))
(if (= ?respuesta 1) then (assert (valor fiebre sin_fiebre))
  else (if (= ?respuesta 2) then (assert (valor fiebre fiebre_moderada))
    else (if (= ?respuesta 3) then (assert (valor fiebre fiebre_alta))
	 else (assert (valor fiebre Desconocido)))))
(printout t crlf)
)

(defrule preguntar_tos
(red causal efectos)
=>
(printout t "Escribe una opcion: Presencia de tos (1=con_tos 2=sin_tos 3=Desconocido): " )
(bind ?respuesta (read))
(if (= ?respuesta 1) then (assert (valor tos con_tos))
  else (if (= ?respuesta 2) then (assert (valor tos sin_tos))
	 else (assert (valor tos Desconocido))))
(printout t crlf)
)

(defrule preguntar_test
(declare (salience -3))
(red causal efectos)
(prob_posteriori ?X ?p)
=>
(printout t "¿Se ha realizado un test? (1=positivo 2=negativo 3=no_realizado): " )
(bind ?respuesta (read))
(if (= ?respuesta 1) then (assert (valor test positivo))
  else (if (= ?respuesta 2) then (assert (valor test negativo))
	 else (assert (valor test no_realizado))))
(printout t crlf)
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;; CASOS ESPECÍFICOS PREDEFINIDOS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Caso 1: zona alta incidencia, no vacunado, fiebre alta, sin tos
(defrule caso1
(declare (salience 100))
?f <- (inicio)
=>
(printout t crlf "=== CASO 1: Zona alta incidencia, no vacunado, fiebre alta, sin tos ===" crlf)
(assert (valor zona_incidencia alta))
(assert (valor vacunacion no_vacunado))
(assert (valor fiebre fiebre_alta))
(assert (valor tos sin_tos))
(assert (calcular_caso 1))
(retract ?f)
)

; Caso 2: zona alta incidencia, vacunado, fiebre alta, con tos (calcular NO COVID)
(defrule caso2
(declare (salience 99))
(calcular_caso 1)
(prob_posteriori COVID19 ?p1)
?f1 <- (valor zona_incidencia alta)
?f2 <- (valor vacunacion no_vacunado)
?f3 <- (valor fiebre fiebre_alta)
?f4 <- (valor tos sin_tos)
=>
(printout t crlf "=== CASO 2: Zona alta incidencia, vacunado, fiebre alta, con tos ===" crlf)
(printout t "Resultado CASO 1 - Probabilidad COVID19: " ?p1 crlf crlf)
(retract ?f1 ?f2 ?f3 ?f4)
(assert (valor zona_incidencia alta))
(assert (valor vacunacion vacunado))
(assert (valor fiebre fiebre_alta))
(assert (valor tos con_tos))
(assert (calcular_caso 2))
)

; Caso 3: zona desconocida, no vacunado, fiebre alta, con tos
(defrule caso3
(declare (salience 98))
(calcular_caso 2)
(prob_posteriori COVID19 ?p2)
?f1 <- (valor zona_incidencia alta)
?f2 <- (valor vacunacion vacunado)
?f3 <- (valor fiebre fiebre_alta)
?f4 <- (valor tos con_tos)
=>
(printout t crlf "=== CASO 3: Zona desconocida, no vacunado, fiebre alta, con tos ===" crlf)
(printout t "Resultado CASO 2 - Probabilidad NO COVID19: " (- 1 ?p2) crlf crlf)
(retract ?f1 ?f2 ?f3 ?f4)
(assert (valor zona_incidencia Desconocido))
(assert (valor vacunacion no_vacunado))
(assert (valor fiebre fiebre_alta))
(assert (valor tos con_tos))
(assert (calcular_caso 3))
)

; Caso 4: igual que caso 3 pero con test negativo
(defrule caso4
(declare (salience 97))
(calcular_caso 3)
(prob_posteriori COVID19 ?p3)
=>
(printout t crlf "=== CASO 4: Igual que caso 3 pero con test negativo ===" crlf)
(printout t "Resultado CASO 3 - Probabilidad COVID19: " ?p3 crlf crlf)
(assert (valor test negativo))
(assert (calcular_caso 4))
)

(defrule mostrar_resultado_final
(declare (salience 96))
(calcular_caso 4)
(prob_posteriori COVID19 ?p_antes_test)
(prob_conjunta COVID19 ?p_conjunta_si)
(prob_conjunta_negativo COVID19 ?p_conjunta_no)
(probcond test negativo COVID19 SI ?p_test_si)
(probcond test negativo COVID19 NO ?p_test_no)
=>
(bind ?p_conjunta_test_si (* ?p_antes_test ?p_test_si))
(bind ?p_conjunta_test_no (* (- 1 ?p_antes_test) ?p_test_no))
(bind ?p_total_test (+ ?p_conjunta_test_si ?p_conjunta_test_no))
(bind ?p_final (/ ?p_conjunta_test_si ?p_total_test))
(printout t "Resultado CASO 4 - Probabilidad COVID19 despues del test negativo: " ?p_final crlf)
(printout t crlf "=== RESUMEN DE TODOS LOS CASOS ===" crlf)
) 
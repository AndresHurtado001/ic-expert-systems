;; Sistema Completo de Diagnóstico de Averías de Coche
;; Implementado en CLIPS con factores de certeza
;; Incluye preguntas automáticas, todas las reglas y explicaciones

;; Plantillas para los hechos
(deftemplate FactorCerteza
   (slot hipotesis)
   (slot valor (allowed-values si no))
   (slot certeza (type NUMBER)))

(deftemplate Evidencia
   (slot tipo)
   (slot valor (allowed-values si no)))

(deftemplate Preguntado
   (slot evidencia))

(deftemplate Explicacion
   (slot hipotesis)
   (slot regla)
   (slot antecedentes (type STRING))
   (slot certeza (type NUMBER)))

(deftemplate DiagnosticoFinal
   (slot hipotesis)
   (slot certeza (type NUMBER)))

;; Función para encadenar factores de certeza
(deffunction encadenado (?fc_antecedente ?fc_regla)
   (if (> ?fc_antecedente 0)
      then (bind ?rv (* ?fc_antecedente ?fc_regla))
      else (bind ?rv 0))
   ?rv)

;; Función para combinar factores de certeza
(deffunction combinacion (?fc1 ?fc2)
   (if (and (> ?fc1 0) (> ?fc2 0))
      then (bind ?rv (- (+ ?fc1 ?fc2) (* ?fc1 ?fc2)))
      else (if (and (< ?fc1 0) (< ?fc2 0))
         then (bind ?rv (+ (+ ?fc1 ?fc2) (* ?fc1 ?fc2)))
         else (bind ?rv (/ (+ ?fc1 ?fc2) (- 1 (min (abs ?fc1) (abs ?fc2)))))))
   ?rv)

;; Función para preguntar por una evidencia específica
(deffunction preguntar (?evidencia ?pregunta)
   (printout t ?pregunta " (si/no): ")
   (bind ?respuesta (read))
   (while (and (neq ?respuesta si) (neq ?respuesta no))
      (printout t "Por favor responda 'si' o 'no': ")
      (bind ?respuesta (read)))
   (assert (Evidencia (tipo ?evidencia) (valor ?respuesta)))
   (assert (Preguntado (evidencia ?evidencia))))

;; Reglas para preguntar por evidencias cuando se necesiten
(defrule preguntar_hace_intentos
   (declare (salience 100))
   (not (Preguntado (evidencia hace_intentos_arrancar)))
   (not (Evidencia (tipo hace_intentos_arrancar)))
   =>
   (preguntar hace_intentos_arrancar "¿Hace intentos de arrancar el coche?"))

(defrule preguntar_gasolina
   (declare (salience 100))
   (not (Preguntado (evidencia hay_gasolina_en_deposito)))
   (not (Evidencia (tipo hay_gasolina_en_deposito)))
   =>
   (preguntar hay_gasolina_en_deposito "¿Hay gasolina en el depósito?"))

(defrule preguntar_luces
   (declare (salience 100))
   (not (Preguntado (evidencia encienden_las_luces)))
   (not (Evidencia (tipo encienden_las_luces)))
   =>
   (preguntar encienden_las_luces "¿Encienden las luces del coche?"))

(defrule preguntar_motor
   (declare (salience 100))
   (not (Preguntado (evidencia gira_motor)))
   (not (Evidencia (tipo gira_motor)))
   =>
   (preguntar gira_motor "¿Gira el motor cuando intenta arrancar?"))

;; Convertir evidencias en factores de certeza
(defrule certeza_evidencias
   (declare (salience 90))
   (Evidencia (tipo ?e) (valor ?r))
   (not (FactorCerteza (hipotesis ?e) (valor ?r)))
   =>
   (assert (FactorCerteza (hipotesis ?e) (valor ?r) (certeza 1))))

;; R1: SI el motor obtiene gasolina Y el motor gira ENTONCES problemas con las bujías con certeza 0.7
(defrule R1
   (declare (salience 50))
   (FactorCerteza (hipotesis motor_llega_gasolina) (valor si) (certeza ?f1))
   (FactorCerteza (hipotesis gira_motor) (valor si) (certeza ?f2))
   (test (and (> ?f1 0) (> ?f2 0)))
   (not (FactorCerteza (hipotesis problema_bujias) (valor si)))
   =>
   (bind ?fc_combinado (* ?f1 ?f2))
   (bind ?fc_final (encadenado ?fc_combinado 0.7))
   (assert (FactorCerteza (hipotesis problema_bujias) (valor si) (certeza ?fc_final)))
   (assert (Explicacion (hipotesis problema_bujias) (regla R1) 
           (antecedentes "El motor obtiene gasolina Y el motor gira")
           (certeza ?fc_final)))
   (printout t "APLICANDO R1: Motor obtiene gasolina (" ?f1 ") Y gira (" ?f2 ") -> Problema bujías (" ?fc_final ")" crlf))

;; R2: SI NO gira el motor ENTONCES problema con el starter con certeza 0.8
(defrule R2
   (declare (salience 50))
   (FactorCerteza (hipotesis gira_motor) (valor no) (certeza ?f1))
   (test (> ?f1 0))
   =>
   (bind ?fc_final (encadenado ?f1 0.8))
   (if (not (any-factp ((?fc FactorCerteza)) 
                      (and (eq ?fc:hipotesis problema_starter) (eq ?fc:valor si))))
      then (assert (FactorCerteza (hipotesis problema_starter) (valor si) (certeza ?fc_final)))
      else (do-for-all-facts ((?fc FactorCerteza))
                            (and (eq ?fc:hipotesis problema_starter) (eq ?fc:valor si))
                            (bind ?fc_anterior ?fc:certeza)
                            (retract ?fc)
                            (bind ?fc_combinado (combinacion ?fc_anterior ?fc_final))
                            (assert (FactorCerteza (hipotesis problema_starter) (valor si) (certeza ?fc_combinado)))
                            (bind ?fc_final ?fc_combinado)))
   (assert (Explicacion (hipotesis problema_starter) (regla R2) 
           (antecedentes "NO gira el motor")
           (certeza ?fc_final)))
   (printout t "APLICANDO R2: NO gira motor (" ?f1 ") -> Problema starter (" ?fc_final ")" crlf))

;; R3: SI NO encienden las luces ENTONCES problemas con la batería con certeza 0.9
(defrule R3
   (declare (salience 50))
   (FactorCerteza (hipotesis encienden_las_luces) (valor no) (certeza ?f1))
   (test (> ?f1 0))
   =>
   (bind ?fc_final (encadenado ?f1 0.9))
   (if (not (any-factp ((?fc FactorCerteza)) 
                      (and (eq ?fc:hipotesis problema_bateria) (eq ?fc:valor si))))
      then (assert (FactorCerteza (hipotesis problema_bateria) (valor si) (certeza ?fc_final)))
      else (do-for-all-facts ((?fc FactorCerteza))
                            (and (eq ?fc:hipotesis problema_bateria) (eq ?fc:valor si))
                            (bind ?fc_anterior ?fc:certeza)
                            (retract ?fc)
                            (bind ?fc_combinado (combinacion ?fc_anterior ?fc_final))
                            (assert (FactorCerteza (hipotesis problema_bateria) (valor si) (certeza ?fc_combinado)))
                            (bind ?fc_final ?fc_combinado)))
   (assert (Explicacion (hipotesis problema_bateria) (regla R3) 
           (antecedentes "NO encienden las luces")
           (certeza ?fc_final)))
   (printout t "APLICANDO R3: NO encienden luces (" ?f1 ") -> Problema batería (" ?fc_final ")" crlf))

;; R4: SI hay gasolina en el deposito ENTONCES el motor obtiene gasolina con certeza 0.9
(defrule R4
   (declare (salience 60))
   (FactorCerteza (hipotesis hay_gasolina_en_deposito) (valor si) (certeza ?f1))
   (test (> ?f1 0))
   (not (FactorCerteza (hipotesis motor_llega_gasolina) (valor si)))
   =>
   (bind ?fc_final (encadenado ?f1 0.9))
   (assert (FactorCerteza (hipotesis motor_llega_gasolina) (valor si) (certeza ?fc_final)))
   (assert (Explicacion (hipotesis motor_llega_gasolina) (regla R4) 
           (antecedentes "Hay gasolina en el depósito")
           (certeza ?fc_final)))
   (printout t "APLICANDO R4: Hay gasolina (" ?f1 ") -> Motor obtiene gasolina (" ?fc_final ")" crlf))

;; R5: SI hace intentos de arrancar ENTONCES problema con el starter con certeza -0.6
(defrule R5
   (declare (salience 50))
   (FactorCerteza (hipotesis hace_intentos_arrancar) (valor si) (certeza ?f1))
   (test (> ?f1 0))
   =>
   (bind ?fc_final (encadenado ?f1 -0.6))
   (if (not (any-factp ((?fc FactorCerteza)) 
                      (and (eq ?fc:hipotesis problema_starter) (eq ?fc:valor si))))
      then (assert (FactorCerteza (hipotesis problema_starter) (valor si) (certeza ?fc_final)))
      else (do-for-all-facts ((?fc FactorCerteza))
                            (and (eq ?fc:hipotesis problema_starter) (eq ?fc:valor si))
                            (bind ?fc_anterior ?fc:certeza)
                            (retract ?fc)
                            (bind ?fc_combinado (combinacion ?fc_anterior ?fc_final))
                            (assert (FactorCerteza (hipotesis problema_starter) (valor si) (certeza ?fc_combinado)))
                            (bind ?fc_final ?fc_combinado)))
   (assert (Explicacion (hipotesis problema_starter) (regla R5) 
           (antecedentes "Hace intentos de arrancar (evidencia contra starter)")
           (certeza ?fc_final)))
   (printout t "APLICANDO R5: Hace intentos (" ?f1 ") -> Problema starter (" ?fc_final ") [NEGATIVO]" crlf))

;; R6: SI hace intentos de arrancar ENTONCES problema con la batería con certeza 0.5
(defrule R6
   (declare (salience 50))
   (FactorCerteza (hipotesis hace_intentos_arrancar) (valor si) (certeza ?f1))
   (test (> ?f1 0))
   =>
   (bind ?fc_final (encadenado ?f1 0.5))
   (if (not (any-factp ((?fc FactorCerteza)) 
                      (and (eq ?fc:hipotesis problema_bateria) (eq ?fc:valor si))))
      then (assert (FactorCerteza (hipotesis problema_bateria) (valor si) (certeza ?fc_final)))
      else (do-for-all-facts ((?fc FactorCerteza))
                            (and (eq ?fc:hipotesis problema_bateria) (eq ?fc:valor si))
                            (bind ?fc_anterior ?fc:certeza)
                            (retract ?fc)
                            (bind ?fc_combinado (combinacion ?fc_anterior ?fc_final))
                            (assert (FactorCerteza (hipotesis problema_bateria) (valor si) (certeza ?fc_combinado)))
                            (bind ?fc_final ?fc_combinado)))
   (assert (Explicacion (hipotesis problema_bateria) (regla R6) 
           (antecedentes "Hace intentos de arrancar")
           (certeza ?fc_final)))
   (printout t "APLICANDO R6: Hace intentos (" ?f1 ") -> Problema batería (" ?fc_final ")" crlf))

;; Regla para determinar el diagnóstico final
(defrule diagnostico_final
   (declare (salience -10))
   (Preguntado (evidencia hace_intentos_arrancar))
   (Preguntado (evidencia hay_gasolina_en_deposito))
   (Preguntado (evidencia encienden_las_luces))
   (Preguntado (evidencia gira_motor))
   =>
   (printout t crlf "======================================" crlf)
   (printout t "ANÁLISIS COMPLETO DE DIAGNÓSTICO" crlf)
   (printout t "======================================" crlf)
   
   ;; Buscar la hipótesis con mayor certeza
   (bind ?max_certeza -2)
   (bind ?diagnostico_principal ninguno)
   
   (do-for-all-facts ((?f FactorCerteza)) 
      (and (or (eq ?f:hipotesis problema_starter)
               (eq ?f:hipotesis problema_bujias)
               (eq ?f:hipotesis problema_bateria))
           (eq ?f:valor si)
           (> ?f:certeza ?max_certeza))
      (bind ?max_certeza ?f:certeza)
      (bind ?diagnostico_principal ?f:hipotesis))
   
   (if (> ?max_certeza 0)
      then 
         (printout t crlf ">>> DIAGNÓSTICO PRINCIPAL <<<" crlf)
         (printout t "PROBLEMA: " ?diagnostico_principal crlf)
         (printout t "CERTEZA: " ?max_certeza crlf)
         (assert (DiagnosticoFinal (hipotesis ?diagnostico_principal) (certeza ?max_certeza)))
         
         (printout t crlf ">>> EXPLICACIÓN DETALLADA <<<" crlf)
         (do-for-all-facts ((?e Explicacion))
            (eq ?e:hipotesis ?diagnostico_principal)
            (printout t "• " ?e:regla ": " ?e:antecedentes " (certeza: " ?e:certeza ")" crlf))
            
      else
         (printout t "No se pudo determinar un diagnóstico claro." crlf))
   
   (printout t crlf ">>> RESUMEN DE TODOS LOS RESULTADOS <<<" crlf)
   (do-for-all-facts ((?f FactorCerteza))
      (and (or (eq ?f:hipotesis problema_starter)
               (eq ?f:hipotesis problema_bujias)
               (eq ?f:hipotesis problema_bateria))
           (eq ?f:valor si))
      (printout t "• " ?f:hipotesis ": " ?f:certeza crlf))
   
   (printout t crlf ">>> REGLAS APLICADAS <<<" crlf)
   (do-for-all-facts ((?e Explicacion)) TRUE
      (printout t "• " ?e:regla ": " ?e:antecedentes " -> " ?e:hipotesis " (" ?e:certeza ")" crlf))
   
   (printout t crlf "======================================" crlf)
   (printout t "DIAGNÓSTICO COMPLETADO" crlf)
   (printout t "======================================" crlf))

;; Función principal para iniciar el diagnóstico
(deffunction iniciar_diagnostico ()
   (reset)
   (printout t crlf "==========================================" crlf)
   (printout t "SISTEMA EXPERTO DE DIAGNÓSTICO DE COCHE" crlf)
   (printout t "==========================================" crlf)
   (printout t "Este sistema diagnosticará por qué su coche no arranca" crlf)
   (printout t "Responda las preguntas con 'si' o 'no'" crlf)
   (printout t "==========================================" crlf crlf)
   (run)
   (printout t crlf "Presione Enter para continuar..." crlf)
   (read))

;; Función para casos de prueba rápidos
(deffunction caso_prueba (?nombre ?intento ?gasolina ?luces ?gira)
   (reset)
   (printout t crlf "=== CASO DE PRUEBA: " ?nombre " ===" crlf)
   (assert (Evidencia (tipo hace_intentos_arrancar) (valor ?intento)))
   (assert (Evidencia (tipo hay_gasolina_en_deposito) (valor ?gasolina)))
   (assert (Evidencia (tipo encienden_las_luces) (valor ?luces)))
   (assert (Evidencia (tipo gira_motor) (valor ?gira)))
   (assert (Preguntado (evidencia hace_intentos_arrancar)))
   (assert (Preguntado (evidencia hay_gasolina_en_deposito)))
   (assert (Preguntado (evidencia encienden_las_luces)))
   (assert (Preguntado (evidencia gira_motor)))
   (run))

;; Casos de prueba predefinidos
(deffunction caso_bateria ()
   (caso_prueba "Problema de Batería" no si no no))

(deffunction caso_bujias ()
   (caso_prueba "Problema de Bujías" si si si si))

(deffunction caso_starter ()
   (caso_prueba "Problema de Starter" no si si no))

(deffunction caso_mixto ()
   (caso_prueba "Caso Mixto Complejo" si si no no))

;; Función de ayuda
(deffunction ayuda ()
   (printout t crlf "=== COMANDOS DISPONIBLES ===" crlf)
   (printout t "(iniciar_diagnostico) - Inicia el diagnóstico interactivo" crlf)
   (printout t "(caso_bateria)        - Prueba caso de problema de batería" crlf)
   (printout t "(caso_bujias)         - Prueba caso de problema de bujías" crlf)
   (printout t "(caso_starter)        - Prueba caso de problema de starter" crlf)
   (printout t "(caso_mixto)          - Prueba caso complejo" crlf)
   (printout t "(ayuda)               - Muestra esta ayuda" crlf crlf)
   (printout t "Para usar: escriba el comando y presione Enter" crlf))

;; Regla de inicialización que se ejecuta al cargar
(defrule mensaje_inicial
   (declare (salience 1000))
   (initial-fact)
   =>
   (printout t crlf "Sistema cargado correctamente." crlf)
   (printout t "Escriba (iniciar_diagnostico) para empezar o (ayuda) para ver comandos." crlf)) 
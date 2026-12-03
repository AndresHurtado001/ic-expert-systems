;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;; SISTEMA EXPERTO: ¿VUELAN LOS ANIMALES? ;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;; USANDO LÓGICA POR DEFECTO ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;;;;;;;;;;;;;;;;; HECHOS INICIALES ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(deffacts datos
; Aves específicas
(ave gorrion) 
(ave paloma) 
(ave aguila) 
(ave pinguino)

; Mamíferos específicos
(mamifero vaca) 
(mamifero perro) 
(mamifero caballo)

; Casos específicos donde sabemos con seguridad
(vuela pinguino no seguro)
)

;;;;;;;;;;;;;;;;;; REGLAS SEGURAS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Las aves son animales
(defrule aves_son_animales
(ave ?x)
=>
(assert (animal ?x))
(bind ?expl (str-cat "sabemos que " ?x " es un animal porque las aves son un tipo de animal"))
(assert (explicacion animal ?x ?expl))
)

; Los mamíferos son animales
(defrule mamiferos_son_animales
(mamifero ?x)
=>
(assert (animal ?x))
(bind ?expl (str-cat "sabemos que " ?x " es un animal porque los mamíferos son un tipo de animal"))
(assert (explicacion animal ?x ?expl))
)

;;;;;;;;;;;;;;;;;; REGLAS POR DEFECTO ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Casi todas las aves vuelan --> asumir por defecto que las aves vuelan
(defrule ave_vuela_por_defecto
(declare (salience -1))
(ave ?x)
(not (vuela ?x ? ?))
=>
(assert (vuela ?x si por_defecto))
(bind ?expl (str-cat "asumo que " ?x " vuela, porque casi todas las aves vuelan"))
(assert (explicacion vuela ?x ?expl))
)

; Retractar por defecto cuando hay información segura
(defrule retracta_vuela_por_defecto
(declare (salience 1))
?f <- (vuela ?x ?r por_defecto)
(vuela ?x ?s seguro)
=>
(retract ?f)
(bind ?expl (str-cat "retractamos que " ?x " " ?r " vuela por defecto, porque sabemos seguro que " ?x " " ?s " vuela"))
(assert (explicacion retracta_vuela ?x ?expl))
)

; La mayor parte de los animales no vuelan --> asumir por defecto que no vuelan
(defrule mayor_parte_animales_no_vuelan
(declare (salience -2))
(animal ?x)
(not (vuela ?x ? ?))
=>
(assert (vuela ?x no por_defecto))
(bind ?expl (str-cat "asumo que " ?x " no vuela, porque la mayor parte de los animales no vuelan"))
(assert (explicacion vuela ?x ?expl))
)

;;;;;;;;;;;;;;;;;; REGLAS DE INTERACCIÓN ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defrule inicio
(declare (salience 100))
=>
(printout t "=== SISTEMA EXPERTO: ¿VUELAN LOS ANIMALES? ===" crlf)
(printout t "Usando lógica por defecto para razonamiento con incertidumbre" crlf crlf)
(assert (preguntar_animal))
)

(defrule preguntar_animal
?f <- (preguntar_animal)
=>
(printout t "¿De qué animal quieres saber si vuela? ")
(bind ?animal (read))
(assert (consultar ?animal))
(retract ?f)
)

; Caso 1: El animal ya está en la base de conocimiento
(defrule animal_conocido_ave
(declare (salience 10))
(consultar ?animal)
(ave ?animal)
=>
(assert (procesar_respuesta ?animal))
(printout t crlf "=== ANÁLISIS PARA " ?animal " ===" crlf)
(printout t ?animal " es un ave conocida en mi base de datos." crlf)
)

(defrule animal_conocido_mamifero
(declare (salience 10))
(consultar ?animal)
(mamifero ?animal)
=>
(assert (procesar_respuesta ?animal))
(printout t crlf "=== ANÁLISIS PARA " ?animal " ===" crlf)
(printout t ?animal " es un mamífero conocido en mi base de datos." crlf)
)

; Caso 2: El animal no está en la base de conocimiento
(defrule animal_desconocido
(declare (salience 5))
(consultar ?animal)
(not (ave ?animal))
(not (mamifero ?animal))
=>
(printout t crlf "=== ANÁLISIS PARA " ?animal " ===" crlf)
(printout t ?animal " no está en mi base de datos." crlf)
(printout t "¿Es " ?animal " un ave o un mamífero?" crlf)
(printout t "1 - Es un ave" crlf)
(printout t "2 - Es un mamífero" crlf)
(printout t "3 - No lo sé" crlf)
(printout t "Opción: ")
(bind ?opcion (read))
(if (= ?opcion 1) then
    (assert (ave ?animal))
    (printout t "Registrado como ave." crlf)
  else (if (= ?opcion 2) then
    (assert (mamifero ?animal))
    (printout t "Registrado como mamífero." crlf)
  else
    (assert (animal ?animal))
    (printout t "Registrado como animal de tipo desconocido." crlf)))
(assert (procesar_respuesta ?animal))
)

; Procesar la respuesta final
(defrule mostrar_resultado
(declare (salience -5))
?f <- (procesar_respuesta ?animal)
(vuela ?animal ?respuesta ?certeza)
=>
(printout t crlf "=== RESULTADO ===" crlf)
(if (eq ?respuesta si) then
    (printout t ?animal " SÍ VUELA")
  else
    (printout t ?animal " NO VUELA"))
    
(if (eq ?certeza seguro) then
    (printout t " (con certeza)" crlf)
  else
    (printout t " (por defecto)" crlf))
    
(retract ?f)
)

; Mostrar explicaciones
(defrule mostrar_explicaciones
(declare (salience -6))
(consultar ?animal)
(explicacion ?tipo ?animal ?explicacion)
=>
(printout t "Explicación: " ?explicacion crlf)
)

; Preguntar si quiere consultar otro animal
(defrule consultar_otro
(declare (salience -10))
(consultar ?animal)
=>
(printout t crlf "¿Quieres consultar otro animal? (s/n): ")
(bind ?respuesta (read))
(if (or (eq ?respuesta s) (eq ?respuesta S)) then
    (assert (preguntar_animal))
  else
    (printout t crlf "¡Gracias por usar el sistema!" crlf))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;; REGLAS DE DEMOSTRACIÓN ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

; Para demostración automática de algunos casos
(defrule demo_automatica
(declare (salience -20))
=>
(printout t crlf crlf "=== DEMOSTRACIÓN AUTOMÁTICA ===" crlf)
(printout t "Ejemplos de razonamiento:" crlf crlf)

; Mostrar algunos casos automáticamente
(printout t "CASOS CONOCIDOS:" crlf)
(assert (demo gorrion))
(assert (demo pinguino))
(assert (demo vaca))
)

(defrule procesar_demo
(declare (salience -21))
?f <- (demo ?animal)
(vuela ?animal ?respuesta ?certeza)
=>
(printout t "- " ?animal ": ")
(if (eq ?respuesta si) then
    (printout t "VUELA")
  else
    (printout t "NO VUELA"))
    
(if (eq ?certeza seguro) then
    (printout t " (seguro)" crlf)
  else
    (printout t " (por defecto)" crlf))
    
(retract ?f)
) 
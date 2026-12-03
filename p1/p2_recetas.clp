;; Archivo mejorado con reglas optimizadas para el sistema de recetas
;; Basado en el archivo original recetas.clp

(deftemplate receta
(slot nombre)   ; necesario
(slot introducido_por) ; necesario
(slot numero_personas)  ; necesario
(multislot ingredientes)   ; necesario
(slot dificultad (allowed-symbols alta media baja muy_baja))  ; necesario
(slot duracion)  ; necesario
(slot enlace)  ; necesario
(multislot tipo_plato (allowed-symbols entrante primer_plato plato_principal postre desayuno_merienda acompanamiento)) ; necesario
(slot coste)  ; opcional relevante
(slot tipo_copcion (allowed-symbols crudo cocido a_la_plancha frito al_horno al_vapor))   ; opcional
(multislot tipo_cocina)   ;opcional
(slot temporada)  ; opcional
;; Datos nutricionales calculados
(slot Calorias) ; calculado necesario
(slot Proteinas) ; calculado necesario
(slot Grasa) ; calculado necesario
(slot Carbohidratos) ; calculado necesario
(slot Fibra) ; calculado necesario
(slot Colesterol) ; calculado necesario
)

;; Plantilla para categorizar ingredientes
(deftemplate categoria_ingrediente
  (slot ingrediente)
  (slot categoria (allowed-symbols principal complementario condimento))
  (slot familia (allowed-symbols carne pescado verdura fruta cereal lacteo huevo legumbre fruto_seco especias))
)

;; DEFINICIÓN DE FUNCIONES AUXILIARES
;; Función auxiliar para verificar ingredientes por familia
(deffunction member-ingredientes-familia (?ings ?familia)
  (foreach ?ing ?ings
    (do-for-all-facts ((?c categoria_ingrediente)) 
                      (and (eq ?c:ingrediente ?ing) (eq ?c:familia ?familia))
      (return TRUE)
    )
  )
  (return FALSE)
)

;; Función auxiliar para verificar si algún elemento de la primera lista está en la segunda
(deffunction member-any (?lista1 ?lista2)
  (foreach ?e ?lista1
    (if (member$ ?e ?lista2) then (return TRUE))
  )
  (return FALSE)
)

;; Datos base para categorizar ingredientes
(deffacts categorias_ingredientes
  (categoria_ingrediente (ingrediente "pollo") (categoria principal) (familia carne))
  (categoria_ingrediente (ingrediente "ternera") (categoria principal) (familia carne))
  (categoria_ingrediente (ingrediente "cerdo") (categoria principal) (familia carne))
  (categoria_ingrediente (ingrediente "merluza") (categoria principal) (familia pescado))
  (categoria_ingrediente (ingrediente "atun") (categoria principal) (familia pescado))
  (categoria_ingrediente (ingrediente "salmon") (categoria principal) (familia pescado))
  (categoria_ingrediente (ingrediente "arroz") (categoria principal) (familia cereal))
  (categoria_ingrediente (ingrediente "pasta") (categoria principal) (familia cereal))
  (categoria_ingrediente (ingrediente "pan") (categoria complementario) (familia cereal))
  (categoria_ingrediente (ingrediente "harina") (categoria complementario) (familia cereal))
  (categoria_ingrediente (ingrediente "tomate") (categoria complementario) (familia verdura))
  (categoria_ingrediente (ingrediente "lechuga") (categoria complementario) (familia verdura))
  (categoria_ingrediente (ingrediente "cebolla") (categoria complementario) (familia verdura))
  (categoria_ingrediente (ingrediente "ajo") (categoria condimento) (familia verdura))
  (categoria_ingrediente (ingrediente "azucar") (categoria condimento) (familia cereal))
  (categoria_ingrediente (ingrediente "sal") (categoria condimento) (familia especias))
  (categoria_ingrediente (ingrediente "pimienta") (categoria condimento) (familia especias))
  (categoria_ingrediente (ingrediente "leche") (categoria complementario) (familia lacteo))
  (categoria_ingrediente (ingrediente "queso") (categoria complementario) (familia lacteo))
  (categoria_ingrediente (ingrediente "mantequilla") (categoria complementario) (familia lacteo))
  (categoria_ingrediente (ingrediente "huevo") (categoria complementario) (familia huevo))
  (categoria_ingrediente (ingrediente "lentejas") (categoria principal) (familia legumbre))
  (categoria_ingrediente (ingrediente "garbanzos") (categoria principal) (familia legumbre))
  (categoria_ingrediente (ingrediente "nueces") (categoria complementario) (familia fruto_seco))
  (categoria_ingrediente (ingrediente "almendras") (categoria complementario) (familia fruto_seco))
)

(defrule carga_recetas
(declare (salience 1000))
=>
(load-facts "recetas.txt")
)

(defrule guarda_recetas
(declare (salience -1000))
=>
(save-facts "recetas_saved.txt")
)

;;; MEJORA 1: IDENTIFICACIÓN DE INGREDIENTES RELEVANTES
;;; Consideramos como relevantes:
;;; 1. Ingredientes principales según su categoría
;;; 2. Ingredientes que aparecen en el nombre de la receta
;;; 3. Ingredientes distintivos por su rareza

(defrule identificar-ingrediente-principal
  (receta (nombre ?r) (ingredientes $? ?ing $?))
  (categoria_ingrediente (ingrediente ?ing) (categoria principal))
=>
  (assert (propiedad_receta ingrediente_relevante ?r ?ing))
  (assert (propiedad_receta relevancia ?r ?ing "principal"))
)

(defrule identificar-ingrediente-en-nombre
  (receta (nombre ?n) (ingredientes $? ?ing $?))
  (test (str-index (lowcase ?ing) (lowcase ?n)))
=>
  (assert (propiedad_receta ingrediente_relevante ?n ?ing))
  (assert (propiedad_receta relevancia ?n ?ing "nombre"))
)

(defrule identificar-ingrediente-condimento-distintivo
  (receta (nombre ?r) (ingredientes $? ?ing $?))
  (categoria_ingrediente (ingrediente ?ing) (categoria condimento) (familia especias))
  (test (not (member$ ?ing (create$ "sal" "pimienta"))))
=>
  (assert (propiedad_receta ingrediente_relevante ?r ?ing))
  (assert (propiedad_receta relevancia ?r ?ing "distintivo"))
)

;;; MEJORA 2: ASIGNACIÓN DE TIPO DE PLATO
;;; Mejorada para modificar directamente la receta original
;;; y considerar combinaciones más complejas de ingredientes

(defrule asignar-tipo-plato-principal-carne
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing $?) (tipo_plato $?tp))
  (categoria_ingrediente (ingrediente ?ing) (categoria principal) (familia carne))
  (test (not (member$ plato_principal ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp plato_principal)))
)

(defrule asignar-tipo-plato-principal-pescado
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing $?) (tipo_plato $?tp))
  (categoria_ingrediente (ingrediente ?ing) (categoria principal) (familia pescado))
  (test (not (member$ plato_principal ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp plato_principal)))
)

(defrule asignar-tipo-plato-principal-legumbres
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing $?) (tipo_plato $?tp))
  (categoria_ingrediente (ingrediente ?ing) (categoria principal) (familia legumbre))
  (test (not (member$ plato_principal ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp plato_principal)))
)

(defrule asignar-tipo-entrante-ensalada
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing1 $? ?ing2 $?) (tipo_plato $?tp))
  (test (or (eq ?ing1 "lechuga") (eq ?ing1 "tomate")))
  (test (or (eq ?ing2 "lechuga") (eq ?ing2 "tomate")))
  (test (not (member$ entrante ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp entrante)))
)

(defrule asignar-tipo-postre
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing1 $? ?ing2 $? ?ing3 $?) (tipo_plato $?tp))
  (test (or (member$ ?ing1 (create$ "azucar" "chocolate" "harina")) 
            (member$ ?ing2 (create$ "azucar" "chocolate" "harina"))
            (member$ ?ing3 (create$ "azucar" "chocolate" "harina"))))
  (test (not (member$ "carne" (create$ ?ing1 ?ing2 ?ing3))))
  (test (not (member$ "pescado" (create$ ?ing1 ?ing2 ?ing3))))
  (test (not (member$ postre ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp postre)))
)

(defrule asignar-tipo-acompanamiento
  ?r <- (receta (nombre ?n) (ingredientes $? ?ing $?) (tipo_plato $?tp))
  (test (or (eq ?ing "patatas") (eq ?ing "pure") (eq ?ing "arroz_blanco")))
  (test (not (member$ acompanamiento ?tp)))
=>
  (modify ?r (tipo_plato (create$ ?tp acompanamiento)))
)

;;; MEJORA 3: CLASIFICACIONES DIETÉTICAS
;;; Reglas más completas y precisas

;; Mejorada para considerar más ingredientes de origen animal
(defrule es_vegetariana
  (receta (nombre ?r) (ingredientes $?ings))
  (test (not (member-ingredientes-familia ?ings carne)))
  (test (not (member-ingredientes-familia ?ings pescado)))
=>
  (assert (propiedad_receta es_vegetariana ?r))
)

;; Mejorada para considerar todos los productos de origen animal
(defrule es_vegana
  (propiedad_receta es_vegetariana ?r)
  (receta (nombre ?r) (ingredientes $?ings))
  (test (not (member-ingredientes-familia ?ings lacteo)))
  (test (not (member-ingredientes-familia ?ings huevo)))
=>
  (assert (propiedad_receta es_vegana ?r))
)

;; Lista exhaustiva de ingredientes con gluten
(defrule es_sin_gluten
  (receta (nombre ?r) (ingredientes $?ings))
  (test (not (member-any ?ings (create$ "harina_trigo" "harina" "pan" "pasta" "cebada" "avena" "trigo" "sémola" "bulgur" "couscous"))))
=>
  (assert (propiedad_receta es_sin_gluten ?r))
)

;; Lista completa de ingredientes picantes
(defrule es_picante
  (receta (nombre ?r) (ingredientes $? ?ing $?))
  (test (member$ ?ing (create$ "picante" "pimienta_cayena" "chile" "aji" "pimenton_picante" "aji_picante" "chiles_chipotles" "chiles_poblanos" "chiles_jalapeños" "guindilla" "tabasco")))
=>
  (assert (propiedad_receta es_picante ?r))
)

;; Lista exhaustiva de lácteos
(defrule es_sin_lactosa
  (receta (nombre ?r) (ingredientes $?ings))
  (test (not (member-any ?ings (create$ "leche" "mantequilla" "nata" "leche_condensada" "queso" "yogur" "crema" "requesón" "cuajada" "kefir" "helado" "chocolate_con_leche"))))
=>
  (assert (propiedad_receta es_sin_lactosa ?r))
)

;; Criterios ampliados para dieta
(defrule es_de_dieta
  (receta (nombre ?r) (ingredientes $?ings))
  (test (not (member-any ?ings (create$ "azucar" "mantequilla" "nata" "harina_refinada" "chocolate_con_leche" "dulce_de_leche" "manteca" "reposteria" "bolleria" "helado" "crema"))))
  (receta (nombre ?r) (Calorias ?c&:(< ?c 400)))
  (receta (nombre ?r) (Grasa ?g&:(< ?g 10)))
=>
  (assert (propiedad_receta es_de_dieta ?r))
)

;; MEJORA 4: NUEVAS CLASIFICACIONES BASADAS EN VALORES NUTRICIONALES
;; Con manejo de valores nil y números con unidades

(defrule es_alta_proteina
  (receta (nombre ?r) (Proteinas ?p&~nil))
  (test (numberp ?p))
  (test (> ?p 15))
=>
  (assert (propiedad_receta alta_proteina ?r))
)

(defrule es_baja_grasa
  (receta (nombre ?r) (Grasa ?g&~nil))
  (test (numberp ?g))
  (test (< ?g 5))
=>
  (assert (propiedad_receta baja_grasa ?r))
)

;; Función para extraer valor numérico de una cadena con unidades
(deffunction extraer_numero (?valor)
  (if (numberp ?valor) then
    (return ?valor)
  else
    (bind ?numero (sub-string 1 (- (str-length ?valor) 2) ?valor))
    (return (string-to-field ?numero))
  )
)

(defrule es_bajo_colesterol
  (receta (nombre ?r) (Colesterol ?c&~nil))
  (test (or (numberp ?c) (and (stringp ?c) (> (str-length ?c) 2))))
  (test (< (extraer_numero ?c) 20))
=>
  (assert (propiedad_receta bajo_colesterol ?r))
)

(defrule es_alta_fibra
  (receta (nombre ?r) (Fibra ?f&~nil))
  (test (numberp ?f))
  (test (> ?f 5))
=>
  (assert (propiedad_receta alta_fibra ?r))
)

;; MEJORA 5: RECOMENDACIONES BASADAS EN TEMPORADA

(defrule recomendar_temporada_verano
  (receta (nombre ?r) (temporada "verano"))
=>
  (assert (recomendacion ?r "Ideal para días calurosos"))
)

(defrule recomendar_temporada_invierno
  (receta (nombre ?r) (temporada "invierno"))
=>
  (assert (recomendacion ?r "Perfecta para días fríos"))
) 
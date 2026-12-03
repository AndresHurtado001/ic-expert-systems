;;;
;;;S.E. BÁSICO PARA RECOMENDAR RECETAS - Versión 6.0
;;;Autor : Andrés Hurtado Morón (Versión original)
;;;         Modificado para la práctica

(deftemplate receta
(slot nombre) 
(slot introducido_por) 
(slot numero_personas)  
(multislot ingredientes)   
(slot dificultad (allowed-symbols alta media baja muy_baja)) 
(slot duracion)  
(slot enlace)  
(multislot tipo_plato (allowed-symbols entrante primer_plato plato_principal postre desayuno_merienda acompanamiento))
(slot coste)  
(slot tipo_copcion (allowed-symbols crudo cocido a_la_plancha frito al_horno al_vapor))  
(multislot tipo_cocina)  
(slot temporada)

;;;; Estos slot se calculan, se haria mediante un algoritmo que no vamos a implementar para este prototipo
(slot Calorias) ; calculado necesario
(slot Proteinas) ; calculado necesario
(slot Grasa) ; calculado necesario
(slot Carbohidratos) ; calculado necesario
(slot Fibra) ; calculado necesario
(slot Colesterol) ; calculado necesario
)

(deftemplate propiedad_receta
  (slot propiedad)
  (slot receta)
  (slot valor (default "true"))
)

;;; Declaraciones anticipadas de funciones
(deffunction MAIN::mostrar-resultados (?recetas ?contador ?contexto))
(deffunction MAIN::buscar-recetas-vegetarianas (?contexto))
(deffunction MAIN::buscar-recetas-veganas (?contexto))
(deffunction MAIN::buscar-recetas-sin-gluten (?contexto))
(deffunction MAIN::buscar-recetas-sin-lactosa (?contexto))
(deffunction MAIN::buscar-recetas-normales (?contexto))
(deffunction MAIN::iniciar-recomendacion ())
(deffunction MAIN::temporada-descartable (?temporada_receta ?temporada_busqueda))
(deffunction MAIN::ingrediente-descartable (?ingredientes_receta ?ingrediente_buscado))
(deffunction MAIN::contiene-ingrediente-tipo (?ingredientes ?tipo))
(deffunction MAIN::tipo-plato-descartable (?tipo_receta ?tipo_busqueda))
(deffunction MAIN::dificultad-descartable (?dificultad_receta ?dificultad_busqueda))
(deffunction MAIN::generar-justificacion (?receta ?contexto))

;;; Template para mantener el contexto de la búsqueda
(deftemplate contexto-busqueda
  (slot dieta)
  (slot temporada)
  (slot dificultad)
  (slot tipo_plato)
  (slot ingrediente_principal)
)

;;; Cargamos el fichero de datos y lo guardamos.
(defrule carga_recetas
(declare (salience 1000))
=>
(printout t "Cargando recetas desde recetas.txt..." crlf)
(load-facts "recetas.txt")
(printout t "Recetas cargadas. Total de recetas: " (length$ (find-all-facts ((?r receta)) TRUE)) crlf)
(iniciar-recomendacion)
)

(defrule guarda_recetas
(declare (salience -1000))
=>
(printout t "Guardando recetas en recetas_saved.txt..." crlf)
(save-facts "recetas_saved.txt")
(printout t "Recetas guardadas." crlf)
)

;;; Función de pregunta interactiva
(deffunction question (?texto)
    (printout t ?texto)
    (bind ?respuesta (read))
    (return ?respuesta)
) 


(deffunction MAIN::presentar-receta (?r ?contexto)
   (bind ?nombre (fact-slot-value ?r nombre))
   (bind ?ingredientes (fact-slot-value ?r ingredientes))
   (bind ?enlace (fact-slot-value ?r enlace))
   (bind ?dificultad (fact-slot-value ?r dificultad))
   (bind ?tipo_plato (fact-slot-value ?r tipo_plato))
   (bind ?temporada (fact-slot-value ?r temporada))
   
   (printout t "==================================================" crlf)
   (printout t "Receta: " ?nombre crlf)
   (printout t "==================================================" crlf)
   (printout t "Tipo de plato: " ?tipo_plato crlf)
   (printout t "Dificultad: " ?dificultad crlf)
   (printout t "Temporada: " ?temporada crlf)
   (printout t "Ingredientes: " (implode$ ?ingredientes) crlf)
   (printout t "Enlace: " ?enlace crlf)
   
   ;; Añadir justificación
   (bind ?justificacion (generar-justificacion ?r ?contexto))
   (printout t "Justificación: " ?justificacion crlf crlf)
)

;;; Función para generar justificación de selección de receta
(deffunction MAIN::generar-justificacion (?receta ?contexto)
   (bind ?justificacion "Esta receta ha sido seleccionada porque ")
   (bind ?razones (create$))
   
   ;; Obtener datos del contexto
   (bind ?dieta (fact-slot-value ?contexto dieta))
   (bind ?tipo_plato_buscado (fact-slot-value ?contexto tipo_plato))
   (bind ?temporada_buscada (fact-slot-value ?contexto temporada))
   (bind ?dificultad_buscada (fact-slot-value ?contexto dificultad))
   (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
   
   ;; Obtener datos de la receta
   (bind ?tipo_plato_receta (fact-slot-value ?receta tipo_plato))
   (bind ?temporada_receta (fact-slot-value ?receta temporada))
   (bind ?dificultad_receta (fact-slot-value ?receta dificultad))
   (bind ?ingredientes_receta (fact-slot-value ?receta ingredientes))
   
   ;; Razón dieta
   (if (eq ?dieta "vegano") then
      (bind ?razones (create$ ?razones "es compatible con una dieta vegana"))
   else (if (eq ?dieta "vegetariano") then
      (bind ?razones (create$ ?razones "es compatible con una dieta vegetariana"))
   else (if (eq ?dieta "sin_gluten") then
      (bind ?razones (create$ ?razones "no contiene gluten"))
   else (if (eq ?dieta "sin_lactosa") then
      (bind ?razones (create$ ?razones "no contiene lactosa"))
   ))))
   
   ;; Razón tipo de plato
   (if (and (neq ?tipo_plato_buscado "todos") (neq ?tipo_plato_buscado todos)) then
      (if (not (tipo-plato-descartable ?tipo_plato_receta ?tipo_plato_buscado)) then
         (bind ?razones (create$ ?razones (str-cat "es un " ?tipo_plato_buscado)))
      )
   )
   
   ;; Razón temporada
   (if (and (neq ?temporada_buscada "todos") (neq ?temporada_buscada todos)) then
      (if (eq ?temporada_receta ?temporada_buscada) then
         (bind ?razones (create$ ?razones (str-cat "es ideal para " ?temporada_buscada)))
      )
   )
   
   ;; Razón dificultad
   (if (and (neq ?dificultad_buscada "todos") (neq ?dificultad_buscada todos)) then
      (if (not (dificultad-descartable ?dificultad_receta ?dificultad_buscada)) then
         (if (or (eq ?dificultad_buscada "baja") (eq ?dificultad_buscada "muy_baja")) then
            (bind ?razones (create$ ?razones "es fácil de preparar"))
         else
            (bind ?razones (create$ ?razones "tiene una elaboración más compleja como buscabas"))
         )
      )
   )
   
   ;; Razón ingrediente principal
   (if (and (neq ?ing_principal "todos") (neq ?ing_principal todos)) then
      (if (not (ingrediente-descartable ?ingredientes_receta ?ing_principal)) then
         (if (eq ?ing_principal "carne") then
            (bind ?razones (create$ ?razones "contiene carne como ingrediente principal"))
         else (if (eq ?ing_principal "pescado") then
            (bind ?razones (create$ ?razones "contiene pescado como ingrediente principal"))
         else (if (or (eq ?ing_principal "vegetal") (eq ?ing_principal "verduras") (eq ?ing_principal "vegetales")) then
            (bind ?razones (create$ ?razones "contiene verduras como ingrediente principal"))
         else
            (bind ?razones (create$ ?razones (str-cat "contiene " ?ing_principal " como solicitaste")))
         )))
      )
   )
   
   ;; Construir justificación final
   (if (= (length$ ?razones) 0) then
      (return "cumple con tus preferencias generales.")
   else
      (bind ?justificacion_final ?justificacion)
      (bind ?i 1)
      (while (<= ?i (length$ ?razones))
         (if (= ?i 1) then
            (bind ?justificacion_final (str-cat ?justificacion_final (nth$ ?i ?razones)))
         else (if (= ?i (length$ ?razones)) then
            (bind ?justificacion_final (str-cat ?justificacion_final " y " (nth$ ?i ?razones)))
         else
            (bind ?justificacion_final (str-cat ?justificacion_final ", " (nth$ ?i ?razones)))
         ))
         (bind ?i (+ ?i 1))
      )
      (return (str-cat ?justificacion_final "."))
   )
) 

;;; Función para verificar si una temporada es descartable
(deffunction MAIN::temporada-descartable (?temporada_receta ?temporada_busqueda)
    ;; Si la búsqueda es "todos" o "cualquiera", NUNCA descartamos
    (if (or (eq ?temporada_busqueda todos) 
            (eq ?temporada_busqueda "todos") 
            (eq ?temporada_busqueda cualquiera) 
            (eq ?temporada_busqueda "cualquiera")) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Si la receta no tiene temporada definida, aceptar
    (if (eq ?temporada_receta nil) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Normalizar valores para comparación
    (bind ?temporada_busqueda_lower (lowcase ?temporada_busqueda))
    (bind ?temporada_receta_lower (lowcase ?temporada_receta))
    
    ;; Manejar términos alternativos para las temporadas
    ;; Primavera
    (if (or (eq ?temporada_busqueda_lower "primavera") (eq ?temporada_busqueda_lower "spring")) then
        (bind ?temporada_busqueda_lower "primavera")
    )
    (if (or (eq ?temporada_receta_lower "primavera") (eq ?temporada_receta_lower "spring")) then
        (bind ?temporada_receta_lower "primavera")
    )
    
    ;; Verano
    (if (or (eq ?temporada_busqueda_lower "verano") (eq ?temporada_busqueda_lower "estío") (eq ?temporada_busqueda_lower "summer")) then
        (bind ?temporada_busqueda_lower "verano")
    )
    (if (or (eq ?temporada_receta_lower "verano") (eq ?temporada_receta_lower "estío") (eq ?temporada_receta_lower "summer")) then
        (bind ?temporada_receta_lower "verano")
    )
    
    ;; Otoño
    (if (or (eq ?temporada_busqueda_lower "otoño") (eq ?temporada_busqueda_lower "autumn") (eq ?temporada_busqueda_lower "fall")) then
        (bind ?temporada_busqueda_lower "otoño")
    )
    (if (or (eq ?temporada_receta_lower "otoño") (eq ?temporada_receta_lower "autumn") (eq ?temporada_receta_lower "fall")) then
        (bind ?temporada_receta_lower "otoño")
    )
    
    ;; Invierno
    (if (or (eq ?temporada_busqueda_lower "invierno") (eq ?temporada_busqueda_lower "winter")) then
        (bind ?temporada_busqueda_lower "invierno")
    )
    (if (or (eq ?temporada_receta_lower "invierno") (eq ?temporada_receta_lower "winter")) then
        (bind ?temporada_receta_lower "invierno")
    )
    
    ;; Comparación directa de valores normalizados
    (if (eq ?temporada_receta_lower ?temporada_busqueda_lower) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Si llegamos aquí, la temporada no coincide
    (return TRUE)  ;; Descartar
)

;;; Función para verificar si una dificultad es descartable
(deffunction MAIN::dificultad-descartable (?dificultad_receta ?dificultad_busqueda)
    ;; Si la búsqueda es "todas" o "cualquiera", NUNCA descartamos
    (if (or (eq ?dificultad_busqueda todas) 
            (eq ?dificultad_busqueda "todas") 
            (eq ?dificultad_busqueda todos) 
            (eq ?dificultad_busqueda "todos")
            (eq ?dificultad_busqueda cualquiera) 
            (eq ?dificultad_busqueda "cualquiera")) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Si la receta no tiene dificultad definida, aceptar
    (if (eq ?dificultad_receta nil) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Normalizar valores para comparación
    (bind ?dificultad_busqueda_lower (lowcase ?dificultad_busqueda))
    (bind ?dificultad_receta_lower (lowcase ?dificultad_receta))
    
    ;; Mapeo de términos de fácil
    (if (or (eq ?dificultad_busqueda_lower "facil") 
            (eq ?dificultad_busqueda_lower "fácil")
            (eq ?dificultad_busqueda_lower "sencilla")
            (eq ?dificultad_busqueda_lower "simple")
            (eq ?dificultad_busqueda_lower "muy_baja")
            (eq ?dificultad_busqueda_lower "muy baja")
            (eq ?dificultad_busqueda_lower "baja")) then
        (bind ?dificultad_busqueda_lower "facil")
    )
    
    ;; Mapeo de términos de elaborada
    (if (or (eq ?dificultad_busqueda_lower "elaborada") 
            (eq ?dificultad_busqueda_lower "compleja")
            (eq ?dificultad_busqueda_lower "difícil")
            (eq ?dificultad_busqueda_lower "dificil")
            (eq ?dificultad_busqueda_lower "alta")
            (eq ?dificultad_busqueda_lower "media")) then
        (bind ?dificultad_busqueda_lower "elaborada")
    )
    
    ;; Normalizar valores de receta
    (if (or (eq ?dificultad_receta_lower "muy_baja") 
            (eq ?dificultad_receta_lower "muy baja")
            (eq ?dificultad_receta_lower "baja")) then
        (bind ?dificultad_receta_lower "facil")
    )
    (if (or (eq ?dificultad_receta_lower "media")
            (eq ?dificultad_receta_lower "alta")
            (eq ?dificultad_receta_lower "muy_alta")
            (eq ?dificultad_receta_lower "muy alta")) then
        (bind ?dificultad_receta_lower "elaborada")
    )
    
    ;; Comparación específica para "fácil"
    (if (eq ?dificultad_busqueda_lower "facil") then
        (if (eq ?dificultad_receta_lower "facil") then
            (return FALSE)  ;; No descartar
        )
    )
    
    ;; Comparación específica para "elaborada"
    (if (eq ?dificultad_busqueda_lower "elaborada") then
        (if (eq ?dificultad_receta_lower "elaborada") then
            (return FALSE)  ;; No descartar
        )
    )
    
    ;; Si llegamos aquí, la dificultad no coincide
    (return TRUE)  ;; Descartar
)

;;; Función para verificar si un tipo de plato es descartable
(deffunction MAIN::tipo-plato-descartable (?tipo_receta ?tipo_busqueda)
    ;; Normalizar variables para comparación
    (bind ?tipo_busqueda_norm (lowcase ?tipo_busqueda))
    
    ;; Si la búsqueda es "todos" o "cualquiera", NUNCA descartamos
    (if (or (eq ?tipo_busqueda_norm todos) 
            (eq ?tipo_busqueda_norm "todos") 
            (eq ?tipo_busqueda_norm cualquiera) 
            (eq ?tipo_busqueda_norm "cualquiera")) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Si la receta no tiene tipo definido, aceptar
    (if (eq ?tipo_receta nil) then
        (return FALSE)  ;; No descartar
    )
    
    ;; Manejar el caso cuando tipo_receta es una lista (multislot)
    (bind ?encontrado FALSE)
    
    ;; Comprobar si es multislot
    (if (and (not (eq ?tipo_receta nil)) (> (length$ ?tipo_receta) 0)) then
        ;; Normalizar "plato_principal" y similares para búsqueda
        (if (or (eq ?tipo_busqueda_norm "principal") 
                (eq ?tipo_busqueda_norm "plato principal") 
                (eq ?tipo_busqueda_norm "plato_principal") 
                (eq ?tipo_busqueda_norm "segundo") 
                (eq ?tipo_busqueda_norm "segundo plato")) then
            (bind ?tipo_busqueda_norm "plato_principal")
        )
        
        ;; Normalizar "entrante" y similares para búsqueda
        (if (or (eq ?tipo_busqueda_norm "entrante") 
                (eq ?tipo_busqueda_norm "primer plato") 
                (eq ?tipo_busqueda_norm "primero") 
                (eq ?tipo_busqueda_norm "aperitivo")) then
            (bind ?tipo_busqueda_norm "entrante")
        )
        
        ;; Normalizar "postre" y similares para búsqueda
        (if (or (eq ?tipo_busqueda_norm "postre") 
                (eq ?tipo_busqueda_norm "dulce") 
                (eq ?tipo_busqueda_norm "dessert")) then
            (bind ?tipo_busqueda_norm "postre")
        )
        
        ;; Recorrer la lista de tipos de plato
        (foreach ?tipo ?tipo_receta
            (bind ?tipo_norm (lowcase ?tipo))
            
            ;; Normalizar valores para el tipo actual
            ;; Plato principal
            (if (or (eq ?tipo_norm "principal") 
                    (eq ?tipo_norm "plato principal") 
                    (eq ?tipo_norm "plato_principal") 
                    (eq ?tipo_norm "segundo") 
                    (eq ?tipo_norm "segundo plato")) then
                (bind ?tipo_norm "plato_principal")
            )
            
            ;; Entrante
            (if (or (eq ?tipo_norm "entrante") 
                    (eq ?tipo_norm "primer plato") 
                    (eq ?tipo_norm "primero") 
                    (eq ?tipo_norm "aperitivo")) then
                (bind ?tipo_norm "entrante")
            )
            
            ;; Postre
            (if (or (eq ?tipo_norm "postre") 
                    (eq ?tipo_norm "dulce") 
                    (eq ?tipo_norm "dessert")) then
                (bind ?tipo_norm "postre")
            )
            
            (if (eq ?tipo_norm ?tipo_busqueda_norm) then
                (bind ?encontrado TRUE)
                (break)
            )
        )
        
        (if ?encontrado then
            (return FALSE)  ;; No descartar
        )
    else
        ;; Caso de un solo tipo (no lista)
        (bind ?tipo_receta_norm (lowcase ?tipo_receta))
        
        ;; Normalizar "plato_principal" y similares
        (if (or (eq ?tipo_receta_norm "principal") 
                (eq ?tipo_receta_norm "plato principal") 
                (eq ?tipo_receta_norm "plato_principal") 
                (eq ?tipo_receta_norm "segundo") 
                (eq ?tipo_receta_norm "segundo plato")) then
            (bind ?tipo_receta_norm "plato_principal")
        )
        
        ;; Normalizar "entrante" y similares
        (if (or (eq ?tipo_receta_norm "entrante") 
                (eq ?tipo_receta_norm "primer plato") 
                (eq ?tipo_receta_norm "primero") 
                (eq ?tipo_receta_norm "aperitivo")) then
            (bind ?tipo_receta_norm "entrante")
        )
        
        ;; Normalizar "postre" y similares
        (if (or (eq ?tipo_receta_norm "postre") 
                (eq ?tipo_receta_norm "dulce") 
                (eq ?tipo_receta_norm "dessert")) then
            (bind ?tipo_receta_norm "postre")
        )
        
        ;; Normalizar búsqueda si no se hizo antes
        (if (or (eq ?tipo_busqueda_norm "principal") 
                (eq ?tipo_busqueda_norm "plato principal") 
                (eq ?tipo_busqueda_norm "plato_principal") 
                (eq ?tipo_busqueda_norm "segundo") 
                (eq ?tipo_busqueda_norm "segundo plato")) then
            (bind ?tipo_busqueda_norm "plato_principal")
        )
        
        (if (or (eq ?tipo_busqueda_norm "entrante") 
                (eq ?tipo_busqueda_norm "primer plato") 
                (eq ?tipo_busqueda_norm "primero") 
                (eq ?tipo_busqueda_norm "aperitivo")) then
            (bind ?tipo_busqueda_norm "entrante")
        )
        
        (if (or (eq ?tipo_busqueda_norm "postre") 
                (eq ?tipo_busqueda_norm "dulce") 
                (eq ?tipo_busqueda_norm "dessert")) then
            (bind ?tipo_busqueda_norm "postre")
        )
        
        ;; Comparación directa después de la normalización
        (if (eq ?tipo_receta_norm ?tipo_busqueda_norm) then
            (return FALSE)  ;; No descartar
        )
    )
    
    ;; Si llegamos aquí, el tipo no coincide
    (return TRUE)  ;; Descartar
)

;;; Función para verificar si un ingrediente es descartable
(deffunction MAIN::ingrediente-descartable (?ingredientes_receta ?ingrediente_buscado)
    ;; Si el ingrediente buscado es "cualquiera" o "todos", no descartamos
    (if (or (eq (lowcase ?ingrediente_buscado) "cualquiera") 
            (eq (lowcase ?ingrediente_buscado) "todos")) then
        (return FALSE)
    )
    
    ;; Si la receta no tiene ingredientes, descartamos
    (if (or (eq ?ingredientes_receta nil) (= (length$ ?ingredientes_receta) 0)) then
        (return TRUE)
    )
    
    ;; Comprobar para tipos especiales de ingredientes (carne, pescado, vegetal)
    (if (eq (lowcase ?ingrediente_buscado) "carne") then
        (if (contiene-ingrediente-tipo ?ingredientes_receta "carne") then
            (return FALSE)
        else
            (return TRUE)
        )
    )
    
    (if (eq (lowcase ?ingrediente_buscado) "pescado") then
        (if (contiene-ingrediente-tipo ?ingredientes_receta "pescado") then
            (return FALSE)
        else
            (return TRUE)
        )
    )
    
    (if (or (eq (lowcase ?ingrediente_buscado) "vegetal") 
            (eq (lowcase ?ingrediente_buscado) "verduras") 
            (eq (lowcase ?ingrediente_buscado) "vegetales")) then
        (if (contiene-ingrediente-tipo ?ingredientes_receta "vegetal") then
            (return FALSE)
        else
            (return TRUE)
        )
    )
    
    ;; Comprobar para ingredientes específicos
    (foreach ?ing ?ingredientes_receta
        (bind ?ing_lower (lowcase ?ing))
        (bind ?buscado_lower (lowcase ?ingrediente_buscado))
        
        ;; Comprobar coincidencia exacta o parcial
        (if (or (eq ?ing_lower ?buscado_lower)
                (str-index ?buscado_lower ?ing_lower)
                (str-index ?ing_lower ?buscado_lower)) then
            (return FALSE)
        )
    )
    
    ;; Si llegamos aquí, no se encontró el ingrediente
    (return TRUE)
)

;;; Función para verificar si una receta contiene un tipo específico de ingrediente
(deffunction MAIN::contiene-ingrediente-tipo (?ingredientes ?tipo)
    ;; Definir listas de ingredientes por tipo
    (bind ?carnes (create$ "pollo" "ternera" "cerdo" "cordero" "vaca" "res" "carne" "carne_picada" 
                          "pechuga" "filete" "lomo" "bacon" "beicon" "jamón" "chorizo" "salchicha" 
                          "carne_picada_ternera" "pechugas_pollo" "pavo" "conejo" "morcilla" "panceta"
                          "butifarra" "hamburguesa" "albóndiga" "albondigas" "costilla" "pork"
                          "beef" "chicken" "turkey" "lamb" "conejo" "carne_de_conejo"))
                          
    (bind ?pescados (create$ "merluza" "bacalao" "atún" "atun" "salmón" "salmon" "dorada" "lubina" 
                            "calamares" "calamar" "gambas" "gamba" "pulpo" "rape" "mejillones" "mejillon"
                            "boquerones" "sardinas" "anchoas" "langostinos" "cigalas" "almejas" "trucha"
                            "pescado" "marisco" "navajas" "berberechos" "fish" "seafood" "tuna" 
                            "salmon_ahumado"))
                            
    (bind ?vegetales (create$ "tomate" "lechuga" "cebolla" "zanahoria" "patata" "calabacín" "calabacin" 
                             "pimiento" "berenjena" "espinacas" "espinaca" "acelgas" "judías" "judias" 
                             "lentejas" "garbanzos" "guisantes" "champiñones" "champinones" "setas"
                             "alcachofas" "coliflor" "brócoli" "brocoli" "calabaza" "pepino" "ajo" "ajos"
                             "coles" "col" "nabo" "berza" "puerro" "maíz" "maiz" "remolacha" "papa"
                             "aguacate" "palta" "albahaca" "perejil" "cilantro" "coriandro" "cebollino"
                             "tomato" "lettuce" "onion" "carrot" "potato" "zucchini" "pepper" "eggplant"
                             "spinach" "beans" "lentils" "chickpeas" "peas" "mushrooms" "artichokes"
                             "cauliflower" "broccoli" "cucumber" "garlic" "cabbage" "leek" "corn"))
    
    ;; Si no hay ingredientes, no contiene nada
    (if (or (eq ?ingredientes nil) (= (length$ ?ingredientes) 0)) then
        (return FALSE)
    )
    
    ;; Verificar por tipo
    (if (eq (lowcase ?tipo) "carne") then
        (foreach ?ing ?ingredientes
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?carne ?carnes
                (if (or (eq ?ing_lower (lowcase ?carne))
                        (str-index (lowcase ?carne) ?ing_lower)
                        (str-index ?ing_lower (lowcase ?carne))) then
                    (return TRUE)
                )
            )
        )
    )
    
    (if (eq (lowcase ?tipo) "pescado") then
        (foreach ?ing ?ingredientes
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?pescado ?pescados
                (if (or (eq ?ing_lower (lowcase ?pescado))
                        (str-index (lowcase ?pescado) ?ing_lower)
                        (str-index ?ing_lower (lowcase ?pescado))) then
                    (return TRUE)
                )
            )
        )
    )
    
    (if (eq (lowcase ?tipo) "vegetal") then
        (foreach ?ing ?ingredientes
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?vegetal ?vegetales
                (if (or (eq ?ing_lower (lowcase ?vegetal))
                        (str-index (lowcase ?vegetal) ?ing_lower)
                        (str-index ?ing_lower (lowcase ?vegetal))) then
                    (return TRUE)
                )
            )
        )
    )
    
    (return FALSE)
)

;;; Función para iniciar el sistema de recomendación
(deffunction MAIN::iniciar-recomendacion ()
    (printout t crlf "==================================================" crlf)
    (printout t "  Asistente de Recetas Personalizado  " crlf)
    (printout t "==================================================" crlf crlf)
    
    ;; Primero preguntar sobre restricciones alimentarias
    (bind ?dieta "normal")
    (bind ?respuesta_dieta (question "¿Tienes alguna restricción alimentaria? (vegano/vegetariano/sin_gluten/sin_lactosa/no): "))
    
    ;; Normalizar respuesta de dieta para capturar variaciones
    (bind ?respuesta_dieta_lower (lowcase ?respuesta_dieta))
    
    ;; Comprobaciones más explícitas para cada tipo de dieta
    ;; sin_gluten
    (if (or (eq ?respuesta_dieta_lower "sin_gluten") 
            (eq ?respuesta_dieta_lower "sin gluten") 
            (str-index "sin gluten" ?respuesta_dieta_lower) 
            (str-index "sin_gluten" ?respuesta_dieta_lower)
            (str-index "gluten free" ?respuesta_dieta_lower)) then
     
        (bind ?dieta "sin_gluten")
    
    ;; sin_lactosa    
    else (if (or (eq ?respuesta_dieta_lower "sin_lactosa") 
            (eq ?respuesta_dieta_lower "sin lactosa") 
            (str-index "sin lactosa" ?respuesta_dieta_lower) 
            (str-index "sin_lactosa" ?respuesta_dieta_lower)) then
        (bind ?dieta "sin_lactosa")
    
    ;; vegano
    else (if (or (eq ?respuesta_dieta_lower "vegano") 
                (str-index "vegano" ?respuesta_dieta_lower)
                (eq ?respuesta_dieta_lower "vegan")
                (str-index "vegan" ?respuesta_dieta_lower)) then
        (bind ?dieta "vegano")
        
    
    ;; vegetariano
    else (if (or (eq ?respuesta_dieta_lower "vegetariano") 
                (str-index "vegetariano" ?respuesta_dieta_lower)
                (eq ?respuesta_dieta_lower "vegetarian")
                (str-index "vegetarian" ?respuesta_dieta_lower)) then
        (bind ?dieta "vegetariano")
        
    
    ;; normal/ninguna
    else
        (bind ?dieta "normal")
    ))))
    
    ;; Preguntar tipo de plato
    (bind ?tipo_plato "todos")
    (bind ?respuesta_tipo (question "¿Qué tipo de plato te apetece? (entrante/primer_plato/principal/postre/todos): "))
    
    ;; Mapear correctamente los tipos de plato
    (if (eq ?respuesta_tipo "entrante") then
        (bind ?tipo_plato "entrante")
    else (if (eq ?respuesta_tipo "primer_plato") then
        (bind ?tipo_plato "primer_plato")
    else (if (or (eq ?respuesta_tipo "principal") (eq ?respuesta_tipo "plato_principal")) then
        (bind ?tipo_plato "plato_principal")
    else (if (eq ?respuesta_tipo "postre") then
        (bind ?tipo_plato "postre")
    else 
        (bind ?tipo_plato "todos")
    ))))
    
    ;; Preguntar por ingrediente principal 
    (bind ?ing_principal "todos")
    (bind ?ing_principal (question "¿Algún ingrediente principal que te gustaría? (carne/pescado/verduras/todos): "))
    
    ;; Preguntar por temporada
    (bind ?temporada "todos")
    (printout t crlf)
    (bind ?respuesta_temp (question "¿Te interesa una receta de alguna temporada en particular? (primavera/verano/otoño/invierno/todos): "))
    (if (neq ?respuesta_temp "todos") then
        (bind ?temporada ?respuesta_temp)
    )
    
    ;; Preguntar por dificultad
    (bind ?dificultad "todos")
    (printout t crlf)
    (bind ?respuesta_dif (question "¿Prefieres una receta fácil o estás dispuesto a preparar algo más elaborado? (fácil/elaborada/todos): "))
    
    ;; Mapear correctamente la dificultad
    (if (eq ?respuesta_dif "fácil") then
        (bind ?dificultad "baja")
    else (if (eq ?respuesta_dif "elaborada") then
        (bind ?dificultad "alta")
    else
        (bind ?dificultad "todos")
    ))
    
    ;; Crear contexto de búsqueda
    (bind ?contexto (assert (contexto-busqueda 
        (dieta ?dieta)
        (tipo_plato ?tipo_plato)
        (temporada ?temporada)
        (dificultad ?dificultad)
        (ingrediente_principal ?ing_principal))))
    
    ;; Imprimir dieta seleccionada para debug
    (printout t crlf "Seleccionaste dieta: " ?dieta crlf)
    
    ;; Llamar a la búsqueda según el tipo de dieta
    (if (eq ?dieta "vegetariano") then
        (buscar-recetas-vegetarianas ?contexto)
    else (if (eq ?dieta "vegano") then
        (printout t "Llamando a buscar-recetas-veganas..." crlf)
        (buscar-recetas-veganas ?contexto)
    else (if (eq ?dieta "sin_gluten") then
        (printout t "Llamando a buscar-recetas-sin-gluten..." crlf)
        (buscar-recetas-sin-gluten ?contexto)
    else (if (eq ?dieta "sin_lactosa") then
        (printout t "Llamando a buscar-recetas-sin-lactosa..." crlf)
        (buscar-recetas-sin-lactosa ?contexto)
    else
        (buscar-recetas-normales ?contexto)
    ))))
    
    ;; Limpiar el contexto
    (retract ?contexto)
)

;;; Regla para iniciar el sistema
(defrule iniciar-sistema
    (declare (salience 999))  ;; Alta prioridad, justo después de cargar las recetas
    (initial-fact)
    =>
    (printout t "Iniciando sistema de recomendación..." crlf)
    (iniciar-recomendacion)
)

;;; Función para buscar recetas normales
(deffunction MAIN::buscar-recetas-normales (?contexto)
    (printout t crlf "Buscando recetas con las características solicitadas..." crlf)
    
    (bind ?tipo_plato (fact-slot-value ?contexto tipo_plato))
    (bind ?temporada (fact-slot-value ?contexto temporada))
    (bind ?dificultad (fact-slot-value ?contexto dificultad))
    (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
    
    (bind ?recetas-encontradas (create$))
    (bind ?contador 0)
    
    ;; Buscar todas las recetas que cumplan los criterios
    (do-for-all-facts ((?r receta)) TRUE
        (bind ?valida TRUE)
        
        ;; Verificar tipo de plato
        (if ?valida then
            (if (tipo-plato-descartable ?r:tipo_plato ?tipo_plato) then
                (bind ?valida FALSE)
            )
        )
        
        ;; Verificar temporada
        (if ?valida then
            (if (temporada-descartable ?r:temporada ?temporada) then
                (bind ?valida FALSE)
            )
        )
        
        ;; Verificar dificultad
        (if ?valida then
            (if (dificultad-descartable ?r:dificultad ?dificultad) then
                (bind ?valida FALSE)
            )
        )
        
        ;; Verificar ingrediente principal
        (if ?valida then
            (if (ingrediente-descartable ?r:ingredientes ?ing_principal) then
                (bind ?valida FALSE)
            )
        )
        
        ;; Si la receta es válida, guardarla
        (if ?valida then
            (bind ?recetas-encontradas (create$ ?recetas-encontradas ?r))
            (bind ?contador (+ ?contador 1))
        )
    )
    
    ;; Mostrar resultados
    (mostrar-resultados ?recetas-encontradas ?contador ?contexto)
)

;;; Función para buscar recetas vegetarianas
(deffunction MAIN::buscar-recetas-vegetarianas (?contexto)
    (printout t crlf "Buscando recetas vegetarianas..." crlf)
    
    (bind ?tipo_plato (fact-slot-value ?contexto tipo_plato))
    (bind ?temporada (fact-slot-value ?contexto temporada))
    (bind ?dificultad (fact-slot-value ?contexto dificultad))
    (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
    
    (printout t "Parámetros de búsqueda vegetariana:" crlf)
    (printout t "- Tipo plato: " ?tipo_plato crlf)
    (printout t "- Temporada: " ?temporada crlf)
    (printout t "- Dificultad: " ?dificultad crlf)
    (printout t "- Ingrediente principal: " ?ing_principal crlf)
    (printout t "- Tipo de dato ingrediente principal: " (type ?ing_principal) crlf)
    
    (bind ?recetas-encontradas (create$))
    (bind ?contador 0)
    (bind ?contador_total 0)
    (bind ?contador_descartadas_por_ingredientes 0)
    
    ;; Lista exhaustiva de ingredientes no vegetarianos
    (bind ?ing_no_veg (create$ 
        "carne" "carne_picada" "pollo" "pavo" "cerdo" "ternera" "cordero" "jamon" "bacon" "jamón"
        "panceta" "chorizo" "salchichas" "foie" "pate" "higado" "lengua" "mollejas" "hígado"
        "pescado" "atun" "salmon" "merluza" "salmon_ahumado" "bacalao" "gamba" "langostino" "atún" "salmón"
        "mejillon" "calamar" "pulpo" "sepia" "almejas" "anchoas" "caviar" "surimi" "mejillón"
        "caldo_de_pollo" "caldo_de_carne" "gelatina_animal"))
    
    (printout t "Buscando entre " (length$ (find-all-facts ((?r receta)) TRUE)) " recetas totales..." crlf)
    
    ;; Buscar todas las recetas que no tengan ningún ingrediente de la lista prohibida
    (do-for-all-facts ((?r receta)) TRUE
        (bind ?contador_total (+ ?contador_total 1))
        (bind ?valida TRUE)
        (bind ?nombre_receta (fact-slot-value ?r nombre))
        (bind ?ingredientes_receta (fact-slot-value ?r ingredientes))
        
        ;; Verificar que no tenga ningún ingrediente prohibido
        (foreach ?ing ?ingredientes_receta
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?ing_no_veg ?ing_no_veg
                (if (or (eq ?ing_lower (lowcase ?ing_no_veg))
                       (str-index (lowcase ?ing_no_veg) ?ing_lower)) then
                    (bind ?valida FALSE)
                    (bind ?contador_descartadas_por_ingredientes (+ ?contador_descartadas_por_ingredientes 1))
                    (break)
                )
            )
            (if (not ?valida) then
                (break)
            )
        )
        
        ;; Si la receta es válida como vegetariana, verificar los demás criterios
        (if ?valida then
            (printout t "Considerando receta vegetariana: " ?nombre_receta crlf)
            (printout t "- Ingredientes: " ?ingredientes_receta crlf)
            
            ;; Verificar tipo de plato
            (if ?valida then
                (if (tipo-plato-descartable ?r:tipo_plato ?tipo_plato) then
                    (printout t "  - Descartada por tipo de plato" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Tipo de plato válido" crlf)
                )
            )
            
            ;; Verificar temporada
            (if ?valida then
                (if (temporada-descartable ?r:temporada ?temporada) then
                    (printout t "  - Descartada por temporada" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Temporada válida" crlf)
                )
            )
            
            ;; Verificar dificultad
            (if ?valida then
                (if (dificultad-descartable ?r:dificultad ?dificultad) then
                    (printout t "  - Descartada por dificultad" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Dificultad válida" crlf)
                )
            )
            
            ;; Verificar ingrediente principal
            ;; Aceptar cualquier variación de "todos"
            (if (or (eq (lowcase ?ing_principal) "todos") 
                   (eq ?ing_principal "todos") 
                   (eq ?ing_principal todos)
                   (eq (lowcase ?ing_principal) "cualquiera")
                   (eq ?ing_principal "cualquiera")
                   (eq ?ing_principal cualquiera)
                   (eq (lowcase ?ing_principal) "verduras")
                   (eq ?ing_principal "verduras")
                   (eq ?ing_principal verduras)
                   (eq (lowcase ?ing_principal) "vegetales")
                   (eq ?ing_principal "vegetales")
                   (eq ?ing_principal vegetales)
                   (eq (lowcase ?ing_principal) "vegetal")
                   (eq ?ing_principal "vegetal")
                   (eq ?ing_principal vegetal)) then
                (printout t "  - Ingrediente principal '" ?ing_principal "' válido por defecto" crlf)
            else
                ;; Para carne, descartar siempre (no hay carne vegetariana)
                (if (eq (lowcase ?ing_principal) "carne") then
                    (printout t "  - Descartada porque se solicitó carne, incompatible con dieta vegetariana" crlf)
                    (bind ?valida FALSE)
                else
                    ;; Para otros ingredientes específicos, verificar
                    (if (ingrediente-descartable ?r:ingredientes ?ing_principal) then
                        (printout t "  - Descartada por no contener ingrediente principal: " ?ing_principal crlf)
                        (bind ?valida FALSE)
                    else
                        (printout t "  - Contiene el ingrediente principal solicitado: " ?ing_principal crlf)
                    )
                )
            )
            
            ;; Si sigue siendo válida, guardar
            (if ?valida then
                (printout t "✓ Receta vegetariana aceptada: " ?nombre_receta crlf)
                (bind ?recetas-encontradas (create$ ?recetas-encontradas ?r))
                (bind ?contador (+ ?contador 1))
            )
        )
    )
    
    (printout t "Resumen de búsqueda:" crlf)
    (printout t "- Total de recetas analizadas: " ?contador_total crlf)
    (printout t "- Recetas descartadas por ingredientes no vegetarianos: " ?contador_descartadas_por_ingredientes crlf)
    (printout t "- Recetas vegetarianas encontradas: " ?contador crlf)
    
    ;; Mostrar resultados
    (mostrar-resultados ?recetas-encontradas ?contador ?contexto)
)

;;; Función para buscar recetas veganas
(deffunction MAIN::buscar-recetas-veganas (?contexto)
    (printout t crlf "Buscando recetas veganas..." crlf)
    
    (bind ?tipo_plato (fact-slot-value ?contexto tipo_plato))
    (bind ?temporada (fact-slot-value ?contexto temporada))
    (bind ?dificultad (fact-slot-value ?contexto dificultad))
    (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
    
    (printout t "Parámetros de búsqueda vegana:" crlf)
    (printout t "- Tipo plato: " ?tipo_plato crlf)
    (printout t "- Temporada: " ?temporada crlf)
    (printout t "- Dificultad: " ?dificultad crlf)
    (printout t "- Ingrediente principal: " ?ing_principal crlf)
    (printout t "- Tipo de dato ingrediente principal: " (type ?ing_principal) crlf)
    
    (bind ?recetas-encontradas (create$))
    (bind ?contador 0)
    (bind ?contador_total 0)
    (bind ?contador_descartadas_por_ingredientes 0)
    
    ;; Lista exhaustiva de ingredientes no veganos (animales + derivados)
    (bind ?ing_no_veganos (create$ 
        "carne" "carne_picada" "pollo" "pavo" "cerdo" "ternera" "cordero" "jamon" "bacon" "jamón"
        "panceta" "chorizo" "salchichas" "foie" "pate" "higado" "lengua" "mollejas" "hígado"
        "pescado" "atun" "salmon" "merluza" "salmon_ahumado" "bacalao" "gamba" "langostino" "atún" "salmón"
        "mejillon" "calamar" "pulpo" "sepia" "almejas" "anchoas" "caviar" "surimi" "mejillón"
        "huevo" "huevos" "clara_de_huevo" "yema_de_huevo" "leche" "queso" "queso_parmesano" 
        "queso_rallado" "queso_fresco" "yogur" "mantequilla" "nata" "leche_condensada" "yogurt"
        "crema" "mascarpone" "helado" "requesón" "leche_evaporada" "miel" "mahonesa" 
        "mayonesa" "caldo_de_pollo" "caldo_de_carne" "gelatina_animal" "gelatina"))
    
    (printout t "Buscando entre " (length$ (find-all-facts ((?r receta)) TRUE)) " recetas totales..." crlf)
    
    ;; Buscar todas las recetas que no tengan ningún ingrediente de la lista prohibida
    (do-for-all-facts ((?r receta)) TRUE
        (bind ?contador_total (+ ?contador_total 1))
        (bind ?valida TRUE)
        (bind ?nombre_receta (fact-slot-value ?r nombre))
        (bind ?ingredientes_receta (fact-slot-value ?r ingredientes))
        
        ;; Verificar que no tenga ningún ingrediente prohibido
        (foreach ?ing ?ingredientes_receta
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?ing_no_veg ?ing_no_veganos
                (if (or (eq ?ing_lower (lowcase ?ing_no_veg))
                       (str-index (lowcase ?ing_no_veg) ?ing_lower)) then
                    (bind ?valida FALSE)
                    (bind ?contador_descartadas_por_ingredientes (+ ?contador_descartadas_por_ingredientes 1))
                   
                    (break)
                )
            )
            (if (not ?valida) then
                (break)
            )
        )
        
        ;; Si la receta es válida como vegana, verificar los demás criterios
        (if ?valida then
            (printout t "Considerando receta vegana: " ?nombre_receta crlf)
            (printout t "- Ingredientes: " ?ingredientes_receta crlf)
            
            ;; Verificar tipo de plato
            (if ?valida then
                (if (tipo-plato-descartable ?r:tipo_plato ?tipo_plato) then
                    (printout t "  - Descartada por tipo de plato" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Tipo de plato válido" crlf)
                )
            )
            
            ;; Verificar temporada
            (if ?valida then
                (if (temporada-descartable ?r:temporada ?temporada) then
                    (printout t "  - Descartada por temporada" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Temporada válida" crlf)
                )
            )
            
            ;; Verificar dificultad
            (if ?valida then
                (if (dificultad-descartable ?r:dificultad ?dificultad) then
                    (printout t "  - Descartada por dificultad" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Dificultad válida" crlf)
                )
            )
            
            ;; Verificar ingrediente principal
            ;; Aceptar cualquier variación de "todos"
            (if (or (eq (lowcase ?ing_principal) "todos") 
                   (eq ?ing_principal "todos") 
                   (eq ?ing_principal todos)
                   (eq (lowcase ?ing_principal) "cualquiera")
                   (eq ?ing_principal "cualquiera")
                   (eq ?ing_principal cualquiera)
                   (eq (lowcase ?ing_principal) "verduras")
                   (eq ?ing_principal "verduras")
                   (eq ?ing_principal verduras)
                   (eq (lowcase ?ing_principal) "vegetales")
                   (eq ?ing_principal "vegetales")
                   (eq ?ing_principal vegetales)
                   (eq (lowcase ?ing_principal) "vegetal")
                   (eq ?ing_principal "vegetal")
                   (eq ?ing_principal vegetal)) then
                (printout t "  - Ingrediente principal '" ?ing_principal "' válido por defecto" crlf)
            else
                ;; Para otros ingredientes específicos, verificar
                (if (ingrediente-descartable ?r:ingredientes ?ing_principal) then
                    (bind ?valida FALSE)
                else
                
                )
            )
            
            ;; Si sigue siendo válida, guardar
            (if ?valida then
                (printout t "✓ Receta vegana aceptada: " ?nombre_receta crlf)
                (bind ?recetas-encontradas (create$ ?recetas-encontradas ?r))
                (bind ?contador (+ ?contador 1))
            )
        )
    )
    
    (printout t "Resumen de búsqueda:" crlf)
    (printout t "- Total de recetas analizadas: " ?contador_total crlf)
    (printout t "- Recetas descartadas por ingredientes no veganos: " ?contador_descartadas_por_ingredientes crlf)
    (printout t "- Recetas veganas encontradas: " ?contador crlf)
    
    ;; Mostrar resultados
    (mostrar-resultados ?recetas-encontradas ?contador ?contexto)
)

;;; Función para buscar recetas sin gluten
(deffunction MAIN::buscar-recetas-sin-gluten (?contexto)
    
    (bind ?tipo_plato (fact-slot-value ?contexto tipo_plato))
    (bind ?temporada (fact-slot-value ?contexto temporada))
    (bind ?dificultad (fact-slot-value ?contexto dificultad))
    (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
    
    
    (bind ?recetas-encontradas (create$))
    (bind ?contador 0)
    (bind ?contador_total 0)
    (bind ?contador_descartadas_por_ingredientes 0)
    
    ;; Lista exhaustiva de ingredientes con gluten
    (bind ?ing_con_gluten (create$ 
        "harina" "harina_de_trigo" "trigo" "cebada" "centeno" "avena" "pan" "pan_rallado" 
        "pasta" "fideos" "macarrones" "espagueti" "pizza" "cuscus" "bulgur" "sémola" "semola"
        "galletas" "bizcocho" "cerveza" "levadura_de_cerveza" "malta" "salsa_de_soja"
        "pan_de_molde" "biscotes" "cereales" "harina_de_avena" "barrita_de_cereales"
        "cous cous" "couscous" "panko" "empanado" "rebozado" "rebozados" "tempura"))
    
    (printout t "Buscando entre " (length$ (find-all-facts ((?r receta)) TRUE)) " recetas totales..." crlf)
    
    ;; Buscar todas las recetas que no tengan ningún ingrediente de la lista prohibida
    (do-for-all-facts ((?r receta)) TRUE
        (bind ?contador_total (+ ?contador_total 1))
        (bind ?valida TRUE)
        (bind ?nombre_receta (fact-slot-value ?r nombre))
        (bind ?ingredientes_receta (fact-slot-value ?r ingredientes))
        
        ;; Verificar que no tenga ningún ingrediente prohibido
        (foreach ?ing ?ingredientes_receta
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?ing_glutenoso ?ing_con_gluten
                (if (or (eq ?ing_lower (lowcase ?ing_glutenoso))
                       (str-index (lowcase ?ing_glutenoso) ?ing_lower)) then
                    (bind ?valida FALSE)
                    (bind ?contador_descartadas_por_ingredientes (+ ?contador_descartadas_por_ingredientes 1))
                    (break)
                )
            )
            (if (not ?valida) then
                (break)
            )
        )
        
        ;; Si la receta es válida como sin gluten, verificar los demás criterios
        (if ?valida then
            
            ;; Verificar tipo de plato
            (if ?valida then
                (if (tipo-plato-descartable ?r:tipo_plato ?tipo_plato) then
                    (printout t "  - Descartada por tipo de plato" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Tipo de plato válido" crlf)
                )
            )
            
            ;; Verificar temporada
            (if ?valida then
                (if (temporada-descartable ?r:temporada ?temporada) then
                    (printout t "  - Descartada por temporada" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Temporada válida" crlf)
                )
            )
            
            ;; Verificar dificultad
            (if ?valida then
                (if (dificultad-descartable ?r:dificultad ?dificultad) then
                    (printout t "  - Descartada por dificultad" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Dificultad válida" crlf)
                )
            )
            
            ;; Verificar ingrediente principal
            ;; Aceptar cualquier variación de "todos"
            (if (or (eq (lowcase ?ing_principal) "todos") 
                   (eq ?ing_principal "todos") 
                   (eq ?ing_principal todos)
                   (eq (lowcase ?ing_principal) "cualquiera")
                   (eq ?ing_principal "cualquiera")
                   (eq ?ing_principal cualquiera)) then
                (printout t "  - Ingrediente principal '" ?ing_principal "' válido por defecto" crlf)
            else
                ;; Para otros ingredientes específicos, verificar
                (if (ingrediente-descartable ?r:ingredientes ?ing_principal) then
                    (printout t "  - Descartada por no contener ingrediente principal: " ?ing_principal crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Contiene el ingrediente principal solicitado: " ?ing_principal crlf)
                )
            )
            
            ;; Si sigue siendo válida, guardar
            (if ?valida then
                (printout t "✓ Receta sin gluten aceptada: " ?nombre_receta crlf)
                (bind ?recetas-encontradas (create$ ?recetas-encontradas ?r))
                (bind ?contador (+ ?contador 1))
            )
        )
    )
    
    (printout t "Resumen de búsqueda:" crlf)
    (printout t "- Total de recetas analizadas: " ?contador_total crlf)
    (printout t "- Recetas descartadas por contener gluten: " ?contador_descartadas_por_ingredientes crlf)
    (printout t "- Recetas sin gluten encontradas: " ?contador crlf)
    
    ;; Mostrar resultados
    (mostrar-resultados ?recetas-encontradas ?contador ?contexto)
)

;;; Función para buscar recetas sin lactosa
(deffunction MAIN::buscar-recetas-sin-lactosa (?contexto)
    (printout t crlf "Buscando recetas sin lactosa..." crlf)
    
    (bind ?tipo_plato (fact-slot-value ?contexto tipo_plato))
    (bind ?temporada (fact-slot-value ?contexto temporada))
    (bind ?dificultad (fact-slot-value ?contexto dificultad))
    (bind ?ing_principal (fact-slot-value ?contexto ingrediente_principal))
    
    (printout t "Parámetros de búsqueda sin lactosa:" crlf)
    (printout t "- Tipo plato: " ?tipo_plato crlf)
    (printout t "- Temporada: " ?temporada crlf)
    (printout t "- Dificultad: " ?dificultad crlf)
    (printout t "- Ingrediente principal: " ?ing_principal crlf)
    (printout t "- Tipo de dato ingrediente principal: " (type ?ing_principal) crlf)
    
    (bind ?recetas-encontradas (create$))
    (bind ?contador 0)
    (bind ?contador_total 0)
    (bind ?contador_descartadas_por_ingredientes 0)
    
    ;; Lista exhaustiva de ingredientes con lactosa
    (bind ?ing_con_lactosa (create$ 
        "leche" "mantequilla" "nata" "leche_condensada" "queso" "queso_parmesano" 
        "queso_rallado" "queso_fresco" "yogur" "crema" "mascarpone" "helado" "yogurt"
        "requesón" "leche_evaporada" "flan" "natillas" "crema_pastelera" "bechamel"
        "leche_en_polvo" "chocolate_con_leche" "arroz_con_leche" "queso_crema"
        "queso_de_cabra" "queso_azul" "queso_brie" "queso_cheddar" "queso_mozzarella"
        "queso_manchego" "queso_curado" "queso_camembert" "queso_roquefort"))
    
    (printout t "Buscando entre " (length$ (find-all-facts ((?r receta)) TRUE)) " recetas totales..." crlf)
    
    ;; Buscar todas las recetas que no tengan ningún ingrediente de la lista prohibida
    (do-for-all-facts ((?r receta)) TRUE
        (bind ?contador_total (+ ?contador_total 1))
        (bind ?valida TRUE)
        (bind ?nombre_receta (fact-slot-value ?r nombre))
        (bind ?ingredientes_receta (fact-slot-value ?r ingredientes))
        
        ;; Verificar que no tenga ningún ingrediente prohibido
        (foreach ?ing ?ingredientes_receta
            (bind ?ing_lower (lowcase ?ing))
            (foreach ?ing_lactosa ?ing_con_lactosa
                (if (or (eq ?ing_lower (lowcase ?ing_lactosa))
                       (str-index (lowcase ?ing_lactosa) ?ing_lower)) then
                    (bind ?valida FALSE)
                    (bind ?contador_descartadas_por_ingredientes (+ ?contador_descartadas_por_ingredientes 1))
                    (break)
                )
            )
            (if (not ?valida) then
                (break)
            )
        )
        
        ;; Si la receta es válida como sin lactosa, verificar los demás criterios
        (if ?valida then
            (printout t "Considerando receta sin lactosa: " ?nombre_receta crlf)
            (printout t "- Ingredientes: " ?ingredientes_receta crlf)
            
            ;; Verificar tipo de plato
            (if ?valida then
                (if (tipo-plato-descartable ?r:tipo_plato ?tipo_plato) then
                    (printout t "  - Descartada por tipo de plato" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Tipo de plato válido" crlf)
                )
            )
            
            ;; Verificar temporada
            (if ?valida then
                (if (temporada-descartable ?r:temporada ?temporada) then
                    (printout t "  - Descartada por temporada" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Temporada válida" crlf)
                )
            )
            
            ;; Verificar dificultad
            (if ?valida then
                (if (dificultad-descartable ?r:dificultad ?dificultad) then
                    (printout t "  - Descartada por dificultad" crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Dificultad válida" crlf)
                )
            )
            
            ;; Verificar ingrediente principal
            ;; Aceptar cualquier variación de "todos"
            (if (or (eq (lowcase ?ing_principal) "todos") 
                   (eq ?ing_principal "todos") 
                   (eq ?ing_principal todos)
                   (eq (lowcase ?ing_principal) "cualquiera")
                   (eq ?ing_principal "cualquiera")
                   (eq ?ing_principal cualquiera)) then
                (printout t "  - Ingrediente principal '" ?ing_principal "' válido por defecto" crlf)
            else
                ;; Para otros ingredientes específicos, verificar
                (if (ingrediente-descartable ?r:ingredientes ?ing_principal) then
                    (printout t "  - Descartada por no contener ingrediente principal: " ?ing_principal crlf)
                    (bind ?valida FALSE)
                else
                    (printout t "  - Contiene el ingrediente principal solicitado: " ?ing_principal crlf)
                )
            )
            
            ;; Si sigue siendo válida, guardar
            (if ?valida then
                (printout t "✓ Receta sin lactosa aceptada: " ?nombre_receta crlf)
                (bind ?recetas-encontradas (create$ ?recetas-encontradas ?r))
                (bind ?contador (+ ?contador 1))
            )
        )
    )
    
    (printout t "Resumen de búsqueda:" crlf)
    (printout t "- Total de recetas analizadas: " ?contador_total crlf)
    (printout t "- Recetas descartadas por contener lactosa: " ?contador_descartadas_por_ingredientes crlf)
    (printout t "- Recetas sin lactosa encontradas: " ?contador crlf)
    
    ;; Mostrar resultados
    (mostrar-resultados ?recetas-encontradas ?contador ?contexto)
)

;;; Función para mostrar los resultados de la búsqueda
(deffunction MAIN::mostrar-resultados (?recetas ?contador ?contexto)
    (bind ?total_recetas (length$ (find-all-facts ((?r receta)) TRUE)))
    
    (if (> ?contador 0) then
        (printout t crlf "He encontrado " ?contador " recetas para ti (de un total de " ?total_recetas " recetas)." crlf)
        
        ;; Mostrar máximo 5 recetas
        (bind ?i 1)
        (bind ?max-mostrar (min 5 ?contador))
        (while (<= ?i ?max-mostrar)
            (presentar-receta (nth$ ?i ?recetas) ?contexto)
            (bind ?i (+ ?i 1))
        )
    else
        (printout t crlf "Lo siento, no he encontrado recetas que cumplan con tus criterios." crlf)
        (printout t "De un total de " ?total_recetas " recetas, ninguna cumple todos los requisitos." crlf)
        (printout t "Prueba con criterios menos restrictivos o añade más recetas a la base de datos." crlf)
   )
) 
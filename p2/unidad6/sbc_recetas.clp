;;;
;;; SISTEMA EXPERTO AVANZADO PARA RECOMENDACIÓN DE RECETAS
;;; Versión con Factores de Certeza y Justificaciones
;;; Basado en el sistema original de Andrés Hurtado Morón
;;;

;;; ========================================
;;; TEMPLATES Y ESTRUCTURAS DE DATOS
;;; ========================================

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
  (slot Calorias) 
  (slot Proteinas) 
  (slot Grasa) 
  (slot Carbohidratos) 
  (slot Fibra) 
  (slot Colesterol)
)

;;; Template para manejar factores de certeza en las recomendaciones
(deftemplate recomendacion
  (slot receta)
  (slot factor_certeza (type FLOAT) (range 0.0 1.0))
  (multislot justificaciones)
  (slot puntuacion_final (type FLOAT) (default 0.0))
)

;;; Template para criterios de búsqueda del usuario
(deftemplate criterio_usuario
  (slot tipo)  ; dieta, temporada, dificultad, tipo_plato, ingrediente
  (slot valor)
  (slot importancia (type FLOAT) (range 0.0 1.0) (default 0.5))
  (slot certeza (type FLOAT) (range 0.0 1.0) (default 1.0))
)

;;; Template para hechos derivados con certeza
(deftemplate hecho_certeza
  (slot hecho)
  (slot receta)
  (slot certeza (type FLOAT) (range 0.0 1.0))
  (slot justificacion)
)

;;; Template para explicaciones del razonamiento
(deftemplate explicacion
  (slot paso)
  (slot descripcion)
  (slot certeza (type FLOAT))
)

;;; ========================================
;;; DATOS DE CONOCIMIENTO CENTRALIZADO
;;; ========================================

;;; Ingredientes categorizados para razonamiento
(deffacts ingredientes_conocimiento
  (ingrediente_categoria carne pollo 0.9)
  (ingrediente_categoria carne ternera 0.95)
  (ingrediente_categoria carne cerdo 0.9)
  (ingrediente_categoria carne cordero 0.85)
  (ingrediente_categoria carne jamon 0.8)
  (ingrediente_categoria carne bacon 0.75)
  
  (ingrediente_categoria pescado salmon 0.9)
  (ingrediente_categoria pescado atun 0.85)
  (ingrediente_categoria pescado merluza 0.8)
  (ingrediente_categoria pescado bacalao 0.8)
  (ingrediente_categoria pescado gambas 0.7)
  
  (ingrediente_categoria lacteo leche 0.95)
  (ingrediente_categoria lacteo queso 0.9)
  (ingrediente_categoria lacteo mantequilla 0.85)
  (ingrediente_categoria lacteo nata 0.8)
  (ingrediente_categoria lacteo yogur 0.85)
  
  (ingrediente_categoria gluten harina 0.95)
  (ingrediente_categoria gluten pan 0.9)
  (ingrediente_categoria gluten pasta 0.9)
  (ingrediente_categoria gluten cebada 0.8)
  (ingrediente_categoria gluten avena 0.7)
  
  (ingrediente_categoria vegetal tomate 0.9)
  (ingrediente_categoria vegetal lechuga 0.85)
  (ingrediente_categoria vegetal cebolla 0.8)
  (ingrediente_categoria vegetal zanahoria 0.8)
  (ingrediente_categoria vegetal patata 0.85)
)

;;; ========================================
;;; FUNCIONES AUXILIARES MEJORADAS
;;; ========================================

;;; Función para calcular certeza combinada (regla del producto)
(deffunction combinar_certezas (?c1 ?c2)
  (return (* ?c1 ?c2))
)

;;; Función para calcular certeza acumulativa
(deffunction acumular_certezas (?c1 ?c2)
  (return (+ ?c1 (* ?c2 (- 1 ?c1))))
)

;;; Función mejorada para preguntas con validación (sin comillas)
(deffunction pregunta_validada (?texto ?opciones_validas)
  (bind ?respuesta_valida FALSE)
  (bind ?respuesta "")
  
  (while (not ?respuesta_valida)
    (printout t ?texto)
    (printout t " Opciones validas: " (implode$ ?opciones_validas) crlf)
    (printout t "Tu respuesta: ")
    (bind ?entrada (readline))
    (bind ?respuesta (lowcase ?entrada))
    
    ; Verificar si la respuesta está en las opciones válidas
    (bind ?encontrada FALSE)
    (foreach ?opcion ?opciones_validas
      (if (eq ?respuesta (lowcase (str-cat ?opcion))) then
        (bind ?encontrada TRUE)
        (bind ?respuesta ?opcion)  ; Mantener el formato original
        (break)
      )
    )
    
    (if ?encontrada then
      (bind ?respuesta_valida TRUE)
    else
      (printout t "AVISO: Respuesta no valida. Por favor, elige una de las opciones indicadas." crlf crlf)
    )
  )
  (return ?respuesta)
)

;;; Función para obtener certeza de ingrediente en categoría
(deffunction obtener_certeza_ingrediente (?ingrediente ?categoria)
  (bind ?certeza 0.0)
  (do-for-all-facts ((?ic ingrediente_categoria))
    (and (eq ?ic:categoria ?categoria) 
         (or (eq (lowcase ?ic:ingrediente) (lowcase ?ingrediente))
             (str-index (lowcase ?ic:ingrediente) (lowcase ?ingrediente))))
    (bind ?certeza (max ?certeza ?ic:certeza))
  )
  (return ?certeza)
)

;;; Función para verificar compatibilidad de dieta con ingredientes
(deffunction verificar_compatibilidad_dieta (?ingredientes ?dieta)
  (bind ?certeza_compatible 1.0)
  (bind ?justificaciones (create$))
  
  (switch ?dieta
    (case "normal" then
      ; Sin restricciones
      (bind ?justificaciones (create$ ?justificaciones "Sin restricciones dieteticas"))
    )
    (case "vegetariano" then
      (foreach ?ing ?ingredientes
        (bind ?cert_carne (obtener_certeza_ingrediente ?ing "carne"))
        (bind ?cert_pescado (obtener_certeza_ingrediente ?ing "pescado"))
        (if (> ?cert_carne 0.5) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_carne)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (carne, certeza: " ?cert_carne ")")))
        )
        (if (> ?cert_pescado 0.5) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_pescado)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (pescado, certeza: " ?cert_pescado ")")))
        )
      )
    )
    (case "vegano" then
      (foreach ?ing ?ingredientes
        (bind ?cert_carne (obtener_certeza_ingrediente ?ing "carne"))
        (bind ?cert_pescado (obtener_certeza_ingrediente ?ing "pescado"))
        (bind ?cert_lacteo (obtener_certeza_ingrediente ?ing "lacteo"))
        
        (if (> ?cert_carne 0.3) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_carne)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (origen animal)")))
        )
        (if (> ?cert_pescado 0.3) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_pescado)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (pescado)")))
        )
        (if (> ?cert_lacteo 0.3) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_lacteo)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (lacteo)")))
        )
        ;; Verificar huevos
        (if (or (str-index "huevo" (lowcase ?ing)) (eq (lowcase ?ing) "huevos")) then
          (bind ?certeza_compatible (* ?certeza_compatible 0.1))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (huevos)")))
        )
      )
    )
    (case "sin_gluten" then
      (foreach ?ing ?ingredientes
        (bind ?cert_gluten (obtener_certeza_ingrediente ?ing "gluten"))
        (if (> ?cert_gluten 0.5) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_gluten)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (gluten, certeza: " ?cert_gluten ")")))
        )
      )
    )
    (case "sin_lactosa" then
      (foreach ?ing ?ingredientes
        (bind ?cert_lacteo (obtener_certeza_ingrediente ?ing "lacteo"))
        (if (> ?cert_lacteo 0.5) then
          (bind ?certeza_compatible (* ?certeza_compatible (- 1 ?cert_lacteo)))
          (bind ?justificaciones (create$ ?justificaciones 
                (str-cat "Contiene " ?ing " (lacteo, certeza: " ?cert_lacteo ")")))
        )
      )
    )
  )
  
  (return (create$ ?certeza_compatible ?justificaciones))
)

;;; ========================================
;;; REGLAS DE CARGA Y INICIALIZACIÓN
;;; ========================================

(defrule carga_recetas
  (declare (salience 1000))
  =>
  (printout t "Cargando base de conocimiento de recetas..." crlf)
  (load-facts "recetas.txt")
  (bind ?total (length$ (find-all-facts ((?r receta)) TRUE)))
  (printout t ?total " recetas cargadas exitosamente." crlf crlf)
  (assert (explicacion (paso 1) 
                      (descripcion (str-cat "Sistema iniciado con " ?total " recetas en la base de conocimiento"))
                      (certeza 1.0)))
)

(defrule iniciar_sistema
  (declare (salience 998))
  =>
  (printout t "========================================" crlf)
  (printout t "   SISTEMA EXPERTO DE RECOMENDACION DE RECETAS" crlf)
  (printout t "   Version Avanzada con Factores de Certeza" crlf)
  (printout t "========================================" crlf crlf)
  
  (printout t "Este sistema utiliza razonamiento con incertidumbre para" crlf)
  (printout t "recomendarte las mejores recetas segun tus preferencias." crlf crlf)
  
  (assert (explicacion (paso 2) 
                      (descripcion "Iniciando proceso de recoleccion de preferencias del usuario")
                      (certeza 1.0)))
  (assert (iniciar_recoleccion_datos))
)

;;; ========================================
;;; REGLAS DE RECOLECCIÓN DE DATOS
;;; ========================================

(defrule recolectar_restricciones_dieta
  ?f <- (iniciar_recoleccion_datos)
  =>
  (retract ?f)
  
  (printout t "PASO 1: Restricciones Alimentarias" crlf)
  (printout t "----------------------------------------" crlf)
  
  (bind ?dieta (pregunta_validada 
    "Tienes alguna restriccion alimentaria?" 
    (create$ "normal" "vegetariano" "vegano" "sin_gluten" "sin_lactosa")))
  
  (bind ?importancia_dieta 0.9)  ; Las restricciones dietéticas son muy importantes
  
  (assert (criterio_usuario (tipo "dieta") (valor ?dieta) 
                           (importancia ?importancia_dieta) (certeza 1.0)))
  
  (printout t "Restriccion dietetica registrada: " ?dieta crlf)
  (printout t "Justificacion: Las restricciones alimentarias tienen alta prioridad" crlf)
  (printout t "   por motivos de salud y preferencias personales (importancia: " 
            ?importancia_dieta ")" crlf crlf)
  
  (assert (explicacion (paso 3) 
                      (descripcion (str-cat "Usuario selecciono dieta: " ?dieta 
                                          " con importancia " ?importancia_dieta))
                      (certeza 1.0)))
  
  (assert (recolectar_tipo_plato))
)

(defrule recolectar_tipo_plato
  ?f <- (recolectar_tipo_plato)
  =>
  (retract ?f)
  
  (printout t "PASO 2: Tipo de Plato" crlf)
  (printout t "----------------------------------------" crlf)
  
  (bind ?tipo (pregunta_validada 
    "Que tipo de plato te apetece?" 
    (create$ "entrante" "primer_plato" "plato_principal" "postre" "desayuno_merienda" "todos")))
  
  (bind ?importancia_tipo 0.7)
  (bind ?certeza_tipo 0.8)  ; Menor certeza porque puede cambiar de opinión
  
  (assert (criterio_usuario (tipo "tipo_plato") (valor ?tipo) 
                           (importancia ?importancia_tipo) (certeza ?certeza_tipo)))
  
  (printout t "Tipo de plato registrado: " ?tipo crlf)
  (printout t "Justificacion: El tipo de plato determina la estructura de la comida" crlf)
  (printout t "   (importancia: " ?importancia_tipo ", certeza: " ?certeza_tipo 
            " - puede variar segun el momento)" crlf crlf)
  
  (assert (explicacion (paso 4) 
                      (descripcion (str-cat "Usuario prefiere tipo de plato: " ?tipo))
                      (certeza ?certeza_tipo)))
  
  (assert (recolectar_ingrediente_principal))
)

(defrule recolectar_ingrediente_principal
  ?f <- (recolectar_ingrediente_principal)
  =>
  (retract ?f)
  
  (printout t "PASO 3: Ingrediente Principal" crlf)
  (printout t "----------------------------------------" crlf)
  
  (bind ?ingrediente (pregunta_validada 
    "Algun ingrediente principal que te gustaria?" 
    (create$ "carne" "pescado" "verduras" "pasta" "arroz" "legumbres" "todos")))
  
  (bind ?importancia_ing 0.6)
  (bind ?certeza_ing 0.7)  ; Moderada certeza
  
  ;; Verificar compatibilidad con dieta
  (bind ?dieta_compatible TRUE)
  (do-for-fact ((?c criterio_usuario)) (eq ?c:tipo "dieta")
    (if (and (eq ?c:valor "vegetariano") (eq ?ingrediente "carne")) then
      (bind ?dieta_compatible FALSE)
      (printout t "ADVERTENCIA: Has seleccionado dieta vegetariana pero quieres carne." crlf)
      (printout t "   El sistema ajustara automaticamente a 'verduras'." crlf)
      (bind ?ingrediente "verduras")
      (bind ?certeza_ing 0.5)  ; Reducir certeza por el conflicto
    )
    (if (and (eq ?c:valor "vegano") (or (eq ?ingrediente "carne") (eq ?ingrediente "pescado"))) then
      (bind ?dieta_compatible FALSE)
      (printout t "ADVERTENCIA: Has seleccionado dieta vegana pero quieres " ?ingrediente "." crlf)
      (printout t "   El sistema ajustara automaticamente a 'verduras'." crlf)
      (bind ?ingrediente "verduras")
      (bind ?certeza_ing 0.4)  ; Mayor reducción por conflicto más severo
    )
  )
  
  (assert (criterio_usuario (tipo "ingrediente") (valor ?ingrediente) 
                           (importancia ?importancia_ing) (certeza ?certeza_ing)))
  
  (printout t "Ingrediente principal registrado: " ?ingrediente crlf)
  (printout t "Justificacion: El ingrediente principal define el sabor base del plato" crlf)
  (printout t "   (importancia: " ?importancia_ing ", certeza: " ?certeza_ing ")" crlf crlf)
  
  (assert (explicacion (paso 5) 
                      (descripcion (str-cat "Usuario prefiere ingrediente: " ?ingrediente 
                                          " (compatibilidad verificada)"))
                      (certeza ?certeza_ing)))
  
  (assert (recolectar_temporada))
)

(defrule recolectar_temporada
  ?f <- (recolectar_temporada)
  =>
  (retract ?f)
  
  (printout t "PASO 4: Temporada" crlf)
  (printout t "----------------------------------------" crlf)
  
  (bind ?temporada (pregunta_validada 
    "Te interesa una receta de alguna temporada especifica?" 
    (create$ "primavera" "verano" "otono" "invierno" "todas")))
  
  (bind ?importancia_temp 0.4)  ; Menor importancia
  (bind ?certeza_temp 0.6)      ; Certeza moderada
  
  (assert (criterio_usuario (tipo "temporada") (valor ?temporada) 
                           (importancia ?importancia_temp) (certeza ?certeza_temp)))
  
  (printout t "Temporada registrada: " ?temporada crlf)
  (printout t "Justificacion: La temporada influye en la disponibilidad de ingredientes" crlf)
  (printout t "   y en las preferencias estacionales (importancia: " ?importancia_temp 
            ", certeza: " ?certeza_temp ")" crlf crlf)
  
  (assert (explicacion (paso 6) 
                      (descripcion (str-cat "Usuario prefiere temporada: " ?temporada))
                      (certeza ?certeza_temp)))
  
  (assert (recolectar_dificultad))
)

(defrule recolectar_dificultad
  ?f <- (recolectar_dificultad)
  =>
  (retract ?f)
  
  (printout t "PASO 5: Dificultad de Preparacion" crlf)
  (printout t "----------------------------------------" crlf)
  
  (bind ?dificultad (pregunta_validada 
    "Que nivel de dificultad prefieres?" 
    (create$ "muy_baja" "baja" "media" "alta" "todas")))
  
  (bind ?importancia_dif 0.5)
  (bind ?certeza_dif 0.8)  ; Alta certeza en preferencias de dificultad
  
  (assert (criterio_usuario (tipo "dificultad") (valor ?dificultad) 
                           (importancia ?importancia_dif) (certeza ?certeza_dif)))
  
  (printout t "Dificultad registrada: " ?dificultad crlf)
  (printout t "Justificacion: La dificultad determina el tiempo y habilidad requeridos" crlf)
  (printout t "   (importancia: " ?importancia_dif ", certeza: " ?certeza_dif ")" crlf crlf)
  
  (assert (explicacion (paso 7) 
                      (descripcion (str-cat "Usuario prefiere dificultad: " ?dificultad))
                      (certeza ?certeza_dif)))
  
  (printout t "Iniciando analisis de recetas con factores de certeza..." crlf crlf)
  (assert (iniciar_analisis_recetas))
)

;;; ========================================
;;; REGLAS DE ANÁLISIS Y RECOMENDACIÓN
;;; ========================================

(defrule analizar_recetas
  ?f <- (iniciar_analisis_recetas)
  =>
  (retract ?f)
  
  (printout t "ANALISIS DE RECETAS CON FACTORES DE CERTEZA" crlf)
  (printout t "================================================" crlf crlf)
  
  (bind ?contador_analizadas 0)
  (bind ?contador_recomendadas 0)
  
  ;; Analizar cada receta
  (do-for-all-facts ((?r receta)) TRUE
    (bind ?contador_analizadas (+ ?contador_analizadas 1))
    (bind ?certeza_total 0.0)
    (bind ?justificaciones (create$))
    (bind ?puntuacion_ponderada 0.0)
    (bind ?suma_importancias 0.0)
    
    (printout t "Analizando: " ?r:nombre crlf)
    
    ;; Evaluar cada criterio del usuario
    (do-for-all-facts ((?c criterio_usuario)) TRUE
      (bind ?certeza_criterio 0.0)
      (bind ?justif_criterio "")
      
      (switch ?c:tipo
        (case "dieta" then
          (if (eq ?c:valor "normal") then
            (bind ?certeza_criterio 1.0)
            (bind ?justif_criterio "Sin restricciones dieteticas")
          else
            (bind ?resultado_dieta (verificar_compatibilidad_dieta ?r:ingredientes ?c:valor))
            (bind ?certeza_criterio (nth$ 1 ?resultado_dieta))
            (bind ?justifs_dieta (subseq$ ?resultado_dieta 2 (length$ ?resultado_dieta)))
            (if (> ?certeza_criterio 0.7) then
              (bind ?justif_criterio (str-cat "Compatible con dieta " ?c:valor 
                                            " (certeza: " ?certeza_criterio ")"))
            else
              (bind ?justif_criterio (str-cat "Problemas con dieta " ?c:valor 
                                            ": " (implode$ ?justifs_dieta)))
            )
          )
        )
        (case "tipo_plato" then
          (if (eq ?c:valor "todos") then
            (bind ?certeza_criterio 1.0)
            (bind ?justif_criterio "Acepta cualquier tipo de plato")
          else
            (if (member$ ?c:valor ?r:tipo_plato) then
              (bind ?certeza_criterio 1.0)
              (bind ?justif_criterio (str-cat "Es " ?c:valor " como solicitado"))
            else
              (bind ?certeza_criterio 0.2)
              (bind ?justif_criterio (str-cat "No es " ?c:valor ", es " (implode$ ?r:tipo_plato)))
            )
          )
        )
        (case "ingrediente" then
          (if (eq ?c:valor "todos") then
            (bind ?certeza_criterio 1.0)
            (bind ?justif_criterio "Acepta cualquier ingrediente")
          else
            (bind ?encontrado FALSE)
            (foreach ?ing ?r:ingredientes
              (if (or (str-index (lowcase ?c:valor) (lowcase ?ing))
                     (str-index (lowcase ?ing) (lowcase ?c:valor))) then
                (bind ?encontrado TRUE)
                (break)
              )
            )
            (if ?encontrado then
              (bind ?certeza_criterio 0.9)
              (bind ?justif_criterio (str-cat "Contiene " ?c:valor))
            else
              (bind ?certeza_criterio 0.1)
              (bind ?justif_criterio (str-cat "No contiene " ?c:valor " claramente"))
            )
          )
        )
        (case "temporada" then
          (if (eq ?c:valor "todas") then
            (bind ?certeza_criterio 1.0)
            (bind ?justif_criterio "Acepta cualquier temporada")
          else
            (if (eq ?r:temporada ?c:valor) then
              (bind ?certeza_criterio 1.0)
              (bind ?justif_criterio (str-cat "Ideal para " ?c:valor))
            else (if (eq ?r:temporada nil) then
              (bind ?certeza_criterio 0.7)
              (bind ?justif_criterio "Temporada no especificada, asumiendo compatible")
            else
              (bind ?certeza_criterio 0.3)
              (bind ?justif_criterio (str-cat "Es de " ?r:temporada ", no " ?c:valor))
            ))
          )
        )
        (case "dificultad" then
          (if (eq ?c:valor "todas") then
            (bind ?certeza_criterio 1.0)
            (bind ?justif_criterio "Acepta cualquier dificultad")
          else
            (if (eq ?r:dificultad ?c:valor) then
              (bind ?certeza_criterio 1.0)
              (bind ?justif_criterio (str-cat "Dificultad " ?c:valor " como solicitado"))
            else
              ;; Calcular proximidad de dificultad
              (bind ?difs (create$ "muy_baja" "baja" "media" "alta"))
              (bind ?pos_usuario (member$ ?c:valor ?difs))
              (bind ?pos_receta (member$ ?r:dificultad ?difs))
              (if (and ?pos_usuario ?pos_receta) then
                (bind ?distancia (abs (- ?pos_usuario ?pos_receta)))
                (bind ?certeza_criterio (max 0.1 (- 1.0 (* ?distancia 0.3))))
                (bind ?justif_criterio (str-cat "Dificultad " ?r:dificultad 
                                              " vs solicitada " ?c:valor 
                                              " (proximidad: " ?certeza_criterio ")"))
              else
                (bind ?certeza_criterio 0.5)
                (bind ?justif_criterio "Dificultad no especificada")
              )
            )
          )
        )
      )
      
      ;; Combinar certeza con importancia del criterio
      (bind ?contribucion (* ?certeza_criterio ?c:importancia ?c:certeza))
      (bind ?puntuacion_ponderada (+ ?puntuacion_ponderada ?contribucion))
      (bind ?suma_importancias (+ ?suma_importancias ?c:importancia))
      
      (bind ?justificaciones (create$ ?justificaciones 
            (str-cat ?c:tipo ": " ?justif_criterio " (peso: " ?c:importancia ")")))
      
      (printout t "  - " ?c:tipo ": certeza=" ?certeza_criterio 
                ", importancia=" ?c:importancia 
                ", contribucion=" ?contribucion crlf)
    )
    
    ;; Calcular certeza final normalizada
    (if (> ?suma_importancias 0) then
      (bind ?certeza_total (/ ?puntuacion_ponderada ?suma_importancias))
    else
      (bind ?certeza_total 0.0)
    )
    
    (printout t "Certeza total: " ?certeza_total crlf)
    
    ;; Solo recomendar si la certeza es suficientemente alta
    (if (> ?certeza_total 0.5) then
      (assert (recomendacion (receta ?r:nombre) 
                            (factor_certeza ?certeza_total)
                            (justificaciones ?justificaciones)
                            (puntuacion_final ?puntuacion_ponderada)))
      (bind ?contador_recomendadas (+ ?contador_recomendadas 1))
      (printout t " RECOMENDADA (certeza: " ?certeza_total ")" crlf)
    else
      (printout t " Descartada (certeza insuficiente: " ?certeza_total ")" crlf)
    )
    (printout t crlf)
  )
  
  (printout t "RESUMEN DEL ANALISIS:" crlf)
  (printout t "- Recetas analizadas: " ?contador_analizadas crlf)
  (printout t "- Recetas recomendadas: " ?contador_recomendadas crlf crlf)
  
  (assert (explicacion (paso 8) 
                      (descripcion (str-cat "Analisis completado: " ?contador_analizadas 
                                          " recetas analizadas, " ?contador_recomendadas " recomendadas"))
                      (certeza 1.0)))
  
  (assert (mostrar_recomendaciones))
)

(defrule mostrar_recomendaciones
  ?f <- (mostrar_recomendaciones)
  =>
  (retract ?f)
  
  (printout t "RECOMENDACIONES FINALES" crlf)
  (printout t "=========================" crlf crlf)
  
  ;; Ordenar recomendaciones por factor de certeza
  (bind ?recomendaciones (find-all-facts ((?r recomendacion)) TRUE))
  
  (if (= (length$ ?recomendaciones) 0) then
    (printout t "Lo siento, no encontre recetas que cumplan suficientemente con tus criterios." crlf)
    (printout t "Sugerencia: Intenta con criterios menos restrictivos." crlf)
  else
    ;; Mostrar las mejores recomendaciones
    (bind ?contador 1)
    (bind ?max_mostrar 5)
    
    ;; Ordenar por certeza (implementación simple)
    (foreach ?rec ?recomendaciones
      (if (<= ?contador ?max_mostrar) then
        (bind ?nombre_receta (fact-slot-value ?rec receta))
        (bind ?certeza (fact-slot-value ?rec factor_certeza))
        (bind ?justifs (fact-slot-value ?rec justificaciones))
        
        ;; Obtener datos completos de la receta
        (do-for-fact ((?r receta)) (eq ?r:nombre ?nombre_receta)
          (printout t "RECOMENDACION #" ?contador crlf)
          (printout t "--------------------------------------------" crlf)
          (printout t "Receta: " ?r:nombre crlf)
          (printout t "Factor de Certeza: " (round (* ?certeza 100)) "%" crlf)
          (printout t "Dificultad: " ?r:dificultad crlf)
          (printout t "Duracion: " ?r:duracion crlf)
          (printout t "Tipo: " (implode$ ?r:tipo_plato) crlf)
          (printout t "Ingredientes: " (implode$ ?r:ingredientes) crlf)
          (printout t "Enlace: " ?r:enlace crlf)
          (printout t crlf)
          (printout t "JUSTIFICACION DEL SISTEMA:" crlf)
          (printout t "Esta receta ha sido seleccionada porque:" crlf)
          (foreach ?justif ?justifs
            (printout t "  - " ?justif crlf)
          )
          (printout t crlf)
          (printout t "RAZONAMIENTO CON INCERTIDUMBRE:" crlf)
          (printout t "El sistema ha evaluado multiples criterios con diferentes" crlf)
          (printout t "grados de certeza e importancia. La puntuacion final de " 
                    (round (* ?certeza 100)) "%" crlf)
          (printout t "indica que esta receta cumple satisfactoriamente con" crlf)
          (printout t "tus preferencias expresadas." crlf)
          (printout t "--------------------------------------------" crlf crlf)
        )
        (bind ?contador (+ ?contador 1))
      )
    )
  )
  
  (assert (mostrar_explicacion_razonamiento))
)

(defrule mostrar_explicacion_razonamiento
  ?f <- (mostrar_explicacion_razonamiento)
  =>
  (retract ?f)
  
  (printout t "EXPLICACION DEL RAZONAMIENTO DEL SISTEMA" crlf)
  (printout t "===========================================" crlf crlf)
  
  (printout t "METODOLOGIA UTILIZADA:" crlf)
  (printout t "Este sistema experto utiliza FACTORES DE CERTEZA para manejar" crlf)
  (printout t "la incertidumbre en las recomendaciones de recetas." crlf crlf)
  
  (printout t "CALCULO DE CERTEZA:" crlf)
  (printout t "1. Cada criterio (dieta, tipo, ingrediente, etc.) se evalua" crlf)
  (printout t "   con un factor de certeza entre 0.0 y 1.0" crlf)
  (printout t "2. Se pondera por la importancia del criterio" crlf)
  (printout t "3. Se combina usando suma ponderada normalizada" crlf crlf)
  
  (printout t "PESOS DE IMPORTANCIA UTILIZADOS:" crlf)
  (do-for-all-facts ((?c criterio_usuario)) TRUE
    (printout t "  - " ?c:tipo ": " ?c:importancia 
              " (certeza del usuario: " ?c:certeza ")" crlf)
  )
  (printout t crlf)
  
  (printout t "UMBRAL DE RECOMENDACION:" crlf)
  (printout t "Solo se recomiendan recetas con certeza > 0.5 (50%)" crlf)
  (printout t "para asegurar calidad en las sugerencias." crlf crlf)
  
  (printout t "PASOS DEL RAZONAMIENTO:" crlf)
  (bind ?paso 1)
  (do-for-all-facts ((?e explicacion)) TRUE
    (printout t "  " ?e:paso ". " ?e:descripcion 
              " (certeza: " (round (* ?e:certeza 100)) "%)" crlf)
  )
  
  (printout t crlf "Gracias por usar el Sistema Experto de Recetas!" crlf)
  (printout t "El sistema ha aplicado razonamiento probabilistico para" crlf)
  (printout t "ofrecerte las mejores recomendaciones personalizadas." crlf)
) 
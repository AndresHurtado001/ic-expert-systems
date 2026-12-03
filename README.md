# IC — Sistemas expertos y representación del conocimiento

Prácticas de **Ingeniería del Conocimiento** (UGR): sistemas basados en
conocimiento implementados en **CLIPS**, lógica difusa, razonamiento bayesiano,
factores de certeza y una ontología en **Protégé**.

## Contenido

### P1 — Sistemas basados en conocimiento

| Fichero | Descripción |
|---|---|
| `p1/p1_cantidad_recomendada.clp` | Recomienda cantidades de alimentos para una dieta cardiosaludable |
| `p1/p2_recetas.clp` | Sistema de recetas con datos nutricionales |
| `p1/p3_se_basico.clp` | Sistema experto básico de recomendación de recetas (v6.0) |

Incluye `recetas.txt` con la base de conocimiento.

### P2 — Razonamiento avanzado y ontologías

| Fichero | Técnica |
|---|---|
| `p2/unidad5/animales_vuelan.clp` | Lógica por defecto |
| `p2/unidad5/covid.clp` | Razonamiento bayesiano |
| `p2/unidad5/diagnostico_coche_completo.clp` | Factores de certeza y explicaciones |
| `p2/unidad5/FuzzyLogic.clp` | Lógica difusa (dosis de medicamento) |
| `p2/unidad6/sbc_recetas.clp` | Sistema experto con factores de certeza y justificaciones |
| `p2/ontologia/Ontologia_final.owx` | Ontología en Protégé |

## Ejecutar CLIPS

Instala [CLIPS](https://www.clipsrules.net/) y ejecuta:

```bash
clips -f p1/p1_cantidad_recomendada.clp
```

O dentro de la consola de CLIPS:

```clips
(batch* "p2/unidad5/covid.clp")
(reset)
(run)
```

## Abrir la ontología

Abre `p2/ontologia/Ontologia_final.owx` con
[Protégé](https://protege.stanford.edu/) (formato OWL/XML).

## Documentación

- `docs/P2-ontologias.pdf`: memoria de la práctica de ontologías.
- `docs/P2-sbc.pdf`: desarrollo del sistema basado en conocimiento.

## Estructura

```
ic-expert-systems/
├── p1/                  # Sistemas expertos básicos
├── p2/
│   ├── ontologia/       # Ontología OWL
│   ├── unidad5/         # Lógica difusa, bayesiana, factores de certeza
│   └── unidad6/         # SBC avanzado de recetas
└── docs/                # Memorias
```

## Créditos

Prácticas de **Ingeniería del Conocimiento**, Universidad de Granada.
Diseño e implementación de los sistemas: **Andrés Hurtado Morón**.

## Licencia

MIT para el código CLIPS. Las memorias son documentación académica. Consulta
[LICENSE](LICENSE).

# PLSsemLab 1.3.0: plan de actualización

Estado: borrador para revisión. Ningún cambio de código está hecho todavía.

## 1. Decisiones fijas

- **Nombre:** PLSsemLab. No cambia. «aPLSsemLab» era solo el nombre de trabajo de la idea.
- **Motor:** cSEM 0.7.1, la versión con la que están validados todos los resultados del módulo. El script de análisis (cSEM 0.6.1) se usa solo como referencia de comparación.
- **Versión objetivo:** 1.3.0.
- **Versión mínima de jamovi (`minApp`):** 28.14.0, la misma que ItemSemanticLab. Decidido el 2026-12-21. Con esta versión el icono del menú aparece en jamovi 28.21 o posterior; en versiones anteriores se muestra un icono genérico.

## 2. Fuentes de observaciones

Revisadas: AssumptionsLab (1.7.1, 1.8.0, 1.8.1), EGAnetLab (1.0.0 a 1.0.8), MokkenLab (1.0.0 a 1.0.5), FiabilityLab (revisión del 2026-09-16) e ItemSemanticLab (1.7.0 y 1.10.0, con su sección «What jamovi asked of the sibling modules»). Además, las observaciones de la revisión de PLSsemLab 1.0.0.

Quedan fuera por ahora, según indicación: las observaciones sobre textos traducibles y sobre el panel de ayuda (guías como elemento Text, portada de la ayuda). Se incorporan cuando esa parte esté desarrollada en PLSsemLab.

## 3. Novedades de jamovi 28.x que aplican

Fuente: página de novedades para desarrolladores de jamovi (dev.jamovi.org/misc/updates), consultada el 2026-12-21. Las versiones exactas deben confirmarse antes de fijar `minApp`.

| Novedad | Versión | Uso propuesto en PLSsemLab |
|---|---|---|
| Elemento Svg (interactividad tipo Html y copia y exportación como imagen) | 28.3 | Diagrama de rutas interactivo: resaltar al pasar el cursor y fijar al hacer clic |
| Elemento Text (párrafos con formato básico) | 28.3 | Prosa de interpretación y hallazgos (la portada de ayuda queda fuera por ahora) |
| Imágenes vectoriales (`mode: vector`) | 28.3 | Exportación del diagrama y de los gráficos con calidad de impresión |
| Acción openExternal | 28.4 | Abrir el código de reproducibilidad o un archivo generado en la aplicación asociada |
| Acción export | 28.7 | Exportar resultados o puntuaciones a un archivo |
| Color option (selector de color) | 28.14 | **No usar por defecto.** La revisión de jamovi pidió que los colores sigan el tema; solo se valoraría si hace falta un color de significación que el tema no ofrezca |
| Iconos de módulo por `menuIcons` (Analyses y Plots) | 28.21 | Icono del menú. Las versiones anteriores muestran un icono genérico |
| Dimensionado de imágenes en módulos R | 2.7.16 | Tamaño del diagrama y de los gráficos |
| Guía de variables de salida | — | Valorar guardar las puntuaciones de los constructos como variables (guía no leída todavía) |
| Guía de datos ponderados | — | Valorar soporte de pesos muestrales (cSEM debe confirmarlo) |
| Acciones de análisis (actualizaciones dinámicas) | 2.7.12 | Valorar actualizar resultados sin recalcular |

**Decisión tomada:** `minApp` 28.14.0. Las funciones que lo requieren (Svg, Text, vectorial: 28.3) y la opción de color (28.14) están cubiertas. El icono se muestra completo en 28.21 o posterior; no se sube `minApp` solo por el icono, para no excluir a usuarios de 28.14 a 28.20.

## 4. Observaciones de jamovi a aplicar

| Observación | Origen | Acción en 1.3.0 | Prueba |
|---|---|---|---|
| Icono solo por `menuIcons:` | AssumptionsLab 1.8.1, EGAnetLab 1.0.8, MokkenLab 1.0.5, ItemSemanticLab | Quitar `icon:` y `assets/plssemlab-icon.png`. Añadir `tools/add_menu_icons.R` para el .jmo de jmvtools | Revisar el contenido del .jmo |
| Colores del tema de jamovi, sin paleta propia | AssumptionsLab 1.7.1, MokkenLab | Color por significación con `theme$color` y `theme$fill` | Prueba visual del diagrama |
| Números en columnas numéricas, celdas vacías con nota | AssumptionsLab 1.7.1, EGAnetLab 1.0.1 y 1.0.2 | Revisar HTMT, VIF, f², R², PLSpredict y CVPAT | Comprobación de tipos en las tablas |
| Filas fijas desde `.init()` con `setRow()` | EGAnetLab 1.0.2, MokkenLab 1.0.1, AssumptionsLab 1.8.1 | Revisar todas las tablas con filas conocidas | Prueba de `.init()` sin datos |
| Secciones que no aplican se ocultan; un fallo real mantiene la tabla con su motivo | ItemSemanticLab 1.7.0 | Regla única: visibilidad declarada en `.r.yaml`; ocultar solo lo que no aplica | Pruebas de visibilidad |
| Opción «Explicaciones» para ocultar la introducción y las guías | AssumptionsLab 1.7.1 | Añadir la opción (desactivada en informes compactos) | Prueba de la opción |
| Opciones de gráfico deshabilitadas hasta marcar su casilla | AssumptionsLab 1.7.1, MokkenLab 1.0.1 | Añadir `enable:` a las opciones de gráficos | Revisar `.a.yaml` |
| Títulos de opciones cortos y cajas en Title Case | ItemSemanticLab 1.7.0, EGAnetLab 1.0.1 | Revisar el panel | Revisión visual |
| Errores con `reject()`, no con `setVisible(FALSE)` | FiabilityLab (revisión del 2026-09-16) | Revisar | Prueba de errores |
| Descripción del módulo menor de 500 caracteres | ItemSemanticLab 1.7.0 | Comprobar y acortar | Conteo de caracteres |
| Versión igual en todos los archivos | EGAnetLab 1.0.4 y 1.0.5 | Comprobar en DESCRIPTION, 0000.yaml, .a.yaml, CITATION, .zenodo.json, README y NEWS | Búsqueda de la versión |
| `citation()` lee la versión de DESCRIPTION y cita el DOI | EGAnetLab 1.0.8, AssumptionsLab 1.8.1 | Revisar `inst/CITATION` | Prueba de la cita |
| `minApp` según los controles usados | AssumptionsLab 1.7.1, ItemSemanticLab 1.7.0 | Fijar según la decisión del punto 3 | Prueba en la versión mínima |
| Una prueba de regresión por observación (`test-audit.R`) | MokkenLab, EGAnetLab, ItemSemanticLab | Crear `tests/testthat/test-audit.R` con una prueba por cada punto de esta tabla | Ejecución de pruebas |
| Semilla que no altera el generador de R de la sesión | EGAnetLab 1.0.4 y 1.0.7, AssumptionsLab 1.7.1 | Comprobar que `.pl_rng_guard()` cubre todas las rutinas de remuestreo | Prueba del estado del generador |
| Interrupción con `.checkpoint()` | MokkenLab 1.0.1, EGAnetLab 1.0.7 | Ya aplicado (`.pl_is_restart()`) | Prueba existente |
| Exportación de gráficos con `setState()` / `image$state` | FiabilityLab | Ya aplicado según CLAUDE.md | Prueba de exportación |
| Ninguna función de R en las notas al usuario | MokkenLab 1.0.4 | Revisar notas de cSEM y lavaan | Búsqueda en textos |
| Textos traducibles completos | AssumptionsLab 1.8.1, EGAnetLab 1.0.1, MokkenLab 1.0.1 | **Diferido** (ver punto 2) | — |
| Guías y portada de la ayuda | ItemSemanticLab 1.7.0 | **Diferido** (ver punto 2) | — |

## 5. Hallazgos de la revisión de los resultados del PDF (jamovi 28.19.0.0)

- AVE de PERF: el valor 0.500 se marca como «menor de 0.50». Definir cuántos decimales se usan para el criterio y mostrarlos.
- Script de análisis: el comentario dice «Cronbach's alpha» y el código llama a `calculateRhoT()`. Verificar en la documentación de cSEM.
- Comparación de modelos: mostrar «No calculado» o un guion en lugar de un punto cuando no hay modelo competidor.
- Advertencia de HTMT: aparece cuando el límite superior bootstrap es de 0.90 o más (QUAL–PERF, 0.971). Ya existe; confirmar el texto.
- Bootstrap de 100 réplicas: la salida recomienda 2000 o más para un informe final. Revisar el texto y el valor por defecto.

## 6. Funciones nuevas que propone este plan

1. Diagrama interactivo con elemento Svg: resaltar al pasar el cursor y fijar al hacer clic (28.3).
2. Color por significación con el tema de jamovi: rutas y pesos con intervalo que no incluye el 0 se marcan con el color de acento; las demás son grises y discontinuas. Los asteriscos se mantienen.
3. Bloque de hallazgos principales, advertencias e incertidumbres, con texto del elemento Text (28.3).
4. Tabla de remuestras bootstrap: solicitadas, extraídas, admisibles, semilla, tamaño de bloque y nivel de confianza.
5. Exportación de diagramas en vectorial (28.3) y de resultados con la acción export (28.7).
6. Notas didácticas («lectura errónea frecuente») en cada sección, como en AssumptionsLab.
7. Veredicto del NCA con el techo CR-FDH y la indicación de cuándo usar CE-FDH.

## 7. Fases

| Fase | Contenido | Hecho cuando |
|---|---|---|
| 0 | Decidir `minApp` y las funciones de 28.x a incluir | Decisión registrada en este documento |
| 1 | Empaquetado: icono, `minApp`, versión, descripción, cita | `.jmo` con icono en jmvtools; versión igual en todos los archivos |
| 2 | Revisión de tablas: tipos numéricos, filas fijas, visibilidad, `enable:`, opción Explicaciones | Pruebas de tipo y de visibilidad pasan |
| 3 | Diagrama: color por significación, Svg interactivo, exportación vectorial | Revisión visual en jamovi 28.x |
| 4 | Interpretación: hallazgos, advertencias, incertidumbres, tabla de remuestras, veredicto NCA | Textos en `R/texts.R` con `.()` |
| 5 | Correcciones de la sección 5 | Cada corrección con su prueba |
| 6 | `test-audit.R` con una prueba por observación; `validation/` con cSEM 0.7.1 en CI | Todas las pruebas pasan |
| 7 | README, NEWS, CITATION, .zenodo.json con el DOI al publicar | Release 1.3.0 publicado |

## 8. Riesgos

- Las versiones de jamovi 28.x se tomaron de un resumen de la página para desarrolladores. Antes de fijar `minApp`, comprobar cada versión en la documentación original.
- El elemento Svg y la interactividad no se han probado en PLSsemLab.
- Guardar puntuaciones como variables de salida depende de la guía de variables de salida, que todavía no se ha leído.

## 9. Estado

- **Fase 1 (empaquetado), hecha en la rama `v1.3-plan` sin confirmar:** `icon:` y el PNG eliminados; `minApp` 28.14.0 (antes 1.0.8); versión 1.3.0 en DESCRIPTION, 0000.yaml y plssem.a.yaml; `tools/add_menu_icons.R` añadido; `build_logo.py` ya no genera el PNG; NEWS con la entrada 1.3.0; `tests/testthat/test-packaging.R` añadido.
- **Pendiente de la fase 1:** ejecutar `test-packaging.R` con R (no disponible en este entorno); compilar el .jmo con jmvtools y comprobar el icono; revisar la fecha `date:` de 0000.yaml; actualizar README, CITATION.cff y .zenodo.json al publicar la 1.3.0 con su DOI.

## 10. Fase 2 (revisión de tablas y visibilidad): inicio

Decisiones tomadas el 2026-12-21:
- **Secciones que no aplican:** regla ItemSemanticLab. Se ocultan solo las que no aplican al modelo, con la visibilidad declarada en `.r.yaml`. Si un análisis falla de verdad, la tabla se mantiene con el motivo. Esto sustituye la regla de 0.7.7 («nada se oculta»).
- **Opción «Explicaciones»:** activada por defecto. Desmarcarla oculta la introducción y las guías; la interpretación aplicada a los resultados del usuario siempre se mantiene.

Inventario al inicio de la fase:
- `enable:` ya existe en `plssem.u.yaml` (10 usos o más). Las opciones de la sección de rutas y de IPMA y NCA ya dependen de su casilla. Corrige el punto anterior: no faltaba `enable:` en general, solo revisar las casillas de gráficos.
- `setVisible` / `visible` aparece unas 94 veces en `R/plssem.h.R`; hay que revisarlas contra la regla de ocultar solo lo que no aplica.
- Hay 31 tablas en `plssem.r.yaml`; hay que comprobar cuáles tienen filas fijas en `.init()` y cuáles tienen columnas numéricas con texto.
- No existe la opción Explicaciones en `plssem.a.yaml` ni en `plssem.u.yaml`.
- R no está disponible en este entorno: `apt` no tiene `r-base-core`. Las pruebas se ejecutan en CI (`cross-platform-tests` y `jamovi-check`) después de cada subida.

## 11. Fase 2: estado (2026-12-21)

Hecho en la rama `v1.3-plan`:
- Opción Explicaciones (activada por defecto) y visibilidad de la introducción y de las guías declarada en `plssem.r.yaml`. Envoltorio `R/plssem.h.R` editado a mano porque el compilador de jamovi no es accesible desde el CI.
- **Números en columnas numéricas:** la raya escrita en columnas numéricas (semilla y tamaño de bloque del jackknife, Directo de la mediación, columnas del modelo competidor) pasa a celda vacía con nota. La raya queda solo en columnas de texto (significación del NCA, modelo preferido). Traducciones en `es.po` y `es.json`.
- **Filas fijas:** comprobado. Las tablas con filas conocidas por las opciones ya se crean en `.init()` (medida, fiabilidad, HTMT, Fornell-Larcker, VIF, rutas, R², f², efectos, mediación, ajuste, PLSpredict, CVPAT, comparación, IPMA, NCA). Los grupos del multigrupo salen de los niveles del factor, con la prueba de cabecera vacía que ya existe.

Pendiente de la fase 2: revisar los títulos de las opciones del panel (Title Case y longitud) y `reject()` frente a ocultar en los fallos. Pendiente del equipo: regenerar los envoltorios con el compilador cuando vuelva a ser accesible, y comprobar que coinciden con la edición a mano.

## 12. Observaciones de los módulos hermanos: cierre (2026-12-21)

Se compararon con el código todas las observaciones de la tabla del punto 4. Lo que faltaba está aplicado, con una prueba por observación en `test-audit.R`, y comprobado en jamovi 28.21 (detalle en `NEWS.md`).

- **Envoltorio regenerado con el compilador de jamovi**: coincide con la edición a mano anterior. `es.json` se regeneró desde `es.po`.
- **Regla de visibilidad**: desde R solo se oculta. `setVisible(TRUE)` sustituye la condición de `plssem.r.yaml`.
- **Diferido por decisión de Archie**: las observaciones del panel de ayuda, hasta que el panel esté disponible, y las frases traducibles completas.

## 13. Fase 4 (interpretación): estado (2026-12-21)

Hecho: lectura inicial, hallazgos, advertencias e incertidumbres con nombres, lectura de la tabla de remuestras, veredicto del NCA con la otra línea de techo y notas de «lectura errónea frecuente» (detalle en `NEWS.md`, funciones en `R/findings.R`, pruebas en `test-findings.R`).

De la fase 5 quedan resueltos con esto: el umbral de la AVE (los umbrales se comparan con el valor de tres decimales que se muestra), el comentario de `calculateRhoT()` (fiabilidad tau-equivalente, es decir, alfa de Cronbach) y el texto sobre el número de réplicas (10000 para informar; el valor por defecto sigue en 2000).

Reglas prácticas propias del módulo, declaradas como tales en el informe: 90 % de réplicas admisibles y 10 valores distintos o menos como «pocos niveles» en el NCA.

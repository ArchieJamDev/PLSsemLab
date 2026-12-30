<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="docs/logo/plssemlab-logo-dark.svg">
    <img src="docs/logo/plssemlab-logo.svg" alt="PLSsemLab" width="560">
  </picture>
</p>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/badge/License-GPLv3-blue.svg" alt="License: GPL v3"></a>
  <a href="https://github.com/ArchieJamDev/PLSsemLab/releases"><img src="https://img.shields.io/github/v/release/ArchieJamDev/PLSsemLab?label=release&color=4A86E0" alt="Release"></a>
  <a href="https://doi.org/10.5281/zenodo.24259622"><img src="https://zenodo.org/badge/DOI/10.5281/zenodo.24259622.svg" alt="DOI (all versions, resolves to the latest)"></a>
  <img src="https://img.shields.io/badge/cSEM-%E2%89%A5%200.7.1-E6AC40" alt="cSEM ≥ 0.7.1">
  <img src="https://img.shields.io/badge/jamovi-%E2%89%A5%2028.14-4A86E0" alt="jamovi ≥ 28.14">
  <img src="https://img.shields.io/badge/jamovi%20Library-available-6B9DE8" alt="Available in the jamovi Library">
  <a href="https://github.com/ArchieJamDev/PLSsemLab/actions/workflows/jamovi-check.yml"><img src="https://github.com/ArchieJamDev/PLSsemLab/actions/workflows/jamovi-check.yml/badge.svg" alt="CI"></a>
  <img src="https://komarev.com/ghpvc/?username=ArchieJamDev-PLSsemLab&label=views&color=lightgrey&style=flat" alt="Views">
</p>

A jamovi module for partial least squares structural equation modeling
(PLS-SEM) with the cSEM R package, with guided interpretation: every result says what happened,
why, what it means and what to do next, in English and Spanish.

<p align="center">
  <img src="docs/screenshots/demo.gif" width="100%" alt="PLSsemLab demo">
</p>

<details>
<summary><strong>Screenshots</strong></summary>

<p align="center">
  <img src="docs/screenshots/model-boxes.png" width="90%" alt="Model built from boxes, with the findings">
</p>
<p align="center">
  <img src="docs/screenshots/measurement-higher-order.png" width="90%" alt="Higher-order constructs and measurement model table">
</p>
<p align="center">
  <img src="docs/screenshots/estimation-prediction.png" width="90%" alt="Estimation, bootstrap, model fit, prediction and ceiling plots">
</p>
<p align="center">
  <img src="docs/screenshots/structural-ipma-nca.png" width="90%" alt="Path diagram, importance-performance map, NCA and multigroup options">
</p>
<p align="center">
  <img src="docs/screenshots/diagram-loadings.png" width="90%" alt="Path diagram layout and loadings plot">
</p>

</details>

## What it does

- **Models built from boxes**, no syntax: reflective and formative
  constructs, structural paths, higher-order constructs and interactions,
  with a validator that explains each modeling mistake.
- **Estimators:** PLS and consistent PLS (PLSc), with the PLS-PM, GSCA,
  SUMCORR, MAXVAR, PCA or unit-weight approaches; continuous or ordinal
  indicators (polychoric correlations); Mardia's multivariate normality;
  construct scores saved to the data set.
- **Measurement model:** Cronbach's alpha, rho_A, rho_C, AVE, HTMT and HTMT2
  with bootstrap intervals, Fornell-Larcker, indicator VIF, loadings and
  weights.
- **Structural model:** paths, R², f², VIF, direct, indirect and total
  effects; bootstrap in blocks (or jackknife) with intervals for every
  measure, cancellable and with a visible seed; path diagram, loadings and
  HTMT plots.
- **Higher-order constructs** (disjoint two-stage approach by default; cSEM's
  second-order routine as an option) and **two-way interactions** with simple
  effects, floodlight and Johnson-Neyman.
- **Overall model fit:** bootstrap test with SRMR, d_G, d_L and d_ML for the
  estimated and the saturated model, with decision and reading.
- **Prediction and more:** PLSpredict (with an extra benchmark from another
  weighting approach), CVPAT (against the indicator average, a linear model,
  a competing model and that benchmark), the side-by-side comparison of the
  main and a competing model (BIC, GM and other criteria), mediation with
  specific indirect effects, and the importance-performance map (IPMA).
- **Necessary condition analysis (NCA)** combined with PLS-SEM: CE-FDH and
  CR-FDH effect sizes with permutation tests, bottleneck tables, ceiling
  plots and the combined must-have / should-have reading of each path.
- **Multigroup analysis:** MICOM (steps 1-3), measurement invariance of the
  reflective constructs as common factors (configural, metric and scalar
  multigroup CFA with lavaan) and path differences (permutation test and
  PLS-MGA).
- **Interpretation:** key findings, warnings, uncertainties and the most
  frequent misreading of each section, applied to your own results.
- **Reproducibility:** the equivalent R code of every analysis.

## New in 1.3.2

The latest version: a new map and corrections from jamovi's audit of 1.3.1. The
estimates do not change.

- **Combined importance-performance map (cIPMA):** importance, performance and
  necessity on one map (Hauff et al., 2024), with the level each construct needs
  for the target you set and the percentage of cases below it.
- **Saved scores of higher-order constructs:** their columns were missing. If
  you saved the scores of such a model, save them again.
- **IPMA and NCA plots** keep their place when a setting is not valid, and the
  report says why they are empty.
- **Help texts:** one option, off by default, for every fixed text of the
  report. It replaces *Explanations* and *How to read each table*.
- **Options panel:** *Model Comparison* has its own box, and the settings of the
  path diagram are directly in *Plots*.

## New in 1.3.1

Corrections to 1.3.0.

- **Negative relationships.** With constructs that correlate negatively, the
  bootstrap bound of the HTMT kept its sign and the pair always looked distinct.
  If your model has such pairs, check their discriminant validity again. IPMA and
  NCA no longer recommend raising a construct that lowers the outcome.
- **Path diagram:** the indicators always point outward and no path runs over
  them.
- **Milder readings:** no IPMA priority for a performance within 1 point of the
  mean, and a warning when MICOM has too few permutations to decide.
- **Limits:** a number of resamples below the minimum leaves out only its own
  section, with the reason, instead of the whole report.
- The equivalent R code is no longer cut in the PDF export.

## New in 1.3.0

The estimates do not change; what changes is how they are read and drawn.

- **Can the paths be interpreted?** *Key Findings* opens with the answer (not
  yet, with caution or yes) and the criteria behind it.
- **Uncertainties by name:** the paths close to the limit of their interval,
  the size of path the sample can detect, the borderline HTMT pairs and the
  NCA verdicts that depend on the ceiling line.
- **Path diagram:** optional color for the significant paths, line width that
  follows the coefficient, three decimals by default and more room between the
  indicators and their construct.
- **No empty tables or plots:** what cannot apply to the model is hidden, and a
  notice says why and what to change.
- **Explanations option:** switch off the introduction and the guides for a
  compact report; the interpretation of your results stays.
- **jamovi 28.14 or later** is required. The module's menu icon shows from
  jamovi 28.21.

[NEWS.md](NEWS.md) has the full list.

## Install

PLSsemLab is in the official jamovi Library. In jamovi,
open **Modules** (the **+** at the right of the Analyses ribbon) ›
**jamovi library**, find **PLSsemLab** and click **Install**. The Library
may carry an earlier version than the latest release on GitHub (1.3.2, which
needs jamovi 28.14 or later); the
[release notes](NEWS.md) list what changed in each version.

**Windows, from a release file:** download `PLSsemLab_<version>_win64.jmo`
from the [latest release](https://github.com/ArchieJamDev/PLSsemLab/releases/latest)
and, in jamovi, open **⋮ › Modules › Install from file**. A `.jmo` only loads
in the jamovi (R version) it was built for. After installing over an earlier
version, restart jamovi: until then it keeps running the previous code.

**Any system, from source:** with jamovi installed, clone this repository
and, in R, from its folder:

```r
install.packages("jmvtools", repos = c("https://repo.jamovi.org", "https://cloud.r-project.org"))
jmvtools::install()
```

Then open a bundled dataset in jamovi (Open > Data Library > PLS-SEM Lab)
and run *PLS-SEM Lab > PLS-SEM*.

## Datasets

Four datasets ship with the module (Open > Data Library > PLS-SEM Lab):

- **Corporate reputation** (n = 344), the example of Hair et al.'s PLS-SEM
  primer: reflective and formative constructs, missing answers, service type
  for a multigroup analysis.
- **Customer satisfaction index ECSI** (n = 250): image, expectation,
  quality, value, satisfaction and loyalty; a moderation and PLSc.
- **Bank customers** (n = 675, Damberg, 2023, CC BY 4.0): four formative and
  five reflective constructs with demographics.
- **Learning data** (n = 600, simulated, CC0): a known population model in
  which every option has something to show: a higher-order construct, a
  moderation, a mediation, a difference between sectors and none between
  regions, the importance-performance map and missing answers.

`data/README.md` gives the source and licence of each one and a table of
which dataset and model to use to try each option.

## Documentation

- [Manual and worked examples](https://imetric.es/index.php/en/plssemlab) on
  imetric.es.
- `docs/DESIGN.md` — the design (in Spanish): engine, interface,
  architecture and validation.
- `ARCHITECTURE.md`, `DEVELOPER_GUIDE.md`, `CODE_STYLE.md`, `CONTRIBUTING.md`
  — the suite's rules, adapted to PLS-SEM with cSEM.
- `docs/Bibliography.md` — APA 7th edition references.
- `experiments/design-v1/` — reproducible R scripts with the evidence behind
  each design decision.
- `NEWS.md` — changes in each version.

## Citation

If you use PLSsemLab, please cite it:

> Chacón Chacón, A. D. L. (2026). *PLSsemLab: A jamovi module for partial
> least squares structural equation modeling* (Version 1.3.2) [Computer
> software]. Zenodo. https://doi.org/10.5281/zenodo.24259622

That is the general DOI: it covers all versions and always resolves to the
latest one. Each version also has its own DOI, listed on that Zenodo page.

The metadata are also in `CITATION.cff` (GitHub's *Cite this repository*
button). Please cite cSEM and the methods you
report as listed in `docs/Bibliography.md`.

---

# PLSsemLab (ES)

Un módulo de jamovi para modelos de ecuaciones estructurales por mínimos
cuadrados parciales (PLS-SEM) con el paquete cSEM de R, con interpretación guiada: cada resultado
dice qué pasó, por qué, qué significa y qué hacer después, en español e
inglés.

**Qué hace:** modelos armados con cajas, sin sintaxis; PLS y PLS consistente,
con los enfoques de ponderación PLS-PM, GSCA, SUMCORR, MAXVAR, PCA o pesos
unitarios; normalidad multivariada de Mardia; puntuaciones guardadas en los
datos; bootstrap o jackknife; comparación lado a lado con un modelo
competidor; fiabilidad y validez (HTMT con intervalos bootstrap); modelo estructural con
bootstrap por bloques; constructos de orden superior e interacciones con
pendientes simples y Johnson-Neyman; ajuste global por bootstrap (SRMR, d_G,
d_L, d_ML); PLSpredict, CVPAT, mediación, IPMA, análisis de condición necesaria
(NCA) combinado con PLS-SEM y análisis multigrupo (MICOM, invarianza
configural, métrica y escalar de los constructos reflectivos con un AFC
multigrupo, PLS-MGA y prueba de permutación); y el código R equivalente de
cada análisis.

**Novedades de la 1.3.2, la última versión:** un mapa nuevo y correcciones de la
auditoría de jamovi a la 1.3.1. Las estimaciones no cambian.

- **Mapa importancia-desempeño combinado (cIPMA):** importancia, desempeño y
  necesidad en un solo mapa (Hauff et al., 2024), con el nivel que necesita cada
  constructo para el objetivo que usted fija y el porcentaje de casos por debajo.
- **Puntuaciones guardadas de los constructos de orden superior:** faltaban sus
  columnas. Si guardó las puntuaciones de un modelo así, guárdelas de nuevo.
- **Gráficos del IPMA y del NCA:** conservan su lugar cuando un ajuste no es
  válido, y el informe dice por qué están vacíos.
- **Ayudas:** una sola opción, desactivada por defecto, para todos los textos
  fijos del informe. Sustituye a *Explicaciones* y a las guías de lectura.
- **Panel de opciones:** la comparación de modelos tiene su propia caja, y los
  ajustes del diagrama de rutas están directamente en los gráficos.

**Novedades de la 1.3.1:** correcciones a la 1.3.0.

- **Relaciones negativas.** Con constructos que se correlacionan en negativo, el
  límite bootstrap del HTMT conservaba el signo y el par siempre parecía
  distinto. Si su modelo tiene pares así, revise de nuevo su validez
  discriminante. El IPMA y el NCA ya no recomiendan subir un constructo que baja
  el resultado.
- **Diagrama de rutas:** los indicadores siempre apuntan hacia fuera y ninguna
  ruta pasa por encima de ellos.
- **Lecturas más prudentes:** sin prioridad en el IPMA cuando el desempeño está a
  menos de 1 punto de la media, y un aviso cuando MICOM tiene muy pocas
  permutaciones para decidir.
- **Límites:** un número de réplicas menor que el mínimo deja fuera solo su
  sección, con el motivo, y no todo el informe.
- El código R equivalente ya no sale cortado al exportar a PDF.

**Novedades de la 1.3.0:** las estimaciones no cambian;
cambia cómo se leen y se dibujan.

- **¿Se pueden interpretar las rutas?** Los hallazgos clave abren con la
  respuesta (todavía no, con cautela o sí) y los criterios que la sostienen.
- **Incertidumbres con nombre:** las rutas cercanas al límite de su intervalo,
  el tamaño de ruta que la muestra puede detectar, los pares HTMT dudosos y los
  veredictos del NCA que dependen de la línea de techo.
- **Diagrama de rutas:** color opcional para las rutas significativas, grosor
  de línea acorde con el coeficiente, tres decimales por defecto y más espacio
  entre los indicadores y su constructo.
- **Sin tablas ni gráficos vacíos:** lo que no puede aplicarse al modelo se
  oculta, y un aviso dice por qué y qué cambiar.
- **Opción Explicaciones:** permite quitar la introducción y las guías para un
  informe compacto; la interpretación de los resultados se mantiene.
- **Requiere jamovi 28.14 o posterior.** El icono del módulo en el menú se ve
  desde jamovi 28.21.

La lista completa está en [NEWS.md](NEWS.md) (en inglés).

**Instalación:** PLSsemLab está en la biblioteca oficial de jamovi, que puede
tener una versión anterior a la última de GitHub (la 1.3.2). En jamovi, abrir **Módulos** (el **+** a la derecha de la
cinta de Análisis) › **jamovi library**, buscar **PLSsemLab** y pulsar
**Instalar**. También se puede instalar en Windows descargando
`PLSsemLab_<versión>_win64.jmo` de la
[última versión](https://github.com/ArchieJamDev/PLSsemLab/releases/latest)
y abriéndolo en jamovi con **⋮ › Módulos › Instalar desde archivo**.
Al instalar encima de una versión anterior, hay que reiniciar jamovi: hasta
entonces sigue ejecutando el código previo. La 1.3.2 requiere jamovi 28.14 o
posterior.

**Conjuntos de datos:** el módulo incluye cuatro (Abrir > Biblioteca de
datos > PLS-SEM Lab): reputación corporativa (Hair et al.), índice de
satisfacción ECSI, clientes de bancos (Damberg, 2023) y unos datos simulados
para aprender, con un modelo poblacional conocido en el que cada opción
tiene algo que mostrar. `data/README.md` indica la fuente, la licencia y qué
conjunto usar para probar cada opción.

**Manual y ejemplos resueltos:** en
[imetric.es](https://imetric.es/index.php/en/plssemlab).

**Cita:** Chacón Chacón, A. D. L. (2026). *PLSsemLab: A jamovi module for
partial least squares structural equation modeling* (Versión 1.3.2)
[Software]. Zenodo. https://doi.org/10.5281/zenodo.24259622 (DOI general: abarca
todas las versiones y siempre apunta a la última; cada versión tiene además su
propio DOI en esa página). Cite también cSEM y los métodos que reporte según `docs/Bibliography.md`.

## License

GNU General Public License v3.0 or later.

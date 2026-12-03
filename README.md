# Magíster en Sociología — Tesis (SOL3081)

Repositorio de mi tesis de magíster, desarrollada en el marco del curso **SOL3081**. Contiene las presentaciones asociadas al desarrollo de la tesis y el material de replicación.

## Fuentes intergeneracionales de homogeneidad y segregación ocupacional: origen, destino y cercanía del vínculo en las redes de contacto de Santiago de Chile

**Autor:** Ignacio Zavala Aránguiz · **Profesor guía:** Mauricio Bucca · **Co-guía:** Gabriel Otero
**Comisión:** Mauricio Bucca, Andrea Canales, Tania Hutt

### Resumen

Las redes personales son un mecanismo por el que se reproduce la desigualdad, pero la literatura sobre su composición socioeconómica se ha anclado casi siempre en la posición actual de las personas, sin considerar el origen social ni la cercanía del vínculo. Esta tesis pregunta en qué medida las posiciones de origen y de destino se asocian con la homogeneidad y la segregación ocupacional de las redes de contacto en Santiago, y cómo varía esta relación entre lazos cercanos y conocidos. Se usan datos de la Encuesta Social de Clase, Redes y Actitudes Políticas 2025, con 1.121 adultos de la Región Metropolitana y un generador de posiciones de 27 ocupaciones. Se estima el *Covariate Model* para datos relacionales agregados (Baum, 2025), con distancias de estatus ocupacional (ISEI) respecto del origen y del destino, por separado para lazos cercanos y conocidos. Los contactos disminuyen con la distancia a ambas posiciones (−17% y −12% por cada 10 puntos de ISEI en lazos cercanos), y el origen conserva cerca de tres cuartos de su gradiente al controlar por el destino. Las covariables explican alrededor de 23% de la segregación del acceso a las ocupaciones en lazos cercanos y 10% en conocidos, sobre todo en la parte alta de la jerarquía. La tesis distingue así la homogeneidad de la segregación y muestra que el origen social deja una huella propia en las redes, más allá de la posición alcanzada.

**Palabras clave:** redes personales; homofilia; segregación; movilidad intergeneracional; datos relacionales agregados; Chile.

---

## Material de replicación

La carpeta [`replicacion_tesis`](replicacion_tesis/) contiene el código y los resultados para reproducir las estimaciones, tablas y figuras de la tesis y de las secciones S5 y S7 del material suplementario. Su [README](replicacion_tesis/README.md) detalla el orden de las carpetas, cómo correr cada script y cuánto demora.

```
replicacion_tesis/
├── 00_inputs/       Insumos (CASEN 2024 y correspondencia de ocupaciones)
├── 01_scripts/      Limpieza, estimación en Stan, tablas y figuras, y material suplementario
└── 03_outputs/      Ajustes, tablas, archivos LaTeX y figuras
```

La base de la encuesta no se publica, por lo que los scripts requieren que quien replique tenga acceso a ella. Los modelos se estiman con Stan (`cmdstanr`); los 18 modelos principales demoran alrededor de 3 horas en un computador de 4 núcleos.

---

## Presentaciones

[Presentación 1 Sesión 19/08](https://izavalaaranguiz.github.io/mgtesis_sol3081/presentaciones/presentacion_1/pres_c1_tesis.html)

[Presentación 2 Sesión 07/10](https://izavalaaranguiz.github.io/mgtesis_sol3081/presentaciones/presentacion_2/pres_c2_tesis.html)

## Presentaciones en conferencias

- (con Gabriel Otero) **"Intergenerational sources of homogeneity and occupational segregation in contact networks. Origin, destination and tie closeness in Santiago, Chile"**
Presentado en *Second Conference ECINEQ–LAC Meeting*, 28-29 Octubre 2026, Montevideo.
    - [Presentación ECINEQ-LAC 29/10](https://izavalaaranguiz.github.io/mgtesis_sol3081/presentaciones/presentacion_ecineq/pres_ecineq_tesis_v2_abs.html)

## Autor

Ignacio Zavala Aránguiz — Magíster en Sociología, 2026.

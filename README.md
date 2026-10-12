# Israel 2026: mapa descriptivo de la competencia partidista

Lan (ITAM), Instituciones Políticas Comparadas. Elección de la Knéset del 27 de octubre de 2026.

Mapa descriptivo en dos ejes (Schofield y Sened, 2005, uso semicuantitativo): posiciones ordinales de −2 a +2 tomadas de fuentes de 2025 a octubre de 2026, tamaño según encuestas y una red de vetos entre líderes. No hay estimación de modelos ni inferencia: solo conteos, sumas y posiciones.

## Figuras

| | |
|---|---|
| ![Fig. 1](output/fig1_mapa_seguridad_religion.png) | ![Fig. 2](output/fig2_mapa_netanyahu_reforma.png) |
| ![Fig. 3](output/fig3_matriz_posiciones.png) | ![Fig. 4](output/fig4_red_vetos.png) |

## Cómo reproducirlo

```
git clone git@github.com:Lanmariano/Proyecto-IPC1.git
```

Requiere R 4.2 o posterior (Windows, macOS o Linux). El script instala los paquetes que falten: here, tidyverse, ggrepel, ggraph, igraph, scales, patchwork y ragg.

**En RStudio:** abrir `codigo-reporte.Rproj`, luego abrir `israel_2026_completo.R` y presionar **Source**.

**En una terminal**, ubicada en esta carpeta:

```
Rscript israel_2026_completo.R
```

Las rutas se resuelven con el paquete `here` a partir de esta carpeta, así que no hay que cambiar ninguna ruta. Tarda menos de un minuto.

## Contenido

| Ruta | Qué es |
|---|---|
| `israel_2026_completo.R` | Script único: validación de datos, figuras y tablas |
| `Datos/` | CSV de entrada y documentación (`LEEME.md`, `codebook.csv`, `fuentes.csv`); el script no los modifica |
| `output/` | Resultados ya generados; se sobrescriben al correr el script |

## Qué produce (`output/`)

| Archivo | Contenido |
|---|---|
| `fig1_mapa_seguridad_religion.png` | Eje A (seguridad) × eje B (religión–Estado); tamaño según Maariv/Lazar |
| `fig1b_mapa_seguridad_religion_N12.png` | La misma figura con la encuesta N12/Midgam (sensibilidad) |
| `fig2_mapa_netanyahu_reforma.png` | Eje C (actitud hacia Netanyahu) × eje D (reforma judicial) |
| `fig3_matriz_posiciones.png` | Qué se sabe de cada partido en cada eje, con celdas sin dato y nivel de confianza |
| `fig4_red_vetos.png` | Red dirigida de vetos y respaldos entre líderes |
| `party_summary.csv` | Una fila por partido: bloque, posiciones A–D, escaños por encuesta, vetos emitidos y recibidos |
| `veto_edges_resolved.csv` | Cada veto resuelto a líder emisor → líder objetivo |
| `vetos_no_grafo.csv` | Vetos que no se dibujan (condiciones de política, grupos, demanda de cartera) |
| `veto_conteos.csv` | Conteos de vetos por tipo, por a qué apuntan y por persona objetivo |

## Reglas de datos

- Solo datos de 2025 a octubre de 2026. Un valor faltante queda como "sin dato" y no se imputa.
- Antes de dibujar, el script imprime un reporte de validación PASS/FAIL/WARN (conteos de filas, llaves, formato de posiciones, sumas de escaños por bloque y por encuesta). Si algo falla, se detiene sin generar figuras.
- Las posiciones son ordinales. Cuando dos partidos tienen la misma posición, se separan en un círculo pequeño alrededor de la coordenada real; el desplazamiento es solo visual.
- Un veto dirigido a un partido se asigna a su líder principal (Likud → Netanyahu, B'Yachad → Bennett, UTJ → Asher, Reservistas → Hendel).

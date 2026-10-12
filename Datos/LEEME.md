# Datos del proyecto Israel (parcial) — LEEME

Periodo: 2025 a octubre de 2026. Codificación: UTF-8, separador coma. En R: `readr::read_csv()` (si usas `read.csv()`, añade `encoding = "UTF-8"`).

| Archivo | Qué contiene | Llaves |
|---|---|---|
| nodos_partidos.csv | 14 partidos: líder, escaños (mín–máx), bloque, listas y acuerdos | partido_id |
| nodos_lideres.csv | 16 líderes (columna nucleo_10 marca los 10 principales) | leader_id, partido_id |
| posiciones_variables.csv | Posición de cada partido en A, B, C, D (escala en codebook) | partido_id + variable |
| aristas_partidos.csv | Relaciones partido–partido con signo y tipo de veto; capas veto_coalicion y electoral | partido_1_id, partido_2_id |
| vetos_lideres.csv | Vetos desde líderes, con columna apunta_a (persona, partido, política, grupo, mixto) | emisor_id, objetivo_id |
| codebook.csv | Escalas, signos, tipos de veto, niveles de confianza | |
| fuentes.csv | Todas las fuentes con URL, origen y observación | source_id |
| literatura.csv | Literatura en APA 7 con estado de verificación | |
| hallazgos_hebreo.csv | Hallazgos de la segunda pasada en prensa hebrea (H01–H08), con fecha, medio y confianza | |
| encuestas_escanos.csv | Escaños por partido en Maariv/Lazar (7–8 oct 2026) y N12/Midgam (5 oct 2026); cada encuesta suma 120; usar para el tamaño de burbujas, NO sumar escanos_min/max de nodos_partidos | encuesta, partido_id |

Reglas: las celdas vacías con estado "sin_dato" NO se rellenan con datos anteriores a 2025. Confianza A = oficial o revisado por pares; B = prensa seria; C = fuente única o anónima. La fuente de cada fila es el medio y la fecha; el enlace está en fuentes.csv.

Advertencias: las posiciones en D salen en buena parte de un solo cuestionario de Ynet (22-sep-2026); las encuestas de i24NEWS/Direct Polls dan 4 a 6 escaños más al Likud; Haaretz solo se vio en snippet; solo hay un fragmento en hebreo. Actualizar después del 16 y el 23 de octubre.

Actualización 2026-10-12 (investigación completa de huecos): UTJ encabezada por Yaakov Asher (L17); ejes A y B completados donde hubo evidencia 2025–26; vetos V25–V31 añadidos; encuestas Maariv/N12 verificadas (H10, H11). UTJ en A es +1 "dividido" (Agudat +1 / Degel 0). Lista Conjunta en B es NO COMPARABLE (antimilitarismo). Las celdas sin evidencia siguen como sin_dato.

# Prompts principales y verificación: E3 Parte B

**Herramienta de IA:** Claude (Anthropic), en la app de escritorio, con acceso a mi carpeta del examen y a las de mis desafíos 4, 5 y 6.

## Prompt 1: armar la herramienta

> "Necesito que me ayudes a hacer el examen de programación en finanzas. Te adjunté la carpeta que necesitas con el enunciado y los archivos."

**Lo que hizo la IA:**

- Leyó el enunciado del E3 y vio que las métricas se definen "igual que en el D4, D5 y D6".
- Pidió acceso a mis carpetas de los desafíos y leyó los tres enunciados y mis programas `desafio4.R`, `desafio5.R` y `desafio6.R`.
- Propuso `herramienta_E3.R`, que reutiliza mi código, lee los datos una sola vez y recibe 3 argumentos.

**Lo que verifiqué:**

- Que cada métrica use los parámetros de su propio desafío. El D4 parte el 2015-06-01 con α = 0,975. El D5 corta en la fecha de valoración 2023-09-29. El D6 parte el 2016-01-04 y estima hasta el 2022-09-30.
- Que el resultado sea idéntico al de mis programas originales corridos sobre la base del examen: 91 métricas, con una diferencia relativa máxima de 4·10⁻¹³.
- Que funcione con otro RUT y con los 60 RUT del archivo.
- Que `probar_mi_E3.R` pase las 15 pruebas.

## Prompt 2: verificación independiente

> (Pedida como parte de la tarea) "Reimplementa las 30 métricas en Python sin usar el código de R y compáralas."

**Lo que hizo la IA:** escribió `verificacion/verificar_E3.py` con pandas, scipy y statsmodels.

**Lo que verifiqué:**

- Que las 30 coincidan, con una diferencia relativa máxima de 6·10⁻¹⁰.
- Que el Newey–West de statsmodels esté sin corrección por grados de libertad (`use_correction=False`), como pide el D6. Si no, el t del alfa no coincide.
- Que la grilla del GARCH en Python también elija α = 0,01 y β = 0,50. Lo importante es que lo confirma una segunda implementación, no solo mi código.

## Prompt 3: LEEME y memo

> "Redacta el LEEME.md y un memo de una página para el comité con las cifras de mi cartera."

**Lo que verifiqué:** que cada cifra del memo esté en `resultados_E3.csv` o en `resultados_D4/D5/D6.csv` de mi corrida, y que las recomendaciones sean las que yo defiendo.

## Errores o debilidades que encontré en lo que propuso la IA

<!-- Josefa: completa esta sección con lo que tú misma revisaste. Abajo van los candidatos que salieron en la sesión. -->

1. **Filas de precios sin emisor.** Mi `desafio4.R` (hecho con ayuda de IA) no descartaba las filas cuyo ticker no tenía un emisor vigente. `data.table` las agrupaba todas como un solo "emisor NA" y eso podía contaminar el índice de mercado. Mi D6 ya lo corregía y la herramienta usa esa versión. En la base del E3 no hay filas así (`FILAS_SIN_EMISOR = 0`), así que no cambia las cifras.
2. **El umbral de 0,25 para detectar porcentajes** en `tasas_mercado.csv` funciona con estos datos, pero falla si una tasa en porcentaje es menor que 0,25 %. Quedó declarado como limitación en el LEEME.

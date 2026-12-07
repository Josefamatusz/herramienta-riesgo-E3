# Herramienta de riesgo E3: Programación en Finanzas (FIN443, UAI)

**Autora:** Josefa Matus Zumarán · **GitHub:** Josefamatusz

Una herramienta que, con **un solo comando**, toma bases de mercado crudas (dos bolsas, tipo de cambio, eventos corporativos, salidas de bolsa, tasas, bonos y T-bill) y una cartera de 20 emisores, y entrega 30 métricas de riesgo, cobertura y desempeño. Une los desafíos 4, 5 y 6 del curso en un solo programa.

## Qué preguntas responde

1. **¿Cuánto puede perder la cartera en un día malo?** Calcula el VaR y el ES histórico y normal, hace el backtest del VaR (Kupiec y Christoffersen) y calcula la beta contra el índice de mercado (pieza D4).
2. **¿Conviene cubrirla, y cuánto riesgo de tasas tiene la cartera de bonos?** Ajusta una curva Nelson–Siegel–Svensson y valora una put Black–Scholes–Merton (con su delta) y un collar de costo cero. Calcula el valor, la duración y la convexidad de los bonos, y cuánto pierden con un alza de tasas (pieza D5).
3. **¿El retorno es habilidad o suerte, y qué modelo de volatilidad pronostica mejor?** Calcula el t clásico y el de Newey–West del exceso de retorno, el alfa contra el mercado, un GARCH(1,1) estimado y la comparación fuera de muestra con QLIKE (pieza D6).

## Instalación

- **R ≥ 4.1** (probado con R 4.3.3).
- El paquete **data.table**. Si falta, el programa lo instala solo; también puede instalarlo a mano con `install.packages("data.table")`.
- Opcional, solo para la verificación independiente: **Python 3** con `pandas`, `numpy`, `scipy` y `statsmodels`.

## Cómo se ejecuta

Abra una terminal en la carpeta del repositorio:

```
Rscript herramienta_E3.R <carpeta_datos> <RUT> <carpeta_salida>
```

Ejemplo, con la base descomprimida en `../base_E3`:

```
Rscript herramienta_E3.R ../base_E3 21724656-3 salida
```

- `<carpeta_datos>` es la carpeta con los archivos de `base_E3.zip` descomprimidos (sin subcarpetas). El programa solo la lee, nunca la modifica.
- `<RUT>` es un RUT de `carteras_E3.csv`. Acepta el RUT con o sin puntos.
- `<carpeta_salida>` se crea si no existe.

La herramienta tarda unos segundos en un computador normal y no usa rutas fijas.

## Datos que necesita (en `<carpeta_datos>`)

| Archivo | Uso |
|---|---|
| `maestro_emisores.csv`, `precios_SCL.csv`, `precios_NYC.csv`, `tipo_cambio.csv`, `eventos_corporativos.csv`, `salidas_de_bolsa.csv`, `parametros_riesgo.csv` | Lector de datos crudos y riesgo (D4) |
| `tasas_mercado.csv`, `bonos_fondo.csv`, `parametros_D5.csv` | Curva, opciones y bonos (D5) |
| `tbill_3m.csv`, `parametros_D6.csv` | Tasa libre de riesgo, habilidad y volatilidad (D6) |
| `carteras_E3.csv` | La cartera de cada RUT |

Los datos del curso **no** están en este repositorio.

## Qué produce (en `<carpeta_salida>`)

| Archivo | Contenido |
|---|---|
| `resultados_E3.csv` | **El contrato:** `metrica,valor` con las 30 métricas de `metricas_E3.csv`, en ese orden y en fracciones |
| `resultados_D4.csv` | Las 31 métricas completas del D4 (incluye RiskMetrics, GARCH, FHS y Z2) |
| `resultados_D5.csv` | Las 35 métricas completas del D5 (curva, binomial, Monte Carlo, griegas, DV01) |
| `resultados_D6.csv` | Las 25 métricas completas del D6 |
| `backtest_D4.csv` | El VaR de cada modelo y los incumplimientos, día a día |
| `calidad_datos.csv` | Los indicadores de calidad: filas duplicadas, días sin tipo de cambio, filas posteriores a una salida, bonos vencidos, T-bill faltantes, etc. |

## Cómo está construida

`herramienta_E3.R` sigue el recorrido **datos crudos → retornos → riesgo → cobertura y tasas → habilidad**:

1. **Lector (reglas del D4).** Los días hábiles son todas las fechas de las dos bolsas. Ante una fila corregida vale la versión más alta. Cada ticker se asigna al id vigente en esa fecha. Las filas posteriores a una salida de bolsa se descartan, y el `retorno_final` de la salida se asigna el primer día hábil siguiente. El tipo de cambio faltante se arrastra desde el último día disponible. El retorno total en USD incluye splits y dividendos. La cartera tiene pesos fijos y el índice es equiponderado con todos los emisores. Los retornos se calculan **una sola vez** y las tres piezas los reutilizan.
2. **D4.** Usa `parametros_riesgo.csv` (su propio `inicio`, `alfa` y `ventana`).
3. **D5.** Usa `parametros_D5.csv` y solo datos hasta la `fecha_valoracion`. En las tasas vale la versión más alta y solo el estado `ok`. Las tasas mayores a 25 % se leen como porcentajes, los plazos se pasan a años y la convención se toma **de la columna, no de la nota del proveedor**. Los bonos vencidos se excluyen.
4. **D6.** Usa `parametros_D6.csv`. El T-bill viene en formato MM/DD/AAAA, un `.` significa sin dato y la tasa está en % anual. Cada día usa la última tasa disponible.

Cada cifra del contrato se calcula en una línea que empieza con su nombre (por ejemplo `BS_PUT <-`), así que es fácil encontrar de dónde sale cada número.

## Cómo la verifiqué

1. **Contra mis entregas de los desafíos.** Corrí mis `desafio4.R`, `desafio5.R` y `desafio6.R` sobre la base del examen, con mi cartera, y comparé las 91 métricas completas: la diferencia relativa máxima fue 4·10⁻¹³.
2. **Con una implementación independiente en Python** (`verificacion/verificar_E3.py`). Escribí las reglas de nuevo, con pandas, scipy y el Newey–West de statsmodels (`use_correction=False`). Las 30 métricas coinciden, con una diferencia relativa máxima de 6·10⁻¹⁰, con mi RUT y con otro (22870187-4).
   ```
   python verificacion/verificar_E3.py ../base_E3 21724656-3 py.csv salida/resultados_E3.csv
   ```
3. **Con `probar_mi_E3.R`.** Pasó las 15 pruebas con mi RUT y con otro.
4. **Con todas las carteras.** La herramienta corre sin errores para los 60 RUT de `carteras_E3.csv`.
5. **Revisiones puntuales.** La paridad put-call da 0. La binomial (500 pasos) y Monte Carlo quedan cerca de Black–Scholes (2,1597 y 2,1702 frente a 2,1588; Monte Carlo a menos de 1 error estándar). La aproximación con duración y convexidad (−5,85 %) queda cerca del cambio real (−5,87 %).

## Limitaciones

- **Escala de las tasas.** Una tasa de `tasas_mercado.csv` se considera en porcentaje si es mayor que 0,25. Una tasa en porcentaje menor a 0,25 % (por ejemplo, tasas cercanas a cero como en 2021) se leería como 25 %, lo que es un error grave. Con estos datos no ocurre, pero conviene revisarlo con otras curvas.
- **El GARCH se estima por grilla**, no por optimización continua. Con mi cartera el óptimo cae en el borde (α = 0,01, β = 0,50), así que el verdadero máximo podría estar fuera de la grilla.
- **Supuestos de la cartera.** Los pesos son fijos con rebalanceo diario, sin costos de transacción. El índice es equiponderado y no ponderado por capitalización.
- **Supuestos de los modelos.** El VaR normal y Black–Scholes suponen normalidad. Además, la σ de la opción sale de un GARCH con parámetros dados, no estimados.
- **Formatos de los archivos.** La herramienta espera los mismos nombres y formatos de archivo que los desafíos. Si un formato de fecha o un separador cambia, el lector puede fallar.

## Uso de IA

Usé Claude (Anthropic) como asistente. El detalle de los prompts y de lo que verifiqué está en `prompts_E3.md`. Resumen:

- La IA armó `herramienta_E3.R` **a partir de mis propios programas** `desafio4.R`, `desafio5.R` y `desafio6.R`. Unió el lector en una sola pasada, agregó los argumentos de línea de comandos y descartó las filas de precios sin emisor vigente, como hacía mi D6 y no mi D4.
- La IA escribió la verificación independiente en Python y el borrador de este LEEME y del memo.
- Yo revisé las reglas contra los enunciados del D4, D5 y D6 y corrí las verificaciones de la sección anterior.

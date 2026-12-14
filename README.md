~Existen datos de variables de interés en promedio para 2011 ~ 2016

~Explicar deserción con efectos fijos es  viable porque
el término de efectos inobservados incluye:
ruralidad, y el Indice de Pobreza Multidimensional (IPM)

deserción_media ~ conflicto armado y violencia + 
transferencias condicionales + economías ilegales
+embarazo adolescente

variables de segundo piso:
+empleo informal + tamaño promedio grupo + sedes conectadas a internet


**Justificaciones:**
**Lo que dice la literatura y dónde conseguir los datos**


	**Deserción (variable dependiente)**

- Usa `desercion` total, en puntos porcentuales y sin logaritmo. Es la tasa intra-anual del sector oficial. Es la más completa (135 vacíos en 2011–2016, frente a 711 en media), el 56 % de su variación ocurre dentro de cada municipio y tiene una correlación de 0,88 con primaria y de 0,86 con secundaria.
- Entre 2011 y 2015, el MEN quitó los atípicos: no hay un solo cero, y los vacíos son sobre todo ceros eliminados en municipios pequeños. En 2016 no aplicó ese filtro, así que aparecen ceros y máximos más altos (30,2 % en secundaria). Por eso te recomiendo no imputar los vacíos, pasar a NA los ceros de 2016 (en la total son solo 8) y repetir la estimación con 2011–2015 y con los 1.023 municipios que tienen dato todos los años.
- Incluye efectos fijos de año: la tasa nacional bajó de 4,1 % en 2011 a 3,0 % en 2014 y volvió a 3,6 % en 2016.
- Para robustez, usa secundaria, que tiene la tasa más alta (entre 4,5 % y 5 %) y cubre las edades en que actúan el conflicto, la coca y el trabajo. También puedes usar media, que conecta con el embarazo adolescente, aunque tiene muchos vacíos. No uses transición, que tiene muchos vacíos y 148 ceros en 2016.

	**Esos NA no son aleatorios.** Se concentran en municipios pequeños y rurales, que es donde la deserción probablemente es más alta. Si estimas con media, la muestra se sesga hacia municipios grandes. Por eso es mejor usar la total como variable principal y secundaria y media como pruebas de robustez, aclarando esta limitación.



- **Conflicto armado y violencia.** Rodríguez y Sánchez (2012) muestran que la exposición al conflicto en Colombia aumenta la deserción y el trabajo infantil. Datos: víctimas y desplazamiento del RUV (Unidad de Víctimas) y tasa de homicidios (Policía/TerriData).
- **Transferencias condicionadas.** Attanasio et al. (2010) encontraron que Familias en Acción aumenta la asistencia escolar. Datos: beneficiarios de Familias en Acción por municipio (Prosperidad Social). **DATOS 2012 ~2016**
- **Economías ilegales.** La coca y la minería aumentan el costo de oportunidad de estudiar. Datos: hectáreas de coca del SIMCI/UNODC, que es anual y municipal.
- **Embarazo adolescente.** Datos: nacimientos de madres de 10 a 19 años, de las estadísticas vitales del DANE.
- El mayor riesgo es la causalidad inversa, ya que dejar el colegio también aumenta el embarazo, así que conviene probar la variable rezagada un año. La tasa de 15 a 19 años es la más pertinente para secundaria y media.


Como variable control
- **Calidad e inversión.** Datos: puntajes Saber 11 (ICFES), transferencias SGP de educación por estudiante (DNP/TerriData) y cobertura del PAE.

**PAE DATOS 2012 ~ 2016**
Es interesante el PAE  probare eliminar tamaño grupo e incluir el PAE. Tambien puede tener correlación con desercion
parte del PAE que llega por el SGP, medida como pesos asignados y no como niños atendidos

- **sgp_alimentacion**: asignación anual del SGP para alimentación escolar, en pesos corrientes (DNP-SICODIS, publicada en [TerriData](https://terridata.dnp.gov.co/shared-assets/docs/descargas/txt/indicadores/TerriData_Dim7_Sub7_Var9.txt.zip)).
- **sgp_alimentacion_est**: esa misma asignación por niño de 5 a 16 años. Usa el mismo denominador que sgp_pc en la base anterior.

terior, y el 5 % restante premia a los municipios que reducen la deserción. Como depende en parte de tu variable dependiente, conviene usarla rezagada e interpretarla con cautela.



**empleo informal DATOS 2012 ~2016
Es una proxy, porque no existe una tasa oficial de informalidad por municipio
**Definición**: afiliados al régimen subsidiado de salud ÷ (subsidiado + contributivo) × 100, con corte a diciembre. La fuente es el Ministerio de Salud, publicada en TerriData
también refleja pobreza


**TAMAÑO PROMEDIO DE GRUPO**
, esta variable incluye colegios oficiales y privados, mientras que la deserción es solo del sector oficial



**SEDES CONECTADAS INTERNET**
El valor de 2014 es una copia exacta del de 2013 en los 1.118 municipios
Déjala como control secundario y, si la usas, trata 2014 como NA
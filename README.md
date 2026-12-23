# Buscador de publicaciones de Ingeniería con TF-IDF

Práctica de Ciencia de Datos de Cristopher Freire, Universidad Indoamérica. El motor recupera publicaciones mediante un índice invertido, lemas en español y similitud coseno. El punto de comparación usa presencia binaria en la consulta. La versión ponderada multiplica esa presencia por el IDF del corpus. [Descargar el informe de evidencias](informe/Informe_Buscador_TFIDF.pdf)

## Ejecutar en RStudio

Abrir `Buscador.Rproj` en la raíz del proyecto. Instalar los paquetes una vez y ejecutar el script.

```r
install.packages(c("dplyr", "tidytext", "ggplot2", "udpipe", "stringi", "stopwords"))
source("scripts/motor.R", encoding = "UTF-8")
buscar("controlar el riego con sensores de humedad del suelo", k = 3)
```

La primera ejecución descarga el modelo español AnCora de Universal Dependencies 2.5 en `cache/`. También se puede apuntar a una copia existente mediante la variable de entorno `MODELO_UDPIPE`. Con el modelo disponible, el laboratorio funciona sin conexión. [Modelo y condiciones de uso](https://github.com/jwijffels/udpipe.models.ud.2.5)

## Materiales y resultados

| Carpeta | Contenido |
|---|---|
| [datos](datos/) | Veinte síntesis de elaboración propia de publicaciones reales, sus fichas institucionales, tres consultas y 60 juicios manuales fijados antes de ejecutar el ranking. |
| [scripts](scripts/) | Script completo en R, incluida la función interactiva `buscar()`. |
| [resultados](resultados/) | Índice invertido, vocabulario, lemas, pesos de consulta, rankings completos, nDCG y versiones del entorno. |
| [graficos](graficos/) | Dos figuras de ggplot2 y dos capturas de RStudio con los pesos TF-IDF y la evaluación nDCG. |
| [informe](informe/) | Informe en PDF y Word con enlaces a los materiales. |

Las etiquetas del catálogo son abreviadas. El motor indexa exclusivamente las síntesis incluidas en `resumenes.csv`. Cada fila de `catalogo.csv` enlaza la ficha original. Los temas abarcan comercio, inventarios, riego y otros proyectos de contraste. El PIS de tiendas web para emprendedores de Ecuador orientó la intención de la primera consulta.

Los resultados se ordenan por coseno decreciente y, en caso de empate, por identificador. La función devuelve únicamente documentos con puntuación positiva. Los juicios utilizan grados de 0 a 3 y la evaluación usa ganancia exponencial, descuento logarítmico y corte en tres puestos. El nDCG@3 medio fue 0,804 para la consulta con IDF y 0,817 para la binaria.

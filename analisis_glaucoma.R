# PRACTICA ESTADISTICA MULTIVARIANTE
# Analisis de pacientes con glaucoma

# Cargar el paquete para leer Excel
library(readxl)

# Importar la base de datos
glaucoma <- read_excel("Tarea_Glaucoma_DB.xlsx", sheet = "SLT")

# Mostrar los datos
View(glaucoma)

# Ver el numero de filas y columnas
dim(glaucoma)


# 1. ANALISIS EXPLORATORIO DE LOS DATOS

# Ver los nombres de las variables
names(glaucoma)

# Contar los datos que faltan en cada variable
colSums(is.na(glaucoma))

# Ver la estructura de la base de datos
str(glaucoma)

# Obtener un resumen estadistico de las variables
summary(glaucoma)


# 2. LIMPIEZA DE DATOS

# Crear una copia para trabajar sin modificar los datos originales
glaucoma_limpio <- glaucoma

# Convertir la PIO del primer mes en una variable numerica
glaucoma_limpio$`PIO 1er MES` <- as.numeric(
  trimws(sub("\\(.*", "", glaucoma_limpio$`PIO 1er MES`))
)

# Comprobar el resultado
summary(glaucoma_limpio$`PIO 1er MES`)

# Comprobar los valores perdidos
sum(is.na(glaucoma_limpio$`PIO 1er MES`))


# 3. DETECCION DE POSIBLES ERRORES

# Buscar los registros con PIO igual a cero
which(glaucoma_limpio$`PIO 1er MES` == 0)

# Consultar los datos de esos registros
glaucoma_limpio[
  which(glaucoma_limpio$`PIO 1er MES` == 0),
  c("PIO PRE SLT", "PIO 1ª SEMANA",
    "PIO 1er MES", "PIO 3er MES")
]

# Mostrar todas las mediciones de la primera fila
print(
  glaucoma_limpio[1, c("PIO PRE SLT", "PIO 1ª SEMANA",
                       "PIO 1er MES", "PIO 3er MES")],
  width = Inf
)


# La PIO de 0 mmHg es imposible, asi que se considera ausente
glaucoma_limpio$`PIO 1er MES`[
  !is.na(glaucoma_limpio$`PIO 1er MES`) &
    glaucoma_limpio$`PIO 1er MES` == 0
] <- NA


# 4. REVISION DE VARIABLES

# Comprobar los valores de las variables problematicas
unique(glaucoma$`Nº FARMACOS PRE`)

unique(glaucoma$`CUADRANTES REALIZADOS`)

unique(glaucoma$`ENERGIA POR IMPACTO`)

# 5. REVISION DE VALORES ATIPICOS

# Localizar el registro con el valor 45019
which(glaucoma$`CUADRANTES REALIZADOS` == "45019")

# Mostrar los datos de ese registro
glaucoma[
  glaucoma$`CUADRANTES REALIZADOS` == "45019" &
    !is.na(glaucoma$`CUADRANTES REALIZADOS`),
  c("FECHA DEL SLT", "OJO", "CUADRANTES REALIZADOS",
    "Nº IMPACTOS", "ENERGIA TOTAL")]
  
# 6. CORRECCION DE DATOS ERRONEOS

# Sustituir el valor 45019 por NA
glaucoma_limpio$`CUADRANTES REALIZADOS`[120] <- NA

# Comprobar que se ha corregido
glaucoma_limpio[120, "CUADRANTES REALIZADOS"]

# 7. CONVERSION DE CUADRANTES A NUMEROS

# Eliminar las anotaciones de texto
glaucoma_limpio$`CUADRANTES REALIZADOS` <- as.numeric(
  sub(" .*", "", glaucoma_limpio$`CUADRANTES REALIZADOS`)
)

# Comprobar el resultado
summary(glaucoma_limpio$`CUADRANTES REALIZADOS`)

# Contar los valores ausentes
sum(is.na(glaucoma_limpio$`CUADRANTES REALIZADOS`))

# 8. REVISION DEL NUMERO DE FARMACOS

# Buscar registros con anotaciones especiales
filas <- grep(
  "edemox|cumplimentacion",
  glaucoma$`Nº FARMACOS PRE`
)

# Mostrar los registros encontrados
glaucoma[
  filas,
  c("Nº FARMACOS PRE",
    "Nº FARMACOS 1er MES",
    "Nº FARMACOS 3er MES")
]

# 9. CONVERSION DEL NUMERO DE FARMACOS

# Convertir el numero de farmacos a numerico
# (nos quedamos con el primer numero y si empieza por parentesis es NA)
farm_pre <- as.character(glaucoma$`Nº FARMACOS PRE`)
glaucoma_limpio$`Nº FARMACOS PRE` <- suppressWarnings(
  ifelse(grepl("^\\s*\\(", farm_pre), NA,
         as.numeric(sub("^\\s*([0-9]+).*", "\\1", farm_pre)))
)

# Comprobar los resultados
summary(glaucoma_limpio$`Nº FARMACOS PRE`)

# Contar los valores ausentes
sum(is.na(glaucoma_limpio$`Nº FARMACOS PRE`))

# 10. CONVERSION DE ENERGIA POR IMPACTO

# Guardar los valores originales
energia_original <- glaucoma_limpio$`ENERGIA POR IMPACTO`

# Convertir a numeros
glaucoma_limpio$`ENERGIA POR IMPACTO` <- suppressWarnings(
  as.numeric(gsub(",", ".", energia_original))
)

# Obtener el resumen estadistico
summary(glaucoma_limpio$`ENERGIA POR IMPACTO`)

# Contar los valores ausentes
sum(is.na(glaucoma_limpio$`ENERGIA POR IMPACTO`))

# Contar los valores descartados por no ser numeros individuales
sum(
  !is.na(energia_original) &
    is.na(glaucoma_limpio$`ENERGIA POR IMPACTO`)
)

# 11. ANALISIS DESCRIPTIVO DE LA PRESION INTRAOCULAR

# Seleccionar las variables de presion intraocular
pio <- glaucoma_limpio[, c(
  "PIO PRE SLT",
  "PIO 1ª SEMANA",
  "PIO 1er MES",
  "PIO 3er MES"
)]

# Calcular estadisticas descriptivas
resumen_pio <- data.frame(
  Momento = names(pio),
  N = sapply(pio, function(x) sum(!is.na(x))),
  Media = sapply(pio, function(x) mean(x, na.rm = TRUE)),
  Mediana = sapply(pio, function(x) median(x, na.rm = TRUE)),
  Desviacion = sapply(pio, function(x) sd(x, na.rm = TRUE))
)

# Redondear los resultados
resumen_pio[, 3:5] <- round(resumen_pio[, 3:5], 2)

# Mostrar la tabla
print(resumen_pio, row.names = FALSE)

# 11.1 INTERPRETACION DE LOS RESULTADOS DE LA PIO

# Antes de la operacion, la presion intraocular media era de
# 23.03 mmHg, con 118 mediciones disponibles.

# Una semana despues, la presion media era de 18.00 mmHg,
# con 71 mediciones disponibles.

# Al primer mes, la presion media era de 17.54 mmHg,
# con 69 mediciones disponibles.

# A los tres meses, la presion media era de 18.49 mmHg,
# con 35 mediciones disponibles.

# En general, las presiones medias posteriores a la operacion
# son inferiores a la presion media inicial.

# Sin embargo, el numero de mediciones disponibles es diferente
# en cada momento, por lo que no podemos concluir todavia
# cuanto ha disminuido la presion en los mismos pacientes.

# Ademas, habia una PIO igual a cero en el primer mes,
# que hemos considerado ausente.

# Para obtener conclusiones mas fiables, posteriormente
# compararemos las mediciones iniciales y finales de los
# mismos registros.

# 12. REPRESENTACION GRAFICA DE LA PRESION INTRAOCULAR

# Crear diagramas de cajas
boxplot(
  pio,
  names = c("Antes", "1 semana", "1 mes", "3 meses"),
  main = "Evolución de la presión intraocular",
  xlab = "Momento de medición",
  ylab = "Presion intraocular (mmHg)",
  col = "lightblue"
)

# 13. COMPARACION DE PIO ANTES Y A LOS TRES MESES

# Seleccionar registros con ambas mediciones
pio_pareada <- glaucoma_limpio[
  complete.cases(glaucoma_limpio[, c("PIO PRE SLT",
                                     "PIO 3er MES")]),
  c("PIO PRE SLT", "PIO 3er MES")
]

# Numero de registros disponibles
nrow(pio_pareada)

# Media de la PIO inicial
mean(pio_pareada$`PIO PRE SLT`)

# Media de la PIO a los tres meses
mean(pio_pareada$`PIO 3er MES`)

# Calcular cuanto disminuye la presion
reduccion <- pio_pareada$`PIO PRE SLT` -
  pio_pareada$`PIO 3er MES`

# Reduccion media de la presion
mean(reduccion)

# Resumen de las reducciones
summary(reduccion)

# 13.1 INTERPRETACION DE LA COMPARACION

# Se han seleccionado 35 registros que disponen de
# mediciones de PIO antes y tres meses despues de la operacion.

# La presion media inicial de estos registros es de 25.31 mmHg,
# mientras que a los tres meses es de 18.49 mmHg.

# La reduccion media de la presion es de 6.83 mmHg,
# y la reduccion mediana es de 6 mmHg.

# La reduccion maxima observada es de 21 mmHg.

# La reduccion minima es de -3 mmHg, lo que indica
# que en algunos casos la presion aumento.

# En general, los resultados sugieren una disminucion
# de la presion intraocular tras la operacion.

# Sin embargo, solo disponemos de 35 registros completos,
# por lo que debemos interpretar los resultados con cautela.

# 14. CONTRASTE DE HIPOTESIS PARA LA PIO

# Test t de Student para muestras relacionadas
test_pio <- t.test(
  pio_pareada$`PIO PRE SLT`,
  pio_pareada$`PIO 3er MES`,
  paired = TRUE
)

# Mostrar los resultados
test_pio

# 14.1 INTERPRETACION DEL CONTRASTE DE HIPOTESIS

# Se ha realizado un test t de Student para muestras relacionadas,
# comparando la PIO inicial y la PIO a los tres meses.

# Se han utilizado 35 registros con ambas mediciones.

# El estadistico obtenido es t = 6.9313, con 34 grados de libertad.

# El p-value es 5.463e-08, inferior al nivel de significacion 0.05.

# Por tanto, rechazamos la hipotesis nula de igualdad
# de medias y concluimos que existe una diferencia
# estadisticamente significativa entre ambas mediciones.

# La reduccion media observada es de 6.83 mmHg.

# El intervalo de confianza del 95% para la reduccion media
# es [4.83, 8.83] mmHg.

# Estos resultados sugieren una disminucion significativa
# de la presion intraocular a los tres meses.

# No obstante, solo disponemos de 35 registros completos
# y debemos comprobar las condiciones del contraste.

# 15. COMPROBACION DE NORMALIDAD

# Test de Shapiro-Wilk sobre las reducciones de PIO
shapiro.test(reduccion)

# Grafico Q-Q para comprobar la normalidad
qqnorm(
  reduccion,
  main = "Normalidad de las reducciones de PIO"
)

# Añadir linea de referencia
qqline(reduccion, col = "red")

# 15.1 INTERPRETACION DE LA NORMALIDAD

# Se ha realizado el test de Shapiro-Wilk sobre las
# reducciones de presion intraocular.

# Se obtiene W = 0.97149 y un p-value = 0.4856.

# Como el p-value es mayor que 0.05, no rechazamos
# la hipotesis nula de normalidad.

# En el grafico Q-Q, la mayoria de los puntos se
# encuentran proximos a la linea de referencia.

# Por tanto, los resultados son compatibles con una
# distribucion aproximadamente normal de las diferencias.

# Esto apoya el uso del test t de Student para muestras
# relacionadas, aunque tambien debemos considerar
# la independencia de los registros.

# 16. CORRELACION ENTRE PIO INICIAL Y PIO A LOS TRES MESES

# Calcular el coeficiente de correlacion de Pearson
cor(
  pio_pareada$`PIO PRE SLT`,
  pio_pareada$`PIO 3er MES`
)

# Realizar el contraste de correlacion
cor.test(
  pio_pareada$`PIO PRE SLT`,
  pio_pareada$`PIO 3er MES`,
  method = "pearson"
)

# 16.1 INTERPRETACION DE LA CORRELACION

# Se ha estudiado la relacion entre la PIO inicial
# y la PIO a los tres meses de la operacion.

# El coeficiente de Pearson obtenido es r = 0.6504.

# Esto indica una relacion lineal positiva relativamente fuerte.

# El p-value es 0.0000234, inferior a 0.05,
# por lo que la correlacion es estadisticamente significativa.

# Los registros con mayor presion inicial tienden a
# presentar una presion mayor a los tres meses.

# Este resultado sugiere que la condicion inicial
# esta relacionada con la situacion posterior.

# Sin embargo, esto no significa necesariamente que
# la reduccion de presion sea mayor o menor.

# 17. GRAFICO DE DISPERSION DE LA PIO

# Representar la relacion entre PIO inicial y final
plot(
  pio_pareada$`PIO PRE SLT`,
  pio_pareada$`PIO 3er MES`,
  main = "Relación entre PIO inicial y PIO a los 3 meses",
  xlab = "PIO inicial (mmHg)",
  ylab = "PIO a los 3 meses (mmHg)",
  pch = 19,
  col = "blue"
)

# Anadir una recta de regresion
abline(
  lm(`PIO 3er MES` ~ `PIO PRE SLT`, data = pio_pareada),
  col = "red",
  lwd = 2
)

# 17.1 INTERPRETACION DEL GRAFICO DE DISPERSION

# El grafico muestra la relacion entre la PIO inicial
# y la PIO a los tres meses de la operacion.

# Se observa una tendencia positiva, ya que la recta
# de regresion es ascendente.

# Esto coincide con la correlacion de Pearson obtenida
# anteriormente (r = 0.6504).

# Los registros con mayor presion inicial tienden
# a presentar una mayor presion a los tres meses.

# Se observan algunos valores atipicos, como un registro
# con PIO inicial de 40 mmHg y PIO final de 43 mmHg.

# En general, existe una relacion estadisticamente
# significativa entre la presion inicial y la final.

# Sin embargo, esta relacion no permite determinar
# directamente cuanto ha mejorado cada paciente.

# 18. RELACION ENTRE PIO INICIAL Y REDUCCION DE PIO

# Calcular la correlacion de Pearson
cor(
  pio_pareada$`PIO PRE SLT`,
  reduccion
)

# Realizar el contraste de correlacion
cor.test(
  pio_pareada$`PIO PRE SLT`,
  reduccion,
  method = "pearson"
)

# 18.1 INTERPRETACION DE LA CORRELACION

# Se ha estudiado la relacion entre la PIO inicial
# y la reduccion de presion a los tres meses.

# Se obtiene una correlacion de Pearson r = 0.6263.

# El p-value es 0.00005715, inferior a 0.05,
# por lo que existe una correlacion significativa.

# Los registros con mayor PIO inicial tienden a
# presentar reducciones absolutas mayores.

# Sin embargo, la reduccion se calcula utilizando
# la propia PIO inicial, lo que puede influir
# en la correlacion obtenida.

# Por tanto, no podemos afirmar que una mayor
# PIO inicial cause una mejor respuesta al tratamiento.

# 19. RELACION ENTRE EDAD Y PIO A LOS TRES MESES

# Seleccionar registros con edad y PIO final disponibles
datos_edad <- glaucoma_limpio[
  complete.cases(glaucoma_limpio[, c("EDAD", "PIO 3er MES")]),
  c("EDAD", "PIO 3er MES")
]

# Comprobar cuantos registros tenemos
nrow(datos_edad)

# Resumen de las variables
summary(datos_edad)

# 19.1 DESCRIPCION DE LA EDAD

# Disponemos de 35 registros con informacion sobre
# la edad y la PIO a los tres meses.

# La edad media es de 57.89 años y la mediana de 59 años.

# La edad minima es de 25 años y la maxima de 82 años.

# Estos resultados describen las edades de los registros
# disponibles, pero todavia no permiten determinar
# si existe relacion entre edad y evolucion de la PIO.

# 20. CORRELACION ENTRE EDAD Y PIO FINAL

# Calcular la correlacion de Pearson
cor(
  datos_edad$EDAD,
  datos_edad$`PIO 3er MES`
)

# Realizar el contraste de correlacion
cor.test(
  datos_edad$EDAD,
  datos_edad$`PIO 3er MES`,
  method = "pearson"
)

# 20.1 INTERPRETACION DE LA CORRELACION

# Se ha estudiado la relacion entre la edad del paciente
# y la PIO a los tres meses de la operacion.

# El coeficiente de Pearson obtenido es r = 0.0571.

# El p-value es 0.7445, superior al nivel de
# significacion de 0.05.

# Por tanto, no encontramos una relacion lineal
# estadisticamente significativa entre ambas variables.

# La correlacion es practicamente nula.

# Esto no demuestra que la edad no influya en la evolucion,
# sino que no se ha encontrado evidencia suficiente
# de una relacion lineal con los datos disponibles.

# 21. RELACION ENTRE FARMACOS INICIALES Y PIO FINAL

# Seleccionar registros con ambas variables disponibles
datos_farmacos <- glaucoma_limpio[
  complete.cases(glaucoma_limpio[, c("Nº FARMACOS PRE",
                                     "PIO 3er MES")]),
  c("Nº FARMACOS PRE", "PIO 3er MES")
]

# Numero de registros disponibles
nrow(datos_farmacos)

# Resumen estadistico
summary(datos_farmacos)

# Contar cuantos registros hay por numero de farmacos
table(datos_farmacos$`Nº FARMACOS PRE`)
# El analisis se basa unicamente en 35 registros.

# 21.1 INTERPRETACION DE LOS FARMACOS INICIALES

# Disponemos de 35 registros con informacion sobre
# los farmacos iniciales y la PIO a los tres meses.

# De ellos, 9 utilizaban 0 farmacos, 6 utilizaban 1,
# 11 utilizaban 2, 5 utilizaban 3 y 4 utilizaban 4.

# El numero medio de farmacos iniciales es 1.69,
# mientras que la mediana es 2.

# Estos resultados permiten describir el tratamiento
# previo, pero todavia no indican si existe relacion
# entre los farmacos iniciales y la PIO posterior.

# 22. CORRELACION ENTRE FARMACOS INICIALES Y PIO FINAL

# Calcular la correlacion de Pearson
cor(
  datos_farmacos$`Nº FARMACOS PRE`,
  datos_farmacos$`PIO 3er MES`
)

# Realizar el contraste de correlacion
cor.test(
  datos_farmacos$`Nº FARMACOS PRE`,
  datos_farmacos$`PIO 3er MES`,
  method = "pearson"
)

# 22.1 INTERPRETACION DE LA CORRELACION

# Se ha estudiado la relacion entre el numero de farmacos
# utilizados antes de la operacion y la PIO a los tres meses.

# El coeficiente de Pearson obtenido es r = 0.2873.

# El p-value es 0.09418, superior a 0.05.

# Por tanto, no encontramos una correlacion lineal
# estadisticamente significativa entre ambas variables.

# La relacion observada es positiva, pero debil.

# Esto no demuestra que el numero de farmacos iniciales
# no influya en la evolucion del paciente.

# El analisis se basa en 35 registros.

# 23. ANALISIS DEL TIPO DE GLAUCOMA

# Seleccionar registros con PIO a los tres meses
datos_tipo <- glaucoma_limpio[
  !is.na(glaucoma_limpio$`PIO 3er MES`),
]

# Contar registros por tipo de glaucoma
table(datos_tipo$`TIPO GLAUCOMA`)

# 23.1 INTERPRETACION DEL TIPO DE GLAUCOMA

# Entre los 35 registros con PIO a los tres meses
# encontramos seis categorias diferentes.

# El tipo mas frecuente es GPAA, con 18 registros,
# seguido de HTO, con 7 registros.

# Los demas tipos presentan frecuencias menores.

# Hay pocas observaciones en algunas categorias, por lo que
# aqui solo las contamos. Mas adelante las agrupamos en GPAA,
# HTO y otros para compararlas.

# Numero de tipos diferentes
length(unique(datos_tipo$`TIPO GLAUCOMA`))



# PARTE 2. ANALISIS INFERENCIAL

# 24. VARIABLES AUXILIARES PARA EL ANALISIS INFERENCIAL

# Crear la carpeta para guardar los graficos
dir.create("graficos", showWarnings = FALSE)

# Funcion para quedarnos con el primer numero de un texto
primer_numero <- function(x) {
  x <- as.character(x)
  posicion <- regexpr("[0-9]+([.,][0-9]+)?", x)
  salida <- rep(NA_real_, length(x))
  ok <- !is.na(posicion) & posicion > 0
  salida[ok] <- as.numeric(sub(",", ".", regmatches(x, posicion)))
  salida
}

# Funcion para convertir la fecha (si no es valida queda como NA)
convertir_fecha <- function(x) {
  if (inherits(x, "POSIXct") || inherits(x, "Date")) return(as.Date(x))
  numero <- suppressWarnings(as.numeric(as.character(x)))
  as.Date(numero, origin = "1899-12-30")
}

# Crear una tabla con nombres mas cortos (cada fila es un ojo)
datos <- data.frame(
  fecha = convertir_fecha(glaucoma$`FECHA DEL SLT`),
  sexo = glaucoma$SEXO,
  edad = suppressWarnings(as.numeric(glaucoma$EDAD)),
  ojo = glaucoma$OJO,
  tipo = toupper(trimws(glaucoma$`TIPO GLAUCOMA`)),
  impactos = primer_numero(glaucoma$`Nº IMPACTOS`),
  energia_total = primer_numero(glaucoma$`ENERGIA TOTAL`),
  pio0 = as.numeric(glaucoma_limpio$`PIO PRE SLT`),
  pio1s = as.numeric(glaucoma_limpio$`PIO 1ª SEMANA`),
  pio1m = as.numeric(glaucoma_limpio$`PIO 1er MES`),
  pio3m = as.numeric(glaucoma_limpio$`PIO 3er MES`),
  stringsAsFactors = FALSE
)

# La PIO de 0 del primer mes ya es NA, la media es 17.54 con 69 datos
datos$pio1m[!is.na(datos$pio1m) & datos$pio1m == 0] <- NA

# Convertir el numero de farmacos
datos$farm0 <- ifelse(grepl("^\\(", as.character(glaucoma$`Nº FARMACOS PRE`)),
                      NA, primer_numero(glaucoma$`Nº FARMACOS PRE`))
datos$farm1m <- suppressWarnings(as.numeric(glaucoma$`Nº FARMACOS 1er MES`))
datos$farm3m <- suppressWarnings(as.numeric(glaucoma$`Nº FARMACOS 3er MES`))

# Tipo de glaucoma agrupado
datos$tipo3 <- ifelse(datos$tipo == "GPAA", "GPAA",
                      ifelse(datos$tipo == "HTO", "HTO", "Otros"))

# Calcular la reduccion de la PIO a los tres meses
datos$red3m <- datos$pio0 - datos$pio3m

# Crear un identificador de paciente (misma fecha, sexo y edad)
# Solo se puede si hay sexo y edad (59 registros)
datos$paciente <- ifelse(!is.na(datos$sexo) & !is.na(datos$edad),
                         paste(datos$fecha, datos$sexo, datos$edad, sep = "|"),
                         NA)

# Comprobar el numero de pacientes (41: 23 con un ojo y 18 con dos)
length(unique(datos$paciente[!is.na(datos$paciente)]))
table(table(datos$paciente))

# 24.1 INTERPRETACION

# Los 121 registros son ojos y no pacientes, por lo que las
# observaciones no son totalmente independientes. Lo tendremos
# en cuenta en el analisis de sensibilidad.


# 25. COMPARACION DE LA PIO ANTES Y DESPUES (1 SEMANA, 1 MES, 3 MESES)

# Funcion para comparar la PIO antes y despues en cada visita
comparar_pio <- function(visita) {
  ok <- !is.na(datos$pio0) & !is.na(datos[[visita]])
  antes <- datos$pio0[ok]
  despues <- datos[[visita]][ok]
  dif <- antes - despues
  tt <- t.test(antes, despues, paired = TRUE)
  ww <- suppressWarnings(
    wilcox.test(antes, despues, paired = TRUE, exact = FALSE, correct = TRUE)
  )
  data.frame(
    visita = visita,
    n = sum(ok),
    media_antes = mean(antes),
    media_despues = mean(despues),
    reduccion = mean(dif),
    dt = sd(dif),
    ic_inf = tt$conf.int[1],
    ic_sup = tt$conf.int[2],
    t = unname(tt$statistic),
    gl = unname(tt$parameter),
    p_t = tt$p.value,
    p_wilcoxon = ww$p.value,
    dz = mean(dif) / sd(dif),
    p_shapiro = shapiro.test(dif)$p.value
  )
}

resultados_pio <- do.call(rbind, lapply(c("pio1s", "pio1m", "pio3m"),
                                        comparar_pio))

# Corregir los p-valores con el metodo de Holm
resultados_pio$p_t_holm <- p.adjust(resultados_pio$p_t, method = "holm")
resultados_pio$p_wilcoxon_holm <- p.adjust(resultados_pio$p_wilcoxon,
                                           method = "holm")
print(resultados_pio, digits = 4)

# Calcular la reduccion relativa media (%)
for (v in c("pio1s", "pio1m", "pio3m")) {
  ok <- !is.na(datos$pio0) & !is.na(datos[[v]])
  cat(v, ": reduccion relativa media =",
      round(mean(100 * (datos$pio0[ok] - datos[[v]][ok]) / datos$pio0[ok]), 1),
      "%\n")
}

# 25.1 INTERPRETACION

# En las tres visitas la PIO es menor que antes de la operacion
# (p < 0.001, tambien con Holm).
# La reduccion media es 4.96, 6.35 y 6.83 mmHg.
# El test de Wilcoxon da la misma conclusion.
# Shapiro-Wilk rechaza la normalidad a la semana y al mes, pero
# no a los tres meses (p = 0.486).


# 26. GRAFICO Q-Q DE LAS REDUCCIONES A LOS TRES MESES

png("graficos/qq_reducciones_3m.png", width = 1200, height = 1000, res = 250)
qqnorm(datos$red3m[!is.na(datos$red3m)], main = "", pch = 19,
       col = "#1f5f8b",
       xlab = "Cuantiles teoricos (normal)",
       ylab = "Reduccion de la PIO (mmHg)")
qqline(datos$red3m[!is.na(datos$red3m)], col = "#d9822b", lwd = 2)
dev.off()


# 27. EVOLUCION EN LOS OJOS CON LAS CUATRO MEDICIONES: TEST DE FRIEDMAN

columnas_pio <- c("pio0", "pio1s", "pio1m", "pio3m")
completos <- datos[complete.cases(datos[, columnas_pio]), columnas_pio]

# Numero de ojos con las cuatro mediciones y sus medias
nrow(completos)
round(colMeans(completos), 2)

# Test de Friedman
friedman.test(as.matrix(completos))

# Comparar por parejas las visitas posteriores
t.test(completos$pio1s, completos$pio1m, paired = TRUE)$p.value
t.test(completos$pio1m, completos$pio3m, paired = TRUE)$p.value
t.test(completos$pio1s, completos$pio3m, paired = TRUE)$p.value

# 27.1 INTERPRETACION

# Hay 29 ojos con las cuatro mediciones (medias 25.4, 19.3, 19.4
# y 18.7). El test de Friedman da diferencias (p < 0.001), debidas
# a la bajada respecto a la PIO inicial: entre la semana, el mes y
# los tres meses no hay diferencias (p = 0.93, 0.45 y 0.50).


# 28. RELACION ENTRE LA PIO INICIAL Y LA PIO POSTERIOR

# Funcion para estudiar la relacion entre la PIO inicial y la posterior
# (correlaciones y regresion lineal, comparando la pendiente con 1)
relacion_pio <- function(visita) {
  ok <- !is.na(datos$pio0) & !is.na(datos[[visita]])
  x <- datos$pio0[ok]
  y <- datos[[visita]][ok]
  ct <- cor.test(x, y, method = "pearson")
  cs <- suppressWarnings(cor.test(x, y, method = "spearman", exact = FALSE))
  modelo <- lm(y ~ x)
  b <- unname(coef(modelo)["x"])
  error <- summary(modelo)$coefficients["x", "Std. Error"]
  ic <- confint(modelo)["x", ]
  data.frame(
    visita = visita,
    n = sum(ok),
    pearson = unname(ct$estimate),
    ic_inf = ct$conf.int[1],
    ic_sup = ct$conf.int[2],
    p_pearson = ct$p.value,
    spearman = unname(cs$estimate),
    p_spearman = cs$p.value,
    pendiente = b,
    pend_inf = ic[1],
    pend_sup = ic[2],
    p_pendiente_igual_1 = 2 * pt(-abs((b - 1) / error), df.residual(modelo)),
    r2 = summary(modelo)$r.squared
  )
}

relacion <- do.call(rbind, lapply(c("pio1s", "pio1m", "pio3m"), relacion_pio))
print(relacion, digits = 4)

# Correlacion de la PIO inicial con la reduccion
for (v in c("pio1s", "pio1m", "pio3m")) {
  ok <- !is.na(datos$pio0) & !is.na(datos[[v]])
  reduccion_abs <- datos$pio0[ok] - datos[[v]][ok]
  reduccion_rel <- 100 * reduccion_abs / datos$pio0[ok]
  cat("\n", v, "\n")
  print(cor.test(datos$pio0[ok], reduccion_abs)$estimate)
  print(suppressWarnings(
    cor.test(datos$pio0[ok], reduccion_rel, method = "spearman", exact = FALSE)
  ))
}

# 28.1 INTERPRETACION

# La relacion es positiva en las tres visitas y mas fuerte con el
# tiempo: r = 0.33, 0.44 y 0.65 (R2 = 0.42 a los tres meses).
# Las pendientes son menores que 1 (0.21, 0.29 y 0.52), por lo que
# la reduccion es mayor cuanto mayor es la PIO inicial.
# Tambien se ve con la reduccion relativa (Spearman 0.53, 0.56 y 0.48).


# 29. GRAFICO DE DISPERSION EN LAS TRES VISITAS

panel_dispersion <- function(visita, titulo) {
  ok <- !is.na(datos$pio0) & !is.na(datos[[visita]])
  x <- datos$pio0[ok]
  y <- datos[[visita]][ok]
  plot(x, y, pch = 19, col = "#1f5f8b", xlim = c(9, 47), ylim = c(9, 47),
       xlab = "PIO antes (mmHg)", ylab = "PIO despues (mmHg)", main = titulo)
  abline(0, 1, col = "#8c8c8c", lty = 2, lwd = 2)
  abline(lm(y ~ x), col = "#d9822b", lwd = 2)
  legend("topleft", bty = "n",
         legend = c(paste0("n = ", length(x)),
                    paste0("r = ", round(cor(x, y), 2)),
                    paste0("pendiente = ", round(coef(lm(y ~ x))[2], 2))))
}

png("graficos/dispersion_tres_momentos.png", width = 2400, height = 900,
    res = 250)
par(mfrow = c(1, 3))
panel_dispersion("pio1s", "1 semana")
panel_dispersion("pio1m", "1 mes")
panel_dispersion("pio3m", "3 meses")
dev.off()


# 30. GRUPOS SEGUN LA PIO INICIAL (MEDIANA) A LOS TRES MESES

# Ojos con PIO inicial y a los tres meses
ojos_3m <- datos[!is.na(datos$pio0) & !is.na(datos$pio3m), ]
nrow(ojos_3m)

# Dividir los ojos segun la mediana de la PIO inicial
corte <- median(ojos_3m$pio0)
corte
ojos_3m$grupo <- ifelse(ojos_3m$pio0 > corte, "Alta", "Baja")
table(ojos_3m$grupo)

# Medias y desviaciones por grupo
aggregate(cbind(pio0, pio3m, red3m) ~ grupo, data = ojos_3m, FUN = mean)
aggregate(red3m ~ grupo, data = ojos_3m, FUN = sd)

# Comparar la reduccion entre grupos
t.test(red3m ~ grupo, data = ojos_3m)
wilcox.test(red3m ~ grupo, data = ojos_3m, exact = FALSE, correct = TRUE)

# Comparar la PIO a los tres meses entre grupos
t.test(pio3m ~ grupo, data = ojos_3m)
wilcox.test(pio3m ~ grupo, data = ojos_3m, exact = FALSE, correct = TRUE)

# PIO normal (21 o menos) a los tres meses
ojos_3m$normal <- ojos_3m$pio3m <= 21
table(ojos_3m$normal)
table(ojos_3m$grupo, ojos_3m$normal)
fisher.test(table(ojos_3m$grupo, ojos_3m$normal))

# PIO inicial de los ojos controlados y no controlados
tapply(ojos_3m$pio0, ojos_3m$normal, mean)
wilcox.test(pio0 ~ normal, data = ojos_3m, exact = FALSE, correct = TRUE)

# Grafico de los grupos
png("graficos/grupos_pio_basal.png", width = 2000, height = 1000, res = 250)
par(mfrow = c(1, 2))
etiquetas_grupo <- c(
  paste0("PIO basal <= ", corte, "\n(n = ", sum(ojos_3m$grupo == "Baja"), ")"),
  paste0("PIO basal > ", corte, "\n(n = ", sum(ojos_3m$grupo == "Alta"), ")")
)
boxplot(red3m ~ factor(grupo, levels = c("Baja", "Alta")), data = ojos_3m,
        names = etiquetas_grupo, col = c("#bcd4e6", "#f3d2b3"),
        ylab = "Reduccion de la PIO a los 3 meses (mmHg)", xlab = "")
abline(h = 0, col = "#8c8c8c")
boxplot(pio3m ~ factor(grupo, levels = c("Baja", "Alta")), data = ojos_3m,
        names = etiquetas_grupo, col = c("#bcd4e6", "#f3d2b3"),
        ylab = "PIO a los 3 meses (mmHg)", xlab = "")
abline(h = 21, col = "#8c8c8c", lty = 2)
dev.off()

# 30.1 INTERPRETACION

# Grupo bajo (<= 24, n = 20) y grupo alto (> 24, n = 15).
# El grupo alto reduce mas la PIO (10.8 frente a 3.9, p < 0.001),
# pero termina con una PIO algo mayor (21.1 frente a 16.5).
# Tienen PIO normal 29 de 35 ojos: 19 de 20 en el grupo bajo y
# 10 de 15 en el alto (Fisher p = 0.064).
# Los 6 ojos por encima de 21 partian de una PIO media de 35.7
# (frente a 23.2 en los otros 29).


# 31. REPRESENTATIVIDAD DE LOS OJOS CON DATO A LOS TRES MESES

# Ojos con PIO a los tres meses segun el mes de la operacion
mes <- as.integer(format(datos$fecha, "%m"))
periodo <- ifelse(is.na(mes), "Sin fecha valida",
           ifelse(mes == 3, "Marzo",
           ifelse(mes == 4, "Abril",
           ifelse(mes == 5, "Mayo", "Junio a agosto"))))
table(periodo, con_pio_3m = !is.na(datos$pio3m))

# Comparar la PIO inicial de los ojos con y sin dato
for (v in c("pio1s", "pio1m", "pio3m")) {
  hay_pio0 <- !is.na(datos$pio0)
  con_dato <- !is.na(datos[[v]][hay_pio0])
  inicial <- datos$pio0[hay_pio0]
  cat("\n", v, ": con dato n =", sum(con_dato),
      "media =", round(mean(inicial[con_dato]), 2),
      "| sin dato n =", sum(!con_dato),
      "media =", round(mean(inicial[!con_dato]), 2), "\n")
  print(t.test(inicial[con_dato], inicial[!con_dato]))
  print(wilcox.test(inicial[con_dato], inicial[!con_dato],
                    exact = FALSE, correct = TRUE))
}

# 31.1 INTERPRETACION

# La PIO a los tres meses solo existe para operaciones de marzo y
# abril de 2023 (y una de mayo). Ademas, los ojos con dato partian
# de una PIO inicial mayor (25.3 frente a 22.1; Welch p = 0.026),
# lo que puede exagerar la reduccion. A la semana y al mes no hay
# diferencia significativa.


# 32. OTRAS VARIABLES (35 OJOS CON DATO A LOS TRES MESES)

# Correlacion de Spearman con la PIO final y con la reduccion
for (v in c("edad", "farm0", "impactos", "energia_total")) {
  for (y in c("pio3m", "red3m")) {
    ok <- !is.na(ojos_3m[[v]])
    cs <- suppressWarnings(
      cor.test(ojos_3m[[v]][ok], ojos_3m[[y]][ok],
               method = "spearman", exact = FALSE)
    )
    cat(v, "frente a", y, ": n =", sum(ok),
        " rho =", round(cs$estimate, 3),
        " p =", signif(cs$p.value, 3), "\n")
  }
}

# Sexo
aggregate(cbind(pio0, pio3m, red3m) ~ sexo, data = ojos_3m, FUN = mean)
table(ojos_3m$sexo)
t.test(red3m ~ sexo, data = ojos_3m)

# Ojo intervenido
aggregate(cbind(pio0, pio3m, red3m) ~ ojo, data = ojos_3m, FUN = mean)
table(ojos_3m$ojo)
t.test(red3m ~ ojo, data = ojos_3m)

# Tipo de glaucoma
aggregate(cbind(pio0, pio3m, red3m) ~ tipo3, data = ojos_3m, FUN = mean)
table(ojos_3m$tipo3)
kruskal.test(red3m ~ tipo3, data = ojos_3m)

# 32.1 INTERPRETACION

# Ninguna de estas variables esta relacionada con la PIO final
# ni con la reduccion (todos los p > 0.10): sexo (p = 0.46),
# ojo (p = 0.106) y tipo de glaucoma (p = 0.74). Solo la PIO
# inicial esta relacionada con la evolucion.


# 33. NUMERO DE FARMACOS ANTES Y DESPUES (TEST DE WILCOXON)

for (v in c("farm1m", "farm3m")) {
  ok <- !is.na(datos$farm0) & !is.na(datos[[v]])
  cambio <- datos[[v]][ok] - datos$farm0[ok]
  cat("\n", v, ": n =", sum(ok),
      " media inicial =", round(mean(datos$farm0[ok]), 2),
      " media posterior =", round(mean(datos[[v]][ok]), 2),
      " cambio medio =", round(mean(cambio), 2),
      " bajan/igual/suben =", sum(cambio < 0), sum(cambio == 0),
      sum(cambio > 0), "\n")
  print(suppressWarnings(
    wilcox.test(datos$farm0[ok], datos[[v]][ok], paired = TRUE,
                exact = FALSE, correct = TRUE)
  ))
}

# 33.1 INTERPRETACION

# Al mes (n = 62) el numero de farmacos baja de media 0.18
# (p = 0.139) y a los tres meses (n = 33) sube 0.06 (p = 0.790).
# Ningun cambio es significativo.


# 34. ANALISIS DE SENSIBILIDAD (OJOS CON DATO A LOS TRES MESES)

resumen_sensibilidad <- function(d) {
  modelo <- lm(pio3m ~ pio0, data = d)
  ic <- confint(modelo)["pio0", ]
  c(n = nrow(d),
    reduccion = mean(d$pio0 - d$pio3m),
    p_t = t.test(d$pio0, d$pio3m, paired = TRUE)$p.value,
    r = cor(d$pio0, d$pio3m),
    p_r = cor.test(d$pio0, d$pio3m)$p.value,
    pendiente = unname(coef(modelo)["pio0"]),
    pend_inf = unname(ic[1]),
    pend_sup = unname(ic[2]))
}

# a) Analisis principal
round(resumen_sensibilidad(ojos_3m), 4)

# b) Sin el caso mas atipico (PIO 40 y 43 mmHg)
sin_atipico <- ojos_3m[!(ojos_3m$pio0 == 40 & ojos_3m$pio3m == 43), ]
round(resumen_sensibilidad(sin_atipico), 4)

# c) Un dato por paciente (media de sus ojos)
por_paciente <- aggregate(cbind(pio0, pio3m) ~ paciente,
                          data = ojos_3m, FUN = mean)
nrow(por_paciente)
round(resumen_sensibilidad(por_paciente), 4)

reduccion_paciente <- por_paciente$pio0 - por_paciente$pio3m
sd(reduccion_paciente)
t.test(por_paciente$pio0, por_paciente$pio3m, paired = TRUE)$conf.int
wilcox.test(por_paciente$pio0, por_paciente$pio3m, paired = TRUE,
            exact = FALSE, correct = TRUE)

# 34.1 INTERPRETACION

# Los resultados son parecidos en los tres analisis: la reduccion
# media es de unos 7 mmHg (6.83, 7.12 y 7.25) y la pendiente es
# siempre menor que 1 (0.52, 0.37 y 0.36).
# Con un dato por paciente (24 pacientes) la reduccion media es
# 7.25 mmHg (IC 95 %: 4.7 a 9.8; Wilcoxon p < 0.001).
# Por tanto, las conclusiones no dependen del caso atipico ni de
# contar dos veces a algunos pacientes.

library(tidyverse)
library(readr)
library(stringi)
library(GGally) 
library(corrplot) 

setwd(dirname(rstudioapi::getSourceEditorContext()$path))
baseSN <- read_csv("dipu2.csv")


corrplot2 <- function(data,
                      method = "pearson",
                      sig.level = 0.05,
                      order = "original",
                      diag = FALSE,
                      type = "upper",
                      tl.srt = 90,
                      number.font = 1,
                      number.cex = 1,
                      mar = c(0, 0, 0, 0)) {
  library(corrplot)
  data_incomplete <- data
  data <- data[complete.cases(data), ]
  mat <- cor(data, method = method)
  cor.mtest <- function(mat, method) {
    mat <- as.matrix(mat)
    n <- ncol(mat)
    p.mat <- matrix(NA, n, n)
    diag(p.mat) <- 0
    for (i in 1:(n - 1)) {
      for (j in (i + 1):n) {
        tmp <- cor.test(mat[, i], mat[, j], method = method)
        p.mat[i, j] <- p.mat[j, i] <- tmp$p.value
      }
    }
    colnames(p.mat) <- rownames(p.mat) <- colnames(mat)
    p.mat
  }
  p.mat <- cor.mtest(data, method = method)
  col <- colorRampPalette(c("#BB4444", "#EE9988", "#FFFFFF", "#77AADD", "#4477AA"))
  corrplot(mat,
           method = "color", col = col(200), number.font = number.font,
           mar = mar, number.cex = number.cex,
           type = type, order = order,
           addCoef.col = "black", # add correlation coefficient
           tl.col = "black", tl.srt = tl.srt, # rotation of text labels
           # combine with significance level
           p.mat = p.mat, sig.level = sig.level, insig = "blank",
           # hide correlation coefficients on the diagonal
           diag = diag
  )
}


# Definir el restrictivo
restrictivo <- c("ciencia", "tecnica", "conocimiento", "saber") %>% paste(collapse = "|")

#Vamos a crear dos vectores, uno donde estan restringidos y otro en dode no lo estan

restringidos<-c("valores", "instituciones_tecnicas", "herramientas_gobierno", "temporalidades",
                "indicadores_cuantitativos", "redes_institucionales", "vinculos_internacionales", 
                "trayectorias_del_saber", "disputa_de_saberes", "autenticidad_legitimidad")


#Este es opcional porque else ya me los da por defecto 
NO_restringidos<-c ("figuras", "fundamentos","ambitos_de_intervencion","dispositivos_de_medicion", 
                  "lenguaje_de_eficacia","infrestructura_material", "infrestructura_humana", 
                  "objeto_circulante", "nacionalismo_epistemico", "Autonomia_posicionamiento_politico",
                  " Funcion_orientacion_de_la_ciencia", "Inclusion_social_democratizacion", 
                  "Institucionalizacion")

# Centralizar las categorias
categorias <- list(
  # D1: Ciencia como valor simbólico y de civilidad
  figuras = c("\\bsabio[s]*\\b", "\\bdocto\\b", "cientific[a|o]") %>% paste(collapse = "|"),
  valores = c("\\bprestigio\\b", "\\breputacion\\b", "utilidad", "bien\\scomun") %>% paste(collapse = "|"),
  fundamentos = c("\\bpatria\\b", "\\bregeneracion\\b", "ilustracion", "nacion") %>% paste(collapse = "|"),
  
  # D2: Ciencia como instrumento de planificación estatal
  instituciones_tecnicas = c("\\bconsejo\\b", "\\binstituto\\b", "\\bcomision\\b", "\\bsecretaria\\b") %>% paste(collapse = "|"),
  herramientas_gobierno = c("\\bplan\\b", "\\breforma\\b", "\\bnacionalizacion\\b", "\\breconstruccion\\b") %>% paste(collapse = "|"),
  ambitos_de_intervencion = c("\\beducacion\\stecnica\\b", "salud\\spublica\\b", "infraestructura") %>% paste(collapse = "|"),
  temporalidades = c("breconstruccion", "nacionalizacion", "expansion", "modernizacion", "institucionalizacion") %>% paste(collapse = "|"),
  
  # D3: Cuantificación y racionalidad metrológica
  indicadores_cuantitativos = c("\\btasa\\b", "\\bindice\\b","\\bcoeficiente\\b","\\bporcentaje\\b") %>% paste(collapse = "|"),
  dispositivos_de_medicion = c("\\bcenso\\b", "\\bestadistica\\b", "\\bevaluacion\\b", "\\bcuantificacion\\b") %>% paste(collapse = "|"),
  lenguaje_de_eficacia = c("\\beficacia\\b", "\\bproductividad\\b", "\\bimpacto\\b") %>% paste(collapse = "|"),
  
  # D4: infrestructuras del saber
  infrestructura_material = c("\\blaboratorio\\b", "\\bobservatorio\\b","\\bblioteca\\b") %>% paste(collapse = "|"),
  infrestructura_humana = c("\\btecnico\\b", "\\boperador\\b", "\\bdigitador\\b", "\\bcientifico\\b") %>% paste(collapse = "|"),
  redes_institucionales = c("\\bred\\b", "\\bsistema\\b", "\\barchivo\\b", "\\bbase\\sde\\sdatos\\b") %>% paste(collapse = "|"), # fixed backslash
  
  # D4.1: transferencia tecnologica y circulacíon de saberes 
  vinculos_internacionales = c("\\bintercambio\\b", "\\bmision\\b", "\\bcolaboracion\\b", "\\bprestamo\\b") %>% paste(collapse = "|"),
  objeto_circulante = c("\\btecnologia\\b", "\\bmaquina\\b", "\\binstrumento\\b") %>% paste(collapse = "|"),
  trayectorias_del_saber = c("\\bmigracion\\b", "\\badopcion\\b", "\\adaptacion\\b") %>% paste(collapse = "|"),
  
  # D5: ciencia como espacio de controvercia 
  disputa_de_saberes = c("\\bcharlatan\\b", "\\bempirismo\\b", "\\bsupersticion\\b", "\\bsaber\\spopular") %>% paste(collapse = "|"),
  autenticidad_legitimidad = c("\\bfraude\\b", "\\bmetodo\\b", "\\bprueba\\b", "\\bcertificacion\\b", "\\bevidencia\\b") %>% paste(collapse = "|"),
  nacionalismo_epistemico = c("\\bdependencia\\b", "\\bautonomia\\scientifica\\b", "\\bciencia\\snacional\\b", "\\bsaber\\sextranjero\\b") %>% paste(collapse = "|"),
  
  # D5.1: Atributos, adjetivos y calificaciones de la ciencia 
  Autonomia_posicionamiento_politico = c("\\bciencia\\snacional\\b", "\\bciencia\\ssocialista\\b","\\bciencia\\sneoliberal\\b", 
                                         "\\bciencia\\scolaboracionista\\b", "\\bciencia\\sindependiente\\b") %>% paste(collapse = "|"),
  Funcion_orientacion_de_la_ciencia = c("\\bciencia\\saplicada\\b", "\\bciencia\\spura\\b", "\\bciencia\\sexperimental\\b") %>% paste(collapse = "|"),
  Inclusion_social_democratizacion = c("\\bciencia\\spopular\\b", "\\bciencia\\spatriotica\\b") %>% paste(collapse = "|"),
  Institucionalizacion = c("\\bciencia\\soficial\\b", "\\bciencia\\sindustrial\\b") %>% paste(collapse = "|")
)

# Iterar con funciones actualizadas

for(i in 1:length(categorias)){
  cate<-categorias[i]
 dum<- names(cate) %in% restringidos
 if(dum==T){
   baseSN[names(cate)]<-ifelse(
     str_detect(baseSN$contenido, restrictivo),
     str_count(baseSN$contenido, cate[[1]]),
     0)
 }else{ baseSN[names(cate)]<-str_count(baseSN$contenido, cate[[1]])}
}





# Nombres de las columnas de cuenta
columnas_cuenta <- names(categorias)

# Agrupar por año
tabla_completa <- baseSN %>%
  group_by(year) %>%
  # Aplicar la función sum a todas las columnas
  summarize(across(all_of(columnas_cuenta), ~sum(.x, na.rm = TRUE)), .groups = 'drop')


# Transformar a cuenta larga
tabla_largaC <- tabla_completa %>%
  pivot_longer(
    cols = all_of(columnas_cuenta),
    names_to = "categoria",
    values_to = "frecuencia"
  )

# Plot de correlación

plot_correlation <- function(data, column_names, title_suffix = "") {
  cor_data <- data %>% select(all_of(column_names))
  
  # Calcular correlación
  correlaciones <- cor(cor_data, use = "complete.obs")
  
  # Checar para errores por 0 desviación estándar
  if(any(apply(cor_data, 2, sd, na.rm=TRUE) == 0)) {
    warning(paste("Correlación para", title_suffix, "skipped: Una o más columnas tienen DE 0."))
    return(NULL)
  }
  
  # Visualización de correlaciones
  corrplot(correlaciones, method = "circle", type = "upper", 
           tl.col = "black", tl.srt = 45, addCoef.col = "black",
           title = paste("Correlaciones", title_suffix),
           mar=c(0,0,1,0)) 
}

# Definir grupos para plot de correlación
correlacion_grupos <- list(
  D1 = c("figuras", "valores", "fundamentos"),
  D3 = c("indicadores_cuantitativos", "dispositivos_de_medicion", "lenguaje_de_eficacia")
)


# Aplicar la función para todos los grupos
invisible(map(names(correlacion_grupos), ~{
  plot_correlation(tabla_completa, correlacion_grupos[[.x]], title_suffix = .x)
}))

# Plot de evolución completa

################################################################################
#Relativas

# Calcular N: total de palabras por documento 
baseSN$N <- str_count(baseSN$contenido, "\\S+")  

# Calcular CR  para cada categoría
# Dividir cada categoría entre N y multiplicar por 10000 
categorias_names <- names(categorias)

for(cat in categorias_names) {
  baseSN[[paste0("CR_", cat)]] <- 10000 * baseSN[[cat]] / baseSN$N
}

# Ahora actualizar tabla_completa con las nuevas columnas relativas

tabla_completa2 <- baseSN %>%
  group_by(year) %>%
  summarize(
    across(all_of(columnas_cuenta), ~sum(.x, na.rm = TRUE)),
    N_total = sum(N, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    across(all_of(columnas_cuenta), ~ 10000 * .x / N_total, .names = "CR_{.col}")
  )

# Aplicar la función para todos los grupos
invisible(map(names(correlacion_grupos), ~{
  analysis_correlation(tabla_completa, correlacion_grupos[[.x]], title_suffix = .x)
}))

# Plot de evolución completa


################################################################################
#Relativas

# Calcular N: total de palabras por documento 
baseSN$N <- str_count(baseSN$contenido, "\\S+")  

# Calcular CR  para cada categoría
# Dividir cada categoría entre N y multiplicar por 10000 
categorias_names <- names(categorias)

for(cat in categorias_names) {
  baseSN[[paste0("CR_", cat)]] <- 10000 * baseSN[[cat]] / baseSN$N
}

# Ahora actualizar tabla_completa con las nuevas columnas relativas

tabla_completa2 <- baseSN %>%
  group_by(year) %>%
  summarize(
    across(all_of(columnas_cuenta), ~sum(.x, na.rm = TRUE)),
    N_total = sum(N, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    across(all_of(columnas_cuenta), ~ 10000 * .x / N_total, .names = "CR_{.col}")
  )

# Crear una versión con frecuencias relativas
tabla_completa_CR <- baseSN %>%
  group_by(year) %>%
  summarize(
    across(all_of(paste0("CR_", categorias_names)), ~mean(.x, na.rm = TRUE)),
    .groups = 'drop'
  )

tablalargaC2<-
  tabla_completa2 %>%
  pivot_longer(cols=-year) %>% distinct() %>%
  subset(str_detect(name, "CR_"))

tabladim<-tibble()
for(i in 1:length(correlacion_grupos)) {
  df<-tibble(
    dimension=names(correlacion_grupos[i]), 
    categoria=correlacion_grupos[[i]]
  )
  tabladim<-rbind(tabladim, df)
}
tabladim2<-tibble()
for(i in 1:length(correlacion_grupos)) {
  df<-tibble(
    dimension=names(correlacion_grupos[i]), 
    name=paste0("CR_",correlacion_grupos[[i]])
  )
  tabladim2<-rbind(tabladim2, df)
}

tablalarga1<-left_join(tabla_largaC, tabladim )
tablalarga2<- left_join(tablalargaC2, tabladim2)
corres<-tablalarga2 %>% subset(!is.na(dimension), select=-dimension) %>% pivot_wider(names_from=name, values_from=value)
correlativas <- cor(corres%>% select(-year), use = "complete.obs", method = "pearson")
correlativas
test<-rcorr(as.matrix(corres%>% select(-year)))
corrtotal<-correlation(corres%>% select(-year),
                       include_factors = TRUE, method = "auto"
)

png("nuevocorr.png")
corrplot2(corres%>% select(-year))
dev.off()
write_csv(corrtotal, "correlatest.csv")



tablalarga1<-left_join(tabla_largaC, tabladim )
png("todasdimensionesabs.png")
ggplot(tablalarga1 , aes(x=year, y=frecuencia, fill=dimension))+geom_col(position="stack")
dev.off()
png("todasdimensionesbabs.png")
ggplot(tablalarga2 %>% subset(!str_detect(dimension, "D1")), aes(x=year, y=value, col=dimension))+geom_smooth()
dev.off()

tablalarga2<-left_join(tablalargaC2, tabladim2)
png("todasdimensionesrel.png")
ggplot(tablalarga2 , aes(x=year, y=value, fill=dimension))+geom_col(position="stack")
dev.off()
png("todasdimensionesbrel.png")
ggplot(tablalarga2 %>% subset(!str_detect(dimension, "D1")), aes(x=year, y=value, col=dimension))+geom_smooth()
dev.off()

















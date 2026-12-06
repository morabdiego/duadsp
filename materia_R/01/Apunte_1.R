?mtcars

summary(mtcars, digits = 3)

library(tidyverse)

mtcars2  <-  mtcars %>% 
  mutate(
    vs   = factor(vs, labels = c("V", "S")),
    am   = factor(am, labels = c("automatic", "manual")),
    cyl  = ordered(cyl), # ordered permite crear un factor cuyos niveles se asumen ordenados
    gear = ordered(gear),
    carb = ordered(carb),
  )

summary(mtcars2)

table(mtcars2$cyl,dnn= 'N° cilindros') # con la opción dnn asignamos un nombre a la variable 
# de la cual se obtuvo la frecuencia

table(mtcars2$cyl,mtcars2$am, dnn= c('N° cilindros', 'Transmisión'))

proportions(table(mtcars2$cyl,mtcars2$am, dnn= c('N° cilindros', 'Transmisión')))

#install.packages("janitor")

library("janitor")

tabla_tabyl<- mtcars2 %>% 
  tabyl(cyl,am) %>% # frecuencia absoluta de cyl y am
  adorn_percentages('all')%>% # se pasa a calcular las frecuencias relativas de toda la tabla
  adorn_pct_formatting() %>%  # las frecuencias relativas se muestran en porcentaje del total
  adorn_ns()%>% # se agrega la frecuencia absoluta en paréntesis
  adorn_title( # se introducen los nombres de las columnas
    placement = "top", 
    row_name = "N° cilindros", 
    col_name = "Transmisión"
  )

class(tabla_tabyl)  

tabla_tabyl

rango_mpg <-  max(mtcars$mpg) - min(mtcars$mpg)
rango_mpg 

amplitud_intervalo <-  rango_mpg / 4
amplitud_intervalo

#

table(cut(mtcars$mpg, breaks = 4, right = FALSE))

#

tabla_freq <-  table(cut(mtcars$mpg, breaks = 4, right = FALSE)) #frec. absolutas

tabla_freq_acu <-  cumsum(tabla_freq) #frec. absolutas acumuladas

tabla_freq_rel <-  tabla_freq / margin.table(tabla_freq) # frec. relativas

tabla_freq_rel_acu <-  cumsum(tabla_freq_rel) # frec. relativas acumuladas

tablas_frecuencias <- data.frame(intervalos = names(tabla_freq), freqa = as.numeric(tabla_freq), 
                                 freqaa = as.numeric(tabla_freq_acu), freqr = as.numeric(tabla_freq_rel),
                                 freqra = as.numeric(tabla_freq_rel_acu))

names(tablas_frecuencias) <- c('Intervalos','F. absoluta','F. absoluta acum.','F. relativa', 'F.-relativa-acum.')

tablas_frecuencias


#

tabla_freq2 <-  table(cut(mtcars$mpg, breaks = 5, right = FALSE)) #frec. absolutas

tabla_freq_acu2 <-  cumsum(tabla_freq2) #frec. absolutas acumuladas

tabla_freq_rel2 <-  tabla_freq2 / margin.table(tabla_freq2) # frec. relativas

tabla_freq_rel_acu2 <-  cumsum(tabla_freq_rel2) # frec. relativas acumuladas

tablas_frecuencias2 <- data.frame(intervalos = names(tabla_freq2), freqa = as.numeric(tabla_freq2), 
                                  freqaa = as.numeric(tabla_freq_acu2), freqr = as.numeric(tabla_freq_rel2),
                                  freqra = as.numeric(tabla_freq_rel_acu2))

names(tablas_frecuencias2) <- c('Intervalos','F. absoluta','F. absoluta acum.','F. relativa', 'F.-relativa-acum.')

tablas_frecuencias2

#

hist(mtcars$mpg ,breaks = c(10, 16, 22, 28, 34), right = FALSE, xlab = 'mpg', ylab = 'Frequencia', main = '')


#

hist(mtcars$mpg,right=FALSE, xlab = 'mpg', ylab = 'Frequencia', main = '',col = 'skyblue')


#

histograma <- hist(mtcars$mpg, right = FALSE, plot = FALSE)
histograma


hist(mtcars$mpg, right = FALSE, freq = FALSE, xlab = 'mpg', ylab = 'Densidad', main = '',col = 'lightgreen')


sum(histograma$density[1:3])*5

#

f_med_posicion <-  function(x)  {c(
  as.numeric(quantile(x, probs = c(0.10))), #primer decil
  as.numeric(quantile(x, probs = c(0.25))), #primer cuartil
  mean(x), #media
  median(x),#mediana = segundo cuartil
  as.numeric(quantile(x, probs = c(0.75))), #tercer cuartil
  as.numeric(quantile(x, probs = c(0.90))) #último decil
)}

data.frame("Medida" = rbind("Primer decil", "Primer cuartil", "Media", "Mediana", "Tercer cuartil", "Último decil"), # rbind combina los elementos dados en un nuevo vector por filas
           apply(select_if(mtcars2, is.numeric), 2, f_med_posicion))


#

boxplot(mpg ~ cyl, data = mtcars2, # ~ indica una fórmula, siendo mpg la variable numérica divida entre los niveles de cyl
        col = c("cadetblue", "darkorchid1", "skyblue"),
        xlab = "cyl : N° de cilindros", ylab = "mpg: millas/galón" )

#

mtcars2 %>% 
  filter(cyl==8) %>% 
  select(mpg) %>% 
  arrange(mpg) 

#

f_med_dispersion <-  function(x)  {c(
  max(x) - min(x),     # rango 
  var(x),              # varianza
  sd(x),               # desvío estándar
  (sd(x)/mean(x))      # coeficiente de variación
)}

data.frame("Medida" = rbind("Rango", "Varianza", "Desvío estándar", "Coeficiente de variación"),
           apply(select_if(mtcars2, is.numeric), 2, f_med_dispersion))

#

# install.packages("EnvStats")

library("EnvStats")

f_med_forma <-  function(x)  {c(
  skewness(x), #Coeficiente de asimetría de Fisher, es la opción por default
  kurtosis(x, excess = FALSE) # La opción excess = FALSE permite conocer el
  # Coeficiente de curtosis estándar 
)}

data.frame("Medida"=rbind('Coeficiente de asimetría de Fisher','Coeficiente de curtosis'),
           apply(select_if(mtcars2,is.numeric), 2, f_med_forma)
)

#

par(mfcol=c(2, 2)) #número de filas y columnas que tiene el gráfico
hist(mtcars2$hp, prob = TRUE, xlab = 'hp', ylab = 'Densidad', main = '',col = 'lightgreen')                   
lines(density(mtcars2$hp),lwd = 1.5) # se grafica la densidad, lwd indica el grosor de la línea
abline(v = mean(mtcars2$hp), col = 'red', lwd = 1.5) # se grafica la media
hist(mtcars2$wt, prob = TRUE, xlab = 'wt', ylab = 'Densidad', main = '',col = 'grey')                   
lines(density(mtcars2$wt), lwd = 1.5)
abline(v = mean(mtcars2$wt), col ='red',lwd = 1.5)
hist(mtcars2$qsec, prob = TRUE, xlab = 'qsec', ylab = 'Densidad', main = '', col = 'orange')                   
lines(density(mtcars2$qsec),lwd = 1.5)
abline(v = mean(mtcars2$qsec),col='red',lwd = 1.5)
hist(mtcars2$disp, prob = TRUE, xlab = 'disp', ylab = 'Densidad', main = '',col = 'skyblue')                   
lines(density(mtcars2$disp),lwd = 1.5)
abline(v = mean(mtcars2$disp), col = 'red', lwd = 1.5)

#

ggplot(mtcars2, aes(x = hp)) + 
  geom_histogram(aes(y = after_stat(density)), #se calcula primero la densidad, luego se grafica
                 fill = "lightgreen", 
                 color = "black",
                 breaks=hist(mtcars2$hp,plot = FALSE)$breaks) + # usamos los mismos intervalos
  geom_density(color = "blue", size = 1.5) +
  geom_vline(aes(xintercept = mean(hp)), # línea vertical
             color = "red", 
             size = 1.5) +
  labs(x = "hp", y = "Densidad") + # cambiamos el nombre de los ejes
  theme_classic() #definos un formato específico para el gráfico (líneas de cuadrícula, fuentes, fondo,etc.) 

#

medidas<-  function(x)  {c(  
  median(x),
  var(x),
  sd(x),
  density(x)$bw,
  skewness(x), 
  kurtosis(x, excess = FALSE) 
)}

registros<- c(10,56,NA,45,67,33,21,52,NA,14)

medidas(registros)

mean(registros)

# 

medidas<-  function(x)  {c(  
  median(x,na.rm= TRUE),
  var(x,na.rm= TRUE),
  sd(x,na.rm= TRUE),
  density(x,na.rm= TRUE)$bw,
  skewness(x,na.rm= TRUE), 
  kurtosis(x, excess = FALSE,na.rm= TRUE) 
)}

medidas(registros)

mean(registros,na.rm= TRUE)

# Valores atípicos

boxplot.stats((mtcars2 %>% filter(cyl==8))$mpg)$stats

boxplot.stats((mtcars2 %>% filter(cyl==8))$mpg)$out
#
outliers_1 <- boxplot.stats((mtcars %>% filter(cyl==8))$mpg)$out

mtcars2[which(mtcars2$mpg %in% outliers_1 ),]

# 
# install.packages("rstatix")
library(rstatix)
#----------------------------------------------
# Mi variable de interés acá es la cognición:
# Un promedio de pruebas cognitivas.
#----------------------------------------------

# Análisis Exploratorio

# Llamar a las librerías
library(ggplot2)
library(data.table)
library(dplyr)
library(lme4) # usada para modelos mixtos

# Importo la base de datos
df <- fread("C:/Users/Nico/Downloads/basedatos.csv")

df$Eventos <- factor(df$Eventos,
                     levels = c("base","6m","12m",
                                "18m","24m"))

View(df)

# Visualizar
ggplot(df, aes(x = center, 
               y = global_composite,
               fill = Arm))+ # Brazo de intervención
  geom_boxplot()+
  labs(x = "Cognición global",
       title = "Rendimiento cognitivo a grosso-modo")+
  #facet_grid(~ Eventos)+
  theme_bw()+
  coord_flip()+
  theme(plot.title = element_text(hjust = 0.5))

# global_composite = Rendimiento cognitivo
# Arm = brazo de intervención
# center = País de pertenencia 
# Sociodemográficas = age + sex + education
# Eventos + visits = El tiempo -> las medidas 


#----------------------------------------------------------------

# Cómo construir un modelo lineal mixto en R

Modelo <- lmer(global_composite ~ 
                 #Efectos Fijos
                 Arm * visits +
                 #Efectos Aleatorios
                 (1 + visits | id)+
                 (1 | center), 
               data = df)

summary(Modelo)










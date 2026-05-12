# la funcion rm() elimina los objetos en R
rm(list=ls())

# las funciones survey(), srvyr() permiten el manejo de muestras complejas
require(tidyverse);require(dplyr);require(survey);require(srvyr)

# directorio de trabajo
setwd('C:/Users/Diego B Vargas/Documents/PPGDR Doutorado/Disciplinas/Metodología Cuantitativa/tesis')

# tablas de datos 
viviendas <- read_csv('viviendas.csv')
hogares <- read_csv('hogares.csv')
poblacion <- read_csv('poblacion.csv')

# union de tablas con la funcion merge()
enigh2022a <- merge(viviendas,hogares)
enigh2022b <- merge(enigh2022a,poblacion)

# variable seguridad alimentaria
enigh2022b <- enigh2022b|>
  mutate(seguridad2_2022=if_else(acc_alim2==1,1,0),
         seguridad4_2022=if_else(acc_alim4==1,1,0),
         seguridad5_2022=if_else(acc_alim5==1,1,0),
         seguridad6_2022=if_else(acc_alim6==1,1,0),
         acc_alim7=replace_na(acc_alim7,0),
         seguridad7_2022=if_else(acc_alim7==1,1,0),
         acc_alim8=replace_na(acc_alim8,0),
         seguridad8_2022=if_else(acc_alim8==1,1,0),
         acc_alim10=replace_na(acc_alim10,0),
         acc_alim11=replace_na(acc_alim11,0),
         seguridad11_2022=if_else(acc_alim11==1,1,0),
         acc_alim12=replace_na(acc_alim12,0),
         seguridad12_2022=if_else(acc_alim12==1,1,0),
         acc_alim13=replace_na(acc_alim13,0),
         seguridad13_2022=if_else(acc_alim13==1,1,0),
         acc_alim14=replace_na(acc_alim14,0),
         seguridad14_2022=if_else(acc_alim14==1,1,0),
         acc_alim15=replace_na(acc_alim15,0),
         seguridad15_2022=if_else(acc_alim15==1,1,0),
         acc_alim16=replace_na(acc_alim16,0),
         seguridad16_2022=if_else(acc_alim16==1,1,0),
         seguridad2022_suma=seguridad2_2022+seguridad4_2022+
           seguridad5_2022+seguridad6_2022+seguridad7_2022+
           seguridad8_2022+seguridad11_2022+seguridad12_2022+
           seguridad13_2022+seguridad14_2022+seguridad15_2022+seguridad16_2022,
         seguridad2022a=case_when(seguridad2022_suma==0&acc_alim11==0~1,
                                  seguridad2022_suma>=1&seguridad2022_suma<=2&acc_alim11==0~2,
                                  seguridad2022_suma>=3&seguridad2022_suma<=4&acc_alim11==0~3,
                                  seguridad2022_suma>=5&seguridad2022_suma<=6&acc_alim11==0~4),
         seguridad2022b=case_when(seguridad2022_suma==0&acc_alim11>0~1,
                                  seguridad2022_suma>=1&seguridad2022_suma<=3&acc_alim11>0~2,
                                  seguridad2022_suma>=4&seguridad2022_suma<=7&acc_alim11>0~3,
                                  seguridad2022_suma>=8&seguridad2022_suma<=12&acc_alim11>0~4),
         seguridad2022=case_when(seguridad2022a==1 | seguridad2022b==1~1,
                                 seguridad2022a==2 | seguridad2022b==2~2,
                                 seguridad2022a==3 | seguridad2022b==3~3,
                                 seguridad2022a==4 | seguridad2022b==4~4),
         inseguridad2022=if_else(seguridad2022==1,1,0))

table(enigh2022b$ubica_geo)

# definir estados
enigh2022b$ubica_geo <- as.numeric(enigh2022b$ubica_geo)
enigh2022b <- enigh2022b|>
  mutate(entidad2022=case_when(ubica_geo>=1000&ubica_geo<2000~01,
                               ubica_geo>=2000&ubica_geo<3000~02,
                               ubica_geo>=3000&ubica_geo<4000~03,
                               ubica_geo>=4000&ubica_geo<5000~04,
                               ubica_geo>=5000&ubica_geo<6000~05,
                               ubica_geo>=6000&ubica_geo<7000~06,
                               ubica_geo>=7000&ubica_geo<8000~07,
                               ubica_geo>=8000&ubica_geo<9000~08,
                               ubica_geo>=9000&ubica_geo<10000~09,
                               ubica_geo>=10000&ubica_geo<11000~10,
                               ubica_geo>=11000&ubica_geo<12000~11,
                               ubica_geo>=12000&ubica_geo<13000~12,
                               ubica_geo>=13000&ubica_geo<14000~13,
                               ubica_geo>=14000&ubica_geo<15000~14,
                               ubica_geo>=15000&ubica_geo<16000~15,
                               ubica_geo>=16000&ubica_geo<17000~16,
                               ubica_geo>=17000&ubica_geo<18000~17,
                               ubica_geo>=18000&ubica_geo<19000~18,
                               ubica_geo>=19000&ubica_geo<20000~19,
                               ubica_geo>=20000&ubica_geo<21000~20,
                               ubica_geo>=21000&ubica_geo<22000~21,
                               ubica_geo>=22000&ubica_geo<23000~22,
                               ubica_geo>=23000&ubica_geo<24000~23,
                               ubica_geo>=24000&ubica_geo<25000~24,
                               ubica_geo>=25000&ubica_geo<26000~25,
                               ubica_geo>=26000&ubica_geo<27000~26,
                               ubica_geo>=27000&ubica_geo<28000~27,
                               ubica_geo>=28000&ubica_geo<29000~28,
                               ubica_geo>=29000&ubica_geo<30000~29,
                               ubica_geo>=30000&ubica_geo<31000~30,
                               ubica_geo>=31000&ubica_geo<32000~31,
                               ubica_geo>=32000&ubica_geo<33000~32))

### disenho muestral complejo
# en la linea 99 se incorporan las variables del diseno
# los parametros upm, strata y weights son definidos
enigh2022comp <- enigh2022b|>
  as_survey_design(upm=upm,strata=est_dis,weights=factor)

# con la funcion survey_count se hace analisis univariado
enigh2022comp|>
  survey_count(seguridad2022)

enigh2022comp|>
  survey_count(entidad2022)|>print(n=32)

# con las funciones group_by y summarise puede obtenerse un analisis bivariado

# 01 tabla seguridad alimentaria por estado 2022
tabla_2022_seguridadxentidad <- enigh2022comp|>
  group_by(entidad2022,seguridad2022)|>
  summarise(prop=survey_mean(vartype='ci'))|>round(3)|>print(n=128)

# 01 para generar la misma tabla por colunas (chatGPT)
library(dplyr)
library(tidyr)

tabla_2022_seguridadxentidad <- enigh2022comp |>
  group_by(entidad2022, seguridad2022) |>
  summarise(prop = survey_mean(vartype = "ci", proportion = TRUE)) |>
  mutate(prop = round(prop * 100, 2)) |>  
  select(entidad2022, seguridad2022, prop) |> 
  pivot_wider(names_from = seguridad2022,  # categorias de segurança como colunas
              values_from = prop, 
              values_fill = 0)|>print(n=32) # preenche com 0 se faltar categoria

# exportar tabla 01 para excel
library(writexl)
write_xlsx(tabla_2022_seguridadxentidad,
           path = "tabla_2022_seguridadxentidad.xlsx")

# 02 tabla seguridad alimentaria por hablaind+etnia en México
# poblacion hablante o se reconoce como indigena en el pais

enigh2022indMexico <- enigh2022b|>
  mutate(indigenas=case_when(hablaind==1 | etnia==1~1,
                             hablaind==2 | etnia==2~0))

table(enigh2022indMexico$indigenas) # 86824 = 1 

enigh2022compindMexico <- enigh2022indMexico|>
  as_survey_design(upm=upm,strata=est_dis,weights=factor)

# población (absoluta) hablante+etnia en México
enigh2022compindMexico|>
  survey_count(indigenas)

tabla_2022_indMexicoxseguridad <- enigh2022compindMexico|>
  group_by(indigenas,seguridad2022)|>
  summarise(prop=survey_mean(vartype='ci'))|>round(3)|>print(n=12)

write_xlsx(tabla_2022_indMexicoxseguridad,
           path = "tabla_2022_indMexicoxseguridad.xlsx")

# 03 tabla seguridad alimentaria por hablaind en México
# poblacion hablante indigena en el pais (solamente para comparar con la tabla 02)

enigh2022hablantesMexico <- enigh2022b|>
  mutate(indigenas=case_when(hablaind==1~1,
                             hablaind==2~0))

table(enigh2022hablantesMexico$indigenas)

enigh2022comphablantesMexico <- enigh2022hablantesMexico|>
  as_survey_design(upm=upm,strata=est_dis,weights=factor)

# población (absoluta) hablante en México
enigh2022comphablantesMexico|>
  survey_count(indigenas)

tabla_2022_hablantesMexicoxseguridad <- enigh2022comphablantesMexico|>
  group_by(indigenas,seguridad2022)|>
  summarise(prop=survey_mean(vartype='ci'))|>round(3)|>print(n=12)

write_xlsx(tabla_2022_hablantesMexicoxseguridad,
           path = "tabla_2022_hablantesMexicoxseguridad.xlsx")

# 04 tabla seguridad alimentaria por hablaind+etnia por estado
# poblacion hablante o se reconoce como indigena en cada entidad

enigh2022seg_ind_ent <- enigh2022b|>
  mutate(indigenas=case_when(hablaind==1 | etnia==1~1,
                             hablaind==2 | etnia==2~0))

table(enigh2022seg_ind_ent$indigenas)

enigh2022compseg_ind_ent <- enigh2022seg_ind_ent|>
  as_survey_design(upm=upm,strata=est_dis,weights=factor)

tabla_2022_seg_ind_ent <- enigh2022compseg_ind_ent|>
  group_by(entidad2022,indigenas,seguridad2022)|>
  summarise(prop=survey_mean(vartype='ci'))|>round(3)|>print(n=384)

write_xlsx(tabla_2022_seg_ind_ent,
           path = "tabla_2022_seg_ind_ent.xlsx")

# 05 tabla seguridad alimentaria por hablaind por estado
# poblacion hablante indigena en cada entidad

enigh2022seg_hab_ent <- enigh2022b|>
  mutate(indigenas=case_when(hablaind==1~1,
                             hablaind==2~0))

table(enigh2022seg_hab_ent$indigenas)

enigh2022compseg_hab_ent <- enigh2022seg_hab_ent|>
  as_survey_design(upm=upm,strata=est_dis,weights=factor)

tabla_2022_seg_hab_ent <- enigh2022compseg_hab_ent|>
  group_by(entidad2022,indigenas,seguridad2022)|>
  summarise(prop=survey_mean(vartype='ci'))|>round(3)|>print(n=382)

write_xlsx(tabla_2022_seg_hab_ent,
           path = "tabla_2022_seg_hab_ent.xlsx")


### população absoluta hablaind=1 em Chiapas

pop_chiapas_hab <- enigh2022compindMexico |>
  filter(entidad2022 == 7, indigenas == 1) |>
  summarise(total = survey_total(vartype = "ci"))
pop_chiapas_hab

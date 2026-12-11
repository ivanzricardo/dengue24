##################################################################################
# Script para extracao de dados de AIH coim uso do microdatasus                  #
# Ultima atualizacao em: 25/08/2021 (ivanzricardo@gmail.com)                     #
############################ INICIO ##############################################

#Instalar o pacote devtools  e depois o microdatasus para download e leitura dos arquivos
install.packages("devtools")
install.packages("tidyverse")
devtools::install_github("rfsaldanha/microdatasus")#como ele ainda não está no CRAN, vc precisa instalar usando o devtools

#Chamar o pacote microdatasus
library(microdatasus)#Mias informações: https://github.com/rfsaldanha/microdatasus/blob/master/README.md
library(tidyverse)#Esse é hoje o pacote essencial para manipulação de dados no R. Acostume-se a sempre chamá-lo
library(read.dbc)
library(eeptools)



##################### AGE RANGE GROUPS ################
#SINAN DATA
#LOAD THE DATA
#CASES
sinan = read.dbc("DENGBR24.dbc")
sinan =  process_sinan_dengue(sinan)

#create the age range
sinan$IDADEanos = as.numeric(sinan$IDADEanos)
sinan <- sinan %>% 
  mutate(age_range = case_when(IDADEanos < 5 ~ '00 to 04',
                               IDADEanos >= 5 & IDADEanos < 10 ~ '05 to 09',
                               IDADEanos >= 10 & IDADEanos < 15 ~ '10 to 14',
                               IDADEanos >= 15 & IDADEanos < 20 ~ '15 to 19',
                               IDADEanos >= 20 & IDADEanos < 30 ~ '20 to 29',
                               IDADEanos >= 30 & IDADEanos < 40 ~ '30 to 39',
                               IDADEanos >= 40 & IDADEanos < 50 ~ '40 to 49',
                               IDADEanos >= 50 & IDADEanos < 60 ~ '50 to 59',
                               IDADEanos >= 60 & IDADEanos < 70 ~ '60 to 69',
                               IDADEanos >= 70 & IDADEanos < 80 ~ '70 to 79',
                               IDADEanos >= 80 ~ '80 or more',
  ))

# Criar tabela de casos: linhas = faixa etária; colunas = UF x sexo
tabela_age_uf_sexo <- sinan %>% 
  count(age_range, SG_UF_NOT, CS_SEXO) %>%      # agrupa e conta casos
  unite("UF_SEXO", SG_UF_NOT, CS_SEXO, sep = "_") %>%  # combina UF e sexo
  pivot_wider(
    names_from = CS_SEXO,
    values_from = n,
    values_fill = 0                   # preenche ausências com zero
  ) %>%
  arrange(age_range)


# Criar tabela de óbitos: linhas = faixa etária; colunas = UF x sexo
death_by_age_sex_br <- sinan %>% 
  filter(EVOLUCAO =="Óbito por dengue") %>%
  count(age_range, CS_SEXO) %>%      # agrupa e conta casos
  pivot_wider(
    names_from = CS_SEXO,
    values_from = n,
    values_fill = 0                   # preenche ausências com zero
  ) %>%
  arrange(age_range)


death_by_age_sex_uf <- sinan %>% 
  filter(EVOLUCAO =="Óbito por dengue") %>%
  count(age_range, SG_UF_NOT, CS_SEXO) %>%      # agrupa e conta casos
  unite("UF_SEXO", SG_UF_NOT, CS_SEXO, sep = "_") %>%  # combina UF e sexo
  pivot_wider(
    names_from = UF_SEXO,
    values_from = n,
    values_fill = 0                   # preenche ausências com zero
  ) %>%
  arrange(age_range)

#group hospitalizations age
hosp_by_age <-sinan %>% 
  filter(HOSPITALIZ =="Sim") %>%
  group_by(age_range) %>%  
  summarise(hosp = n()) %>% 
  arrange(-hosp)

#join and calculate the rate
hosp_by_age_rate <- hosp_by_age %>% 
  left_join(cases_by_age, by = c("age_range"))

hosp_by_age_rate$hosp_rate <-  hosp_by_age_rate$hosp/(hosp_by_age_rate$cases)


#group deaths by age
death_by_age <-sinan %>% 
  filter(HOSPITALIZ =="Sim") %>%
  group_by(age_range) %>%  
  summarise(hosp = n()) %>% 
  arrange(-hosp)

#save data
write.csv2(hosp_by_age_rate, "hospitalização por idade.csv")
write.csv2(death_by_age_sex_br, "óbito por idade BR.csv")

############# HOSPITALIZATION AND FATALITY RATE BY AGE ###################
#SIH DATA
#LOAD THE DATA
#HOSPITALIZATIONS
aih = read.dbc("db_dengue_aih_niteroi_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_manaus_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_fortaleza_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_belo_horizonte_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_sao_paulo_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_campo_grande_2008_2019.dbc")
aih = read.dbc("db_dengue_aih_goiania_2008_2019.dbc")
aih = process_sih(aih)

#create the age of admission based on date of admission and date of birth
aih$dt_hosp <- as.Date(aih$DT_INTER, "%Y-%m-%d")
aih$dt_birth <- as.Date(aih$NASC, "%Y-%m-%d")
aih <- aih %>% 
  mutate(age_hosp = age_calc(aih$dt_birth,aih$dt_hosp, 
                             units = "years"))
#create the age range
aih <- aih %>% 
  mutate(age_range = case_when(age_hosp < 20 ~ '00 to 19',
                               age_hosp >= 20 & age_hosp < 40 ~ '20 to 39',
                               age_hosp >= 40 & age_hosp < 60 ~ '40 to 59',
                               age_hosp >= 60 & age_hosp < 80 ~ '60 to 79',
                               age_hosp >= 80 ~ '80 or more',
  ))

#group hospitalizations by age
aih_by_age <-aih %>% 
  group_by(age_range) %>%  
  summarise(hosp = n()) %>% 
  arrange(-hosp)

#group nonclassic (hemorrhagic) by age
nonclassic_by_age <-aih %>% 
  filter(PROC_REA !="0303010010") %>%
  group_by(age_range) %>%  
  summarise(nonclassic = n()) %>% 
  arrange(-nonclassic)

#join and calculate the rate
aih_by_age_rate <- nonclassic_by_age %>% 
  left_join(aih_by_age, by = c("age_range"))

aih_by_age_rate$nonclassic_rate <-  aih_by_age_rate$nonclassic/(aih_by_age_rate$hosp)

#save data
write.csv2(aih_by_age_rate, "hemorragica por idade.csv")

#cafe-fatality ratio
#group deaths by age
hosp_death_by_age <-aih %>% 
  filter(MORTE =="Sim") %>%
  group_by(age_range) %>%  
  summarise(death = n()) %>% 
  arrange(-death)

#join and calculate the rate
hosp_death_by_age_rate <- aih_by_age %>% 
  left_join(hosp_death_by_age, by = c("age_range"))

hosp_death_by_age_rate$death_rate <-  hosp_death_by_age_rate$death/(hosp_death_by_age_rate$hosp)

write.csv2(hosp_death_by_age_rate, "letalidade hospitalar por idade.csv")


#group cost of hospitalizations by age and severity
costs_by_age <-aih %>% 
  group_by(age_range, PROC_REA) %>%  
  summarise(cost = mean(as.numeric(VAL_TOT))) %>% 
  arrange(-cost)

aih_custos =  costs_by_age %>%
  spread(PROC_REA, cost)

colnames(aih_custos)[2:3] <- c("Classic","Nonclassic")

aih_custos$Nonclassic= aih_custos$Classic + aih_custos$Nonclassic

write.csv2(aih_custos, "custo hospitalar por idade.csv")


##### FIM #####
#Fazer o download da base e arquivos desejados

dados <- fetch_datasus(year_start = 2019, month_start = 1, year_end = 2019, month_end = 12, information_system = "SIH-RD") #Acho que não tem como filtrar direto os dados de UF no download. Você terá que incluir o filtro da UF depois

#Fazer o filtro dos casos de internações relacionadas à dengue
dados_dengue <- filter(dados, #esses são critérios que usei na COVID-19. É aqui que vc precisa quebrar a cabeça para trabalhar nos seus critérios
                             DIAG_PRINC %in% c("U071","U072", "B342", "B972") | 
                               DIAGSEC1 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC2 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC3 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC4 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC5 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC6 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC7 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC8 %in% c("U071","U072", "B342", "B972") |
                               DIAGSEC9 %in% c("U071","U072", "B342", "B972") |
                               DIAG_SECUN %in% c("U071","U072", "B342", "B972") |
                               CID_NOTIF %in% c("U071","U072", "B342", "B972") | 
                               CID_ASSO %in% c("U071","U072", "B342", "B972") | 
                               CID_MORTE %in% c("U071","U072", "B342", "B972") |
                               PROC_SOLIC %in% c("0802010296","0802010300","0802010318","0303010223")|
                               PROC_REA %in% c("0802010296","0802010300","0802010318","0303010223"))


#Salve o banco filtrado para não ter retrabalho
write_csv2(dados_dengue, path = "aih_dados_dengue_2020.csv")

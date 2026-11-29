library(ggplot2)
library(dplyr)
library(shiny)
library(arrow)
library(lubridate)
library(geobr)
library(ggiraph)
library(sf)
library(DT)

df2014 <- read_parquet(paste0(getwd(),"/data/sinasc_2014.parquet"),
                       col_select = c(LOWBIRTHWEIGHT, DTNASC_padded, UF, REGIAO, RACACOR_MAE, PESO, PARTO, 
                                      IND_CESAREA, IDADEPAI, IDADEMAE, CONSULTAS, ESCOLARIDADE_MAE, 
                                      ESTCIVMAE, IND_MAE_ADOLESCENTE, IND_MAE_35MAIS, SEXO, LOCNASC))
df2024 <- read_parquet(paste0(getwd(),"/data/sinasc_2024.parquet"),
                       col_select = c(LOWBIRTHWEIGHT, DTNASC_padded, UF, REGIAO, RACACOR_MAE, PESO, PARTO, 
                                      IND_CESAREA, IDADEPAI, IDADEMAE, CONSULTAS, ESCOLARIDADE_MAE, 
                                      ESTCIVMAE, IND_MAE_ADOLESCENTE, IND_MAE_35MAIS, SEXO, LOCNASC))

df = bind_rows(df2014, df2024)

df = df %>%
  mutate(
    INDICADORA = 1:nrow(df),
    YEAR = year(DTNASC_padded)
  )

rm(df2014, df2024)


df_state_map = geobr::read_state(
  2014,
  code_state = "all",
  verbose = FALSE
)

df_region_map = geobr::read_region(
  2014
)

df_brazil_aux = df %>%
  mutate(GERAL = "Brasil") %>%
  group_by(GERAL, YEAR) %>%
  summarise(
    N_partos            = n(),
    Mean_lbw            = round(100*sum(LOWBIRTHWEIGHT == 1, na.rm = TRUE)/N_partos, 2),
    Mean_maeadolescente = round(100*sum(IND_MAE_ADOLESCENTE, na.rm = TRUE)/N_partos, 2),
    Mean_mae35mais      = round(100*sum(IND_MAE_35MAIS, na.rm = TRUE)/N_partos, 2),
    Mean_cesarea        = round(100*sum(IND_CESAREA, na.rm = TRUE)/N_partos, 2),
    Media_Peso          = mean(PESO, na.rm=TRUE),
    Media_idademae      = mean(IDADEMAE, na.rm=TRUE),
    Media_idadepai      = mean(IDADEPAI, na.rm=TRUE),
    .groups = "drop"
  ) %>%
  rename(
    "Total de partos"        = "N_partos"
    ,"% BPN"                  = "Mean_lbw"            
    ,"% Mãe Adolescente"      = "Mean_maeadolescente"
    ,"% Mãe +35"              = "Mean_mae35mais"      
    ,"% Cesarea"              = "Mean_cesarea"       
    ,"Média de Peso (g)"      = "Media_Peso"        
    ,"Média de Idade da Mãe"  = "Media_idademae"      
    ,"Média de Idade do Pai"  = "Media_idadepai" 
  )

df_state_aux = df %>%
  group_by(UF, YEAR) %>%
  summarise(
    N_partos            = n(),
    Mean_lbw            = round(100*sum(LOWBIRTHWEIGHT == 1, na.rm = TRUE)/N_partos, 2),
    Mean_maeadolescente = round(100*sum(IND_MAE_ADOLESCENTE, na.rm = TRUE)/N_partos, 2),
    Mean_mae35mais      = round(100*sum(IND_MAE_35MAIS, na.rm = TRUE)/N_partos, 2),
    Mean_cesarea        = round(100*sum(IND_CESAREA, na.rm = TRUE)/N_partos, 2),
    Media_Peso          = mean(PESO, na.rm=TRUE),
    Media_idademae      = mean(IDADEMAE, na.rm=TRUE),
    Media_idadepai      = mean(IDADEPAI, na.rm=TRUE),
    .groups = "drop"
  ) %>%
  bind_rows(df_brazil_aux)

# df_brazil_aux = df %>%
#   mutate(REGIAO = "Brasil") %>%
#   group_by(REGIAO, YEAR) %>%
#   summarise(
#     N_partos            = n(),
#     Mean_lbw            = round(100*sum(LOWBIRTHWEIGHT == 1, na.rm = TRUE)/N_partos, 2),
#     Mean_maeadolescente = round(100*sum(IND_MAE_ADOLESCENTE, na.rm = TRUE)/N_partos, 2),
#     Mean_mae35mais      = round(100*sum(IND_MAE_35MAIS, na.rm = TRUE)/N_partos, 2),
#     Mean_cesarea        = round(100*sum(IND_CESAREA, na.rm = TRUE)/N_partos, 2),
#     Media_Peso          = mean(PESO, na.rm=TRUE),
#     Media_idademae      = mean(IDADEMAE, na.rm=TRUE),
#     Media_idadepai      = mean(IDADEPAI, na.rm=TRUE),
#     .groups = "drop"
#   )

df_region_aux = df %>%
  group_by(REGIAO, YEAR) %>%
  summarise(
    N_partos            = n(),
    Mean_lbw            = round(100*sum(LOWBIRTHWEIGHT == 1, na.rm = TRUE)/N_partos, 2),
    Mean_maeadolescente = round(100*sum(IND_MAE_ADOLESCENTE, na.rm = TRUE)/N_partos, 2),
    Mean_mae35mais      = round(100*sum(IND_MAE_35MAIS, na.rm = TRUE)/N_partos, 2),
    Mean_cesarea        = round(100*sum(IND_CESAREA, na.rm = TRUE)/N_partos, 2),
    Media_Peso          = mean(PESO, na.rm=TRUE),
    Media_idademae      = mean(IDADEMAE, na.rm=TRUE),
    Media_idadepai      = mean(IDADEPAI, na.rm=TRUE),
    .groups = "drop"
  ) %>%
  bind_rows(df_brazil_aux)

# rm(df)

df_mapUF_indicadores = df_state_map %>%
  select(geometry, abbrev_state, name_region) %>%
  left_join(df_state_aux %>% 
              rename("abbrev_state" = "UF"), 
            by = "abbrev_state") %>%
  rename(
    "UF"                     = "abbrev_state"
    ,"Total de partos"        = "N_partos"
    ,"% BPN"                  = "Mean_lbw"            
    ,"% Mãe Adolescente"      = "Mean_maeadolescente"
    ,"% Mãe +35"              = "Mean_mae35mais"      
    ,"% Cesarea"              = "Mean_cesarea"        
    ,"Média de Peso (g)"      = "Media_Peso"         
    ,"Média de Idade da Mãe " = "Media_idademae"      
    ,"Média de Idade do Pai " = "Media_idadepai" 
  )

# rm(df_state_map, df_state_aux)

df_mapREGION_indicadores = df_region_map %>%
  select(geometry, name_region) %>%
  left_join(df_region_aux %>% 
              rename("name_region" = "REGIAO"), 
            by = "name_region") %>%
  rename(
    "Região"                 = "name_region"
    ,"Total de partos"        = "N_partos"
    ,"% BPN"                  = "Mean_lbw"            
    ,"% Mãe Adolescente"      = "Mean_maeadolescente"
    ,"% Mãe +35"              = "Mean_mae35mais"      
    ,"% Cesarea"              = "Mean_cesarea"       
    ,"Média de Peso (g)"      = "Media_Peso"        
    ,"Média de Idade da Mãe"  = "Media_idademae"      
    ,"Média de Idade do Pai"  = "Media_idadepai" 
  )

# rm(df_region_aux, df_region_map)
gc()

saveRDS(df_mapUF_indicadores    , "data/mapUF_indicadores.rds")
saveRDS(df_mapREGION_indicadores, "data/mapREGION_indicadores.rds")
saveRDS(df_brazil_aux           , "data/Brazil_indicadores.rds")

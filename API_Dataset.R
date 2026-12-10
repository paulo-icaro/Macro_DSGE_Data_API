# ========================================= #
# === MACROECONOMIC VARIABLES - DATASET === #
# ========================================= #

# --- Script by Paulo Icaro and Diego Lima --- #

# Ver:
# https://www.tabnews.com.br/SidneyBissoli/series-do-banco-central-como-consultar-o-sgs-a-focus-e-a-ptax-sem-cair-nas-armadilhas
# https://rpubs.com/pedroCoradete/959525

# ============================================================ #
# === 1. Source Scripts, Libraries and Auxiliary Functions === #
# ============================================================ #
source('https://raw.githubusercontent.com/paulo-icaro/Bacen_API/main/bacen_query.R')
source('https://raw.githubusercontent.com/paulo-icaro/Ipeadata_API/refs/heads/main/ipeadata_query.R')
source('https://raw.githubusercontent.com/paulo-icaro/Sidra_API/refs/heads/main/Sidra_Query.R')
source('https://raw.githubusercontent.com/paulo-icaro/Bacen_Focus_Survey_API/main/bacen_focus_query.R')
source('https://raw.githubusercontent.com/paulo-icaro/Variables_Frequency_Transforming/refs/heads/main/variables_frequency_transforming.R')
library(tidyr)
library(mFilter)
library(seasonal)

# -------------------------------- #
# --- 1.1 Growth Rate Function --- # 
# -------------------------------- #
growth_rate = function(x, grate_type = 'std', ...){
  
  # --- Database --- #
  db = x
  
  # --- Select Columns --- #
  columns = c(...)


  # --- Growth Rate --- #
  
  # Check Growth Rate Type #
  if(!grate_type %in% c('std', 'log')){
    stop('Opção inválida para a regra de cálculo da taxa de crescimento.')
  }
  
  if(grate_type == 'std'){
    db =
      db |>
      mutate(
        across(
          if(length(columns)> 0){all_of(columns)}
          else {where(is.numeric)},
          ~ .x/lag(.x, n = 1) - 1))
  } else {
    db = 
      db |>
      mutate(
        across(
          if(length(columns)> 0){all_of(columns)}
          else {where(is.numeric)},
          ~ log(.x) - log(lag(.x, n = 1))))
  }
  
  # --- Output --- #
  return(db)
}



# ========================== #
# === 2. Data Extraction === #
# ========================== #

# ------------------- #
# --- 2.1 Monthly --- #
# ------------------- #

# --- 2.1.1 Previous Info --- #

# Ipeadata
cod_ipeadata_mseries = c('BM12_PIB12', 'PRECOS12_IPCA12', 'FUNCEX12_XVT12', 'FUNCEX12_MDVT12', 'PAN12_TJOVER12','FUNCEX12_XPT12', 'FUNCEX12_MDPT12', 'PNADC12_TDESOC12')
name_ipeadata_mseries = c('pib', 'ipca', 'export', 'import', 'tx_jur', 'export_preco', 'import_preco', 'tx_desocup')

# SGS Bacen
cod_bacen_mseries = c('4380', '433', '4449', '11428', '11752', '5793', '24369', '28763')
name_bacen_mseries = c('pib', 'inf_ipca', 'inf_adm', 'inf_livre', 'tx_cambio_real', 'nfsp_spub_acum_pib%', 'tx_desocup', 'emprego')

# Sidra Ibge
sidra_query_list = vector(mode = 'list')
sidra_query_list[['inf_ipca_ibge']] = list(table = '1737', time_interval = '201001-202512', variables = '2263', territorial_level = 'n1/all', headers = FALSE)

# Bacen Olinda
expectation = 'ExpectativaMercadoMensais'
fields = 'Indicador,Data,DataReferencia,Mediana,baseCalculo'
indicador = 'IPCA'


# --- 2.1.2 Extraction --- #
ipeadata_mdataset = ipeadata_query(cod_ipeadata_mseries, name_ipeadata_mseries, as.character(2010:2025))
ipeadata_mdataset = ipeadata_mdataset %>% 
  mutate('inf_ipca' = (ipca/lag(ipca) - 1)*100,
         'inf_export' = (export_preco/lag(export_preco) - 1)*100,
         'inf_import' = (import_preco/lag(import_preco) - 1)*100)

bacen_mdataset = bacen_query(cod_bacen_mseries, name_bacen_mseries, '01/01/2010', '31/12/2025')
bacen_mdataset[c(-1)] = lapply(X = bacen_mdataset[c(-1)], FUN = as.numeric)

sidra_mdataset = sidra_query(sidra_query_list, TRUE)
sidra_mdataset[c(-1)] = lapply(X = sidra_mdataset[c(-1)], FUN = as.numeric)

bacen_focus_mdataset = bacen_focus_query(expectation_type = expectation, sample_top = 10, series_name = indicador, fields = fields)


# --- 2.1.3 Date Adjustment --- #
ipeadata_mdataset = ipeadata_mdataset %>% mutate(data = as.Date(data))
bacen_mdataset = bacen_mdataset %>% mutate(data = as.Date(data, tryFormats = c('%d/%m/%Y')))
sidra_mdataset = sidra_mdataset %>% mutate(data = as.Date(paste0(substr(data, 1, 4), '-', substr(data, 5, 6), '-01')))


# --- 2.2.4 Focus Final Expectation Series --- #
bacen_focus_mdataset =
  bacen_focus_mdataset |>
  mutate(DataReferencia = as.Date(paste0(substr(DataReferencia, 4, 7), '-',  substr(DataReferencia, 1, 2), '-01'))) |> 
  filter(baseCalculo == 0, year(DataReferencia) %in% 2010:2025) |>
  arrange(DataReferencia, Data) |> 
  group_by(DataReferencia) |> 
  slice_tail(n = 1) |> 
  ungroup() |> 
  arrange(DataReferencia)

bacen_focus_mdataset =
  bacen_focus_mdataset |>
  select(DataReferencia, Mediana) |> 
  rename(data = DataReferencia, inf_expect = Mediana)



# -------------------- #
# --- 2.2 Quartely --- #
# -------------------- #

# --- 2.2.1 Previous Info --- #

# Ipeadata
cod_ipeadata_qseries = c('SCN104_CFPPN104', 'SCN104_CFGGN104', 'SCN104_FBKFN104')
name_ipeadata_qseries = c('cons_familias', 'cons_governo', 'fbcf')

# Sidra Ibge
sidra_query_list = vector(mode = 'list')
sidra_query_list[['pib']] = list(table = '2072', time_interval = '201001-202504', variables = '933', territorial_level = 'n1/all', headers = FALSE)
sidra_query_list[['rend_medio']] = list(table = '6470', time_interval = '201001-202504', variables = '5934', territorial_level = 'n1/all', headers = FALSE)
sidra_query_list[['taxa_part']] = list(table = '6461', time_interval = '201001-202504', variables = '4096', territorial_level = 'n1/all', headers = FALSE)


# --- 2.2.2 Extraction --- #
ipeadata_qdataset = ipeadata_query(cod_ipeadata_qseries, name_ipeadata_qseries, as.character(2010:2025))

sidra_qdataset = sidra_query(sidra_query_list, TRUE)
sidra_qdataset[c(-1)] = lapply(X = sidra_qdataset[c(-1)], FUN = as.numeric)


# --- 2.2.3 Date Adjustment --- #
ipeadata_qdataset = ipeadata_qdataset %>% mutate(data = as.Date(data))
sidra_qdataset = 
  sidra_qdataset |> 
  mutate(data = as.Date(paste0(substr(data, 1, 4), 
                       case_when(substr(data, 5, 6) == '01' ~ '-03-01',
                                 substr(data, 5, 6) == '02' ~ '-06-01',
                                 substr(data, 5, 6) == '03' ~ '-09-01',
                                 .default = '-12-01'))))



# ------------------ #
# --- 2.3 Yearly --- #
# ------------------ #

# --- 2.3.1 Previous Info --- #

# SGS Bacen
cod_bacen_yseries = c('13521')
name_bacen_yseries = c('meta_inf')


# --- 2.3.2 Extraction --- #
bacen_ydataset = bacen_query(cod_bacen_yseries, name_bacen_yseries, '01/01/2010', '31/12/2025')
bacen_ydataset[c(-1)] = lapply(X = bacen_ydataset[c(-1)], FUN = as.numeric)


# --- 2.3.3 Data Adjustment --- #
bacen_ydataset = bacen_ydataset %>% mutate(data = as.Date(data, tryFormats = c('%d/%m/%Y')))


# --- 2.3.4 Frequency Conversion --- #
bacen_ydataset = bacen_ydataset |> mutate(meta_inf = ((1+meta_inf/100)**(1/4) -1)*100)



# =================================== #
# === 3. Data Frequency Transform === #
# =================================== #

# Ipeadata #
db_transform_ipeadata_qsum = cumulative_transform('sum', 'quartely', ipeadata_mdataset[c(1,2,4,5)], change_date_format = FALSE)
db_transform_ipeadata_qend = cumulative_transform('final_period', 'quartely', ipeadata_mdataset[c(1,9)], change_date_format = FALSE)
db_transform_ipeadata_qcumrate = cumulative_transform('cumulative_rate', 'quartely', ipeadata_mdataset[c(1,6,10,11,12)], change_date_format = FALSE)
db_transform_ipeadata_qnone = cumulative_transform('none', 'quartely', ipeadata_qdataset, change_date_format = FALSE)


# Bacen #
db_transform_bacen_qsum = cumulative_transform('sum', 'quartely', bacen_mdataset[c(1,2)], change_date_format = FALSE)
db_transform_bacen_qend = cumulative_transform('final_period', 'quartely', bacen_mdataset[c(1,7,8,9)], change_date_format = FALSE)
db_transform_bacen_qcumrate = cumulative_transform('cumulative_rate', 'quartely', bacen_mdataset[c(1,3,4,5)], change_date_format = FALSE)
db_transform_bacen_qmean = cumulative_transform('mean', 'quartely', bacen_mdataset[c(1,6)], change_date_format = FALSE)
db_transform_bacen_qnone = cumulative_transform('none', 'quartely', bacen_ydataset, change_date_format = FALSE)
db_transform_bacen_focus_qcumrate = cumulative_transform('cumulative_rate', 'quartely', bacen_focus_mdataset, change_date_format = FALSE)

# Sidra #
db_transform_sidra_qend = cumulative_transform('final_period', 'quartely', sidra_mdataset[c(1,2)], change_date_format = FALSE)



# =========================== #
# === 4. Combining Series === #
# =========================== #

# --- Ipeadata --- #
db_ipea =
  db_transform_ipeadata_qsum |> 
  left_join(y = db_transform_ipeadata_qend, by = 'data') |> 
  left_join(y = db_transform_ipeadata_qcumrate, by = 'data') |> 
  left_join(y = db_transform_ipeadata_qnone, by = 'data')

names(db_ipea)[names(db_ipea) != 'data'] = paste0(names(db_ipea)[names(db_ipea) != 'data'], '_ipea')

# --- Bacen --- #
db_bacen =
  db_transform_bacen_qsum |> 
  left_join(y = db_transform_bacen_qend, by = 'data') |> 
  left_join(y = db_transform_bacen_qcumrate, by = 'data') |> 
  left_join(y = db_transform_bacen_qmean, by = 'data') |> 
  left_join(y = db_transform_bacen_qnone, by = 'data') |> 
  left_join(y = db_transform_bacen_focus_qcumrate, by = 'data')

db_bacen = db_bacen |> fill(meta_inf, .direction = 'down')
names(db_bacen)[names(db_bacen) != 'data'] = paste0(names(db_bacen)[names(db_bacen) != 'data'], '_bacen')

# --- Sidra --- #
db_ibge = 
  db_transform_sidra_qend |> 
  left_join(y = sidra_qdataset, by = 'data')
names(db_ibge)[names(db_ibge) != 'data'] = paste0(names(db_ibge)[names(db_ibge) != 'data'], '_ibge')

# --- Combined Dataset --- #
samba_base_dataset_raw = left_join(x = db_ipea, y = db_bacen, by = 'data')
samba_base_dataset_raw = left_join(x = samba_base_dataset_raw, y = db_ibge, by = 'data')

# --- Dataset Period Adjustment --- #
samba_base_dataset_raw = samba_base_dataset_raw[-1:-8,]


# ============================== #
# === 5. Seasonal Adjustment === #
# ============================== #
samba_base_dataset_ts = ts(data = samba_base_dataset_raw[,-1], start = c(2012,1), frequency = 4)
samba_base_dataset_adj =
  samba_base_dataset_raw %>%
  mutate(
    pib_ipea = final(seas(samba_base_dataset_ts[,1])),
    pib_bacen = final(seas(samba_base_dataset_ts[,12])),
    pib_ibge = final(seas(samba_base_dataset_ts[,23])),
    cons_familias_ipea = final(seas(samba_base_dataset_ts[,9])),
    fcbf_ipea = final(seas(samba_base_dataset_ts[,11])),
    cons_governo_ipea = final(seas(samba_base_dataset_ts[,10])),
    export_ipea = final(seas(samba_base_dataset_ts[,2])),
    import_ipea = final(seas(samba_base_dataset_ts[,3])),
    emprego_bacen = final(seas(samba_base_dataset_ts[,15])),
    rend_medio_ibge = final(seas(samba_base_dataset_ts[,24])),
    inf_ipca_ipea = final(seas(samba_base_dataset_ts[,6])),
    inf_ipca_bacen = final(seas(samba_base_dataset_ts[,16])),
    inf_ipca_ibge = final(seas(samba_base_dataset_ts[,22])),
    inf_adm_bacen = final(seas(samba_base_dataset_ts[,17])),
    inf_livre_bacen = final(seas(samba_base_dataset_ts[,18])))



# =============================================== #
# === 6. Output Gap - Hodrick-Prescott Filter === #
# =============================================== #
hp_pib_ipea = hpfilter(x  = log(ts(data = samba_base_dataset_raw$pib_ipea, start = c(2012,1), frequency = 4)), freq = 1600, type = 'lambda')
hp_pib_bacen = hpfilter(x  = log(ts(data = samba_base_dataset_raw$pib_bacen, start = c(2012,1), frequency = 4)), freq = 1600, type = 'lambda')
hp_pib_ibge = hpfilter(x  = log(ts(data = samba_base_dataset_raw$pib_ibge, start = c(2012,1), frequency = 4)), freq = 1600, type = 'lambda')
samba_base_dataset_adj = bind_cols(samba_base_dataset_adj, hiato_ipea = hp_pib_ipea$cycle, hiato_bacen = hp_pib_bacen$cycle, hiato_ibge = hp_pib_ibge$cycle)
samba_base_dataset_adj = samba_base_dataset_adj |> mutate(across(where(is.ts), as.numeric))


# ====================== #
# === 7. Growth Rate === #
# ====================== #
samba_grate_dataset = growth_rate(x = samba_base_dataset_adj, grate_type = 'log', c(2,3,4,10,11,12,13,16,24,25,27))


# =================== #
# === 8. Cleasing === #
# =================== #
patterns = c('^cod', '^name', '^ipeadata', '^bacen', '^db_transform', '^sidra')
for(i in seq_along(patterns)){
  rm(list = ls(pattern = patterns[i]))
}
rm(patterns, i, cumulative_transform)

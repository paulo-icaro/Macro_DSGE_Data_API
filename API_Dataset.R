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
cod_ipeadata_mseries = c('BM12_PIB12', 'FUNCEX12_XVT12', 'SECEX12_MVTOT12', 'BM12_ERV12', 'PRECOS12_IPCA12', 'PAN12_TJOVER12')
name_ipeadata_mseries = c('pib_nom', 'export', 'import', 'tx_cambio_venda', 'ipca', 'tx_jur')

# SGS Bacen
cod_bacen_mseries = c('28561', '4649', '28763', '4449', '11428', '11752', '5793', '3698', '4380')
name_bacen_mseries = c('uci_dessaz', 'res_prim', 'empregos', 'inf_adm', 'inf_livre', 'tx_cambio_real', 'nfsp_spub_acum_pib%', 'tx_cambio_venda', 'pib_nom')

# Sidra Ibge
sidra_query_list = vector(mode = 'list')
sidra_query_list[['inf_acum_3m']] = list(table = '1737', time_interval = '201001-202512', variables = '2263', territorial_level = 'n1/all', headers = FALSE)

# Bacen Olinda
expectation = 'ExpectativaMercadoMensais'
fields = 'Indicador,Data,DataReferencia,Mediana,baseCalculo'
indicador = 'IPCA'


# --- 2.1.2 Extraction --- #
ipeadata_mdataset = ipeadata_query(cod_ipeadata_mseries, name_ipeadata_mseries, as.character(2010:2025))
ipeadata_mdataset = ipeadata_mdataset %>% mutate('ipca_inf' = (ipca/lag(ipca) - 1)*100)
bacen_mdataset = bacen_query(cod_bacen_mseries, name_bacen_mseries, '01/01/2010', '31/12/2025')
bacen_mdataset[c(-1)] = lapply(X = bacen_mdataset[c(-1)], FUN = as.numeric)
sidra_mdataset = sidra_query(sidra_query_list, TRUE)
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

# SGS Bacen
#cod_bacen_quartely_series = c('1344')
#name_bacen_quartely_series = c('uci')

# Sidra Ibge
sidra_query_list = vector(mode = 'list')
sidra_query_list[['pib_nom']] = list(table = '2072', time_interval = '201001-202504', variables = '933', territorial_level = 'n1/all', headers = FALSE)
sidra_query_list[['sal_medio_nom']] = list(table = '6470', time_interval = '201001-202504', variables = '5934', territorial_level = 'n1/all', headers = FALSE)
sidra_query_list[['taxa_part']] = list(table = '6461', time_interval = '201001-202504', variables = '4096', territorial_level = 'n1/all', headers = FALSE)
sidra_query_list[['rend_med_nom']] = list(table = '6469', time_interval = '201001-202504', variables = '5931', territorial_level = 'n1/all', headers = FALSE)

# --- 2.2.2 Extraction --- #
ipeadata_qdataset = ipeadata_query(cod_ipeadata_qseries, name_ipeadata_qseries, as.character(2010:2025))
sidra_qdataset = sidra_query(sidra_query_list, TRUE)
#bacen_qdataset = bacen_query(cod_bacen_quartely_series, name_bacen_quartely_series, '01/01/2010', '31/12/2025')


# --- 2.2.3 Date Adjustment --- #
ipeadata_qdataset = ipeadata_qdataset %>% mutate(data = as.Date(data))
sidra_qdataset = 
  sidra_qdataset |> 
  mutate(data = as.Date(paste0(substr(data, 1, 4), 
                       case_when(substr(data, 5, 6) == '01' ~ '-03-01',
                                 substr(data, 5, 6) == '02' ~ '-06-01',
                                 substr(data, 5, 6) == '03' ~ '-09-01',
                                 .default = '-12-01'))))
#bacen_qdataset = bacen_qdataset %>% mutate(data = as.Date(data, tryFormats = c('%d/%m/%Y')))

  
  
# ------------------ #
# --- 2.3 Yearly --- #
# ------------------ #

# --- 2.3.1 Previous Info --- #

# SGS Bacen
cod_bacen_yseries =  c('13521')
name_bacen_yseries = c('meta_inf')


# --- 2.3.2 Extraction --- #
bacen_ydataset = bacen_query(cod_bacen_yseries, name_bacen_yseries, '01/01/2010', '31/12/2025')
bacen_ydataset[c(-1)] = lapply(X = bacen_ydataset[c(-1)], FUN = as.numeric)


# --- 2.3.3 Data Adjustment --- #
bacen_ydataset = bacen_ydataset %>% mutate(data = as.Date(data, tryFormats = c('%d/%m/%Y')))
#bacen_ydataset = bacen_ydataset %>% mutate(data = paste0(substr(data, 1, 4), '_Q', substr(data, 7, 7)))


# --- 2.3.4 Frequency Conversion --- #
bacen_ydataset = bacen_ydataset |> mutate(meta_inf = ((1+meta_inf/100)**(1/4) -1)*100)



# =================================== #
# === 3. Data Frequency Transform === #
# =================================== #

# Ipeadata #
db_transform_ipeadata_qsum = cumulative_transform('sum', 'quartely', ipeadata_mdataset[c(1:4)], change_date_format = FALSE)
db_transform_ipeadata_qend = cumulative_transform('final_period', 'quartely', ipeadata_mdataset[c(1,6)], change_date_format = FALSE)
db_transform_ipeadata_qcumrate = cumulative_transform('cumulative_rate', 'quartely', ipeadata_mdataset[c(1,7,8)], change_date_format = FALSE)
db_transform_ipeadata_qmean = cumulative_transform('mean', 'quartely', ipeadata_mdataset[c(1,5)], change_date_format = FALSE)
db_transform_ipeadata_qnone = cumulative_transform('none', 'quartely', ipeadata_qdataset, change_date_format = FALSE)

# Bacen #
db_transform_bacen_qsum = cumulative_transform('sum', 'quartely', bacen_mdataset[c(1,10)], change_date_format = FALSE)
db_transform_bacen_qend = cumulative_transform('final_period', 'quartely', bacen_mdataset[c(1,4,7,8)], change_date_format = FALSE)
db_transform_bacen_qcumrate = cumulative_transform('cumulative_rate', 'quartely', bacen_mdataset[c(1,5,6)], change_date_format = FALSE)
db_transform_bacen_qmean = cumulative_transform('mean', 'quartely', bacen_mdataset[c(1,9)], change_date_format = FALSE)
db_transform_bacen_qnone = cumulative_transform('none', 'quartely', bacen_ydataset, change_date_format = FALSE)
db_transform_bacen_focus_qcumrate = cumulative_transform('cumulative_rate', 'quartely', bacen_focus_mdataset, change_date_format = FALSE)

# Sidra #
db_transform_sidra_qend = cumulative_transform('final_period', 'quartely', sidra_mdataset[c(1,2)], change_date_format = FALSE)
db_transform_sidra_qnone = cumulative_transform('none', 'quartely', sidra_qdataset, change_date_format = FALSE)



# =========================== #
# === 4. Combining Series === #
# =========================== #

# --- Ipeadata --- #
db_ipea =
  db_transform_ipeadata_qsum |> 
  left_join(y = db_transform_ipeadata_qend, by = 'data') |> 
  left_join(y = db_transform_ipeadata_qcumrate, by = 'data') |> 
  left_join(y = db_transform_ipeadata_qmean, by = 'data') |> 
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
samba_base_dataset = left_join(x = db_ipea, y = db_bacen, by = 'data')
samba_base_dataset = left_join(x = samba_base_dataset, y = db_ibge, by = 'data')



# =============================================== #
# === 5. Hodrick-Prescott Filter - Output Gap === #
# =============================================== #
pib_ts = ts(data = samba_base_dataset$pib_nom_ipea, start = c(2010,1), frequency = 4)
hp = hpfilter(x  = log(pib_ts), freq = 1600, type = 'lambda')
output_gap = bind_cols(hiato_pib = hp$cycle)



# ====================== #
# === 6. Growth Rate === #
# ====================== #
samba_grate_dataset = growth_rate(x = samba_base_dataset, grate_type = 'std', c(2, 3, 4, 9, 10, 11, 12, 13, 22))


# =================== #
# === 5. Cleasing === #
# =================== #
patterns = c('^cod', '^name', '^ipeadata', '^bacen', '^db_transform', '^sidra')
for(i in seq_along(patterns)){
  rm(list = ls(pattern = patterns[i]))
}
rm(patterns, i, cumulative_transform)

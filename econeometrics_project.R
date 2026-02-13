# === Подключение библиотек ===
# readxl — чтение Excel-файлов (.xlsx)
# readr  — удобное чтение CSV (read_csv), параметр skip аналогичен skiprows в pandas

library(readxl)
library(readr)
options(scipen = 999)


####---------------------------Ситываем данные-------------------------------------------------------------------------------------------------------------
# 1) Загрузка KOF-данных из Excel
kof_df <- read_excel(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/kof_data_export_2025-11-05_19_28_22.xlsx"
)

# Если в Python у тебя была переменная df = kof_df,
# можем сделать то же самое:
df <- kof_df

# 2) Загрузка ВВП на душу населения (PPP) из CSV
# skip = 3 означает "пропустить первые 3 строки", как skiprows=3 в pandas
gdp_pc_ppp_df <- read_csv(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/API_NY.GDP.PCAP.PP.KD_DS2_en_csv_v2_130128/API_NY.GDP.PCAP.PP.KD_DS2_en_csv_v2_130128.csv",
  skip = 3
)

# 3) Загрузка FDI (% of GDP)
fdi_df <- read_csv(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/API_BX.KLT.DINV.WD.GD.ZS_DS2_en_csv_v2_130204/API_BX.KLT.DINV.WD.GD.ZS_DS2_en_csv_v2_130204.csv",
  skip = 3
)

# 4) Загрузка природных ресурсов (например, total natural resources rents, % of GDP)
natural_resources_df <- read_csv(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/API_NY.GDP.TOTL.RT.ZS_DS2_en_csv_v2_129611/API_NY.GDP.TOTL.RT.ZS_DS2_en_csv_v2_129611.csv",
  skip = 3
)

# 5) Загрузка доли пользователей интернета
internet_users_df <- read_csv(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/API_IT.NET.USER.ZS_DS2_en_csv_v2_129784/API_IT.NET.USER.ZS_DS2_en_csv_v2_129784.csv",
  skip = 3
)

# 6) Загрузка внешней торговли (% of GDP)
trade_df <- read_csv(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/API_NE.TRD.GNFS.ZS_DS2_en_csv_v2_130005/API_NE.TRD.GNFS.ZS_DS2_en_csv_v2_130005.csv",
  skip = 3
)

# 7) Загрузка WGI-данных из Excel
wgi_df <- read_excel(
  "/Users/abdulazizsaktanov/Desktop/econometrics new project/WGIEXCEL.xlsx",
  sheet = 1  # в R нумерация листов с 1, это аналог sheet_name=0 в pandas
)

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
##################Шаг 1) Обработка данных##########################################################################
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
# (1) === Обработка данных: KOF (экономическая глобализация de jure) ===

# Подключаем нужные пакеты для обработки данных
library(dplyr)   # фильтрация, выборка, сортировка
library(tidyr)   # wide -> long (pivot_longer)
library(stringr) # работа со строками

# 1) Границы периода
YEAR_START <- 2005
YEAR_END   <- 2019

# 2) Копия и приведение имён столбцов к строкам
df <- kof_df
colnames(df) <- as.character(colnames(df))

# 3) Берём только дату и экономическую глобализацию de jure
#    (столбцы вида ch.kof.globidx.v2020.ecgidj.<iso3>)
value_cols <- colnames(df)[grepl("\\.ecgidj\\.", colnames(df))]

df <- df[, c("date", value_cols)]

# 4) Выделяем год из date и ограничиваем периодом 2005–2019
# если date — дата или строка, берём первые 4 символа и переводим в число
df$year <- as.integer(substr(as.character(df$date), 1, 4))

df <- df %>%
  filter(year >= YEAR_START, year <= YEAR_END) %>%
  select(-date)

# 5) wide → long: из столбцов по странам делаем строки
kof_long <- df %>%
  pivot_longer(
    cols      = all_of(value_cols),
    names_to  = "kof_var",
    values_to = "kof_econ_dejure"
  )

# 6) Выделяем ISO-код страны из имени столбца
#    ch.kof.globidx.v2020.ecgidj.abw → ABW
# Берём последнюю часть после точки и делаем её верхним регистром
split_mat <- str_split(kof_long$kof_var, "\\.", simplify = TRUE)
last_col  <- split_mat[, ncol(split_mat)]

kof_long$country_iso <- toupper(last_col)

# 7) Убираем агрегаты (тот же набор, что для FDI + WBG)
WB_AGGREGATES <- c(
  "AFE","AFW",
  "ARB",
  "CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD",
  "WBG"  # агрегат в KOF (World Bank Group / региональный агрегат)
)

kof_long <- kof_long %>%
  filter(!(country_iso %in% WB_AGGREGATES))

# 8) Чиним старые коды стран (важно для мерджа с WDI)
#    ROM → ROU, ZAR → COD
kof_long$country_iso[kof_long$country_iso == "ROM"] <- "ROU"
kof_long$country_iso[kof_long$country_iso == "ZAR"] <- "COD"

# 9) Переводим индекс в числовой формат и убираем пропуски
kof_long$kof_econ_dejure <- as.numeric(kof_long$kof_econ_dejure)

kof_long <- kof_long %>%
  filter(!is.na(kof_econ_dejure))

# 10) Центрирование и z-score по всей панели 2005–2019
kof_mean <- mean(kof_long$kof_econ_dejure, na.rm = TRUE)
kof_std  <- sd(kof_long$kof_econ_dejure,   na.rm = TRUE)

# Центрированное значение (в исходных единицах индекса)
kof_long$kof_econ_dejure_centered <- kof_long$kof_econ_dejure - kof_mean

# Стандартизированное значение (z-score)
kof_long$kof_econ_dejure_std <- (kof_long$kof_econ_dejure - kof_mean) / kof_std

# 11) Финальный вид таблицы
kof_long <- kof_long %>%
  select(
    country_iso,
    year,
    kof_econ_dejure,          # исходный индекс
    kof_econ_dejure_centered, # центрированный
    kof_econ_dejure_std       # z-score
  ) %>%
  arrange(country_iso, year)

#---------------
library(ggplot2)
library(patchwork)

p1 <- ggplot(kof_long, aes(kof_econ_dejure)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(kof_long, aes(kof_econ_dejure_std)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

# Два графика в один ряд
p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# (2)Обработка показателя GDP per capita (PPP, постоянные международные доллары)

# Границы периода анализа
YEAR_START <- 2005
YEAR_END   <- 2019

# Подготовка исходной таблицы: копирование и приведение имён столбцов к строковому типу
df <- gdp_pc_ppp_df
colnames(df) <- as.character(colnames(df))

# Выбор базовых столбцов (страна и код страны) и столбцов-годов в заданном диапазоне
base_cols <- intersect(c("Country Name", "Country Code"), colnames(df))

year_cols_all <- colnames(df)[grepl("^\\d{4}$", colnames(df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

df <- df[, c(base_cols, year_cols)]

# Преобразование формата данных из "широкого" в "длинный":
# годы становятся значениями переменной year
long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "gdppc_ppp_const_intl"
  )

# Приведение типов и базовая очистка
long$year <- as.integer(long$year)
long$gdppc_ppp_const_intl <- as.numeric(long$gdppc_ppp_const_intl)

# Удаляем наблюдения с пропусками и нереалистичными (неположительными) значениями
long <- long %>%
  dplyr::filter(!is.na(gdppc_ppp_const_intl)) %>%
  dplyr::filter(gdppc_ppp_const_intl > 0)

# Список кодов агрегатов Всемирного банка (регионы, группы стран и т.п.),
# которые необходимо исключить из выборки стран
WB_AGGREGATES <- c(
  "WLD","ARB","CEB","CSS","EAP","EAR","EAS","ECA","ECS","EMU","EUU","FCS","HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX","LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA","NAC","OED","OSS","PRE","PSS","PST","SAS","SSA","SSD","SSF","SST",
  "TEA","TEC","TLA","TMN","TSA","TSS","UMC","AFE","AFW","WBG"
)

# Шаблон для отбора строк по названию агрегатов (регионы, группы стран и т.д.)
AGG_NAME_PATTERN <- paste0(
  "(World|Euro area|European Union|\\bEU\\b|OECD|income|countries|IBRD|IDA|members|",
  "East Asia|Europe|Central Asia|Latin America|Caribbean|Middle East|North Africa|",
  "Sub-?Saharan|South Asia|Pacific|Small states|Heavily indebted|Fragile|developing)"
)

# Белый список стран с «подозрительными» названиями, которые всё же нужно оставить
WHITELIST_NAMES <- c(
  "United States",
  "United States of America",
  "Federated States of Micronesia"
)

# Исключение агрегированных наблюдений по коду и названию
long <- long %>%
  dplyr::mutate(
    `__is_agg` = dplyr::case_when(
      `Country Name` %in% WHITELIST_NAMES ~ FALSE,
      `Country Code` %in% WB_AGGREGATES   ~ TRUE,
      stringr::str_detect(
        `Country Name`,
        stringr::regex(AGG_NAME_PATTERN, ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(!`__is_agg`) %>%
  dplyr::select(-`__is_agg`)

# Переименование ключевых переменных и построение логарифма ВВП на душу населения
long <- long %>%
  dplyr::rename(
    country_name = `Country Name`,
    country_iso  = `Country Code`
  )

long$year <- as.integer(long$year)
long$ln_gdppc_ppp <- log(long$gdppc_ppp_const_intl)

# Итоговый датасет по GDP per capita PPP для дальнейшего объединения с другими источниками
gdp_pc_ppp_long <- long %>%
  dplyr::arrange(country_iso, year)

#---------------------------------------------------------------------------------------------------------
p1 <- ggplot(gdp_pc_ppp_long, aes(gdppc_ppp_const_intl)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(gdp_pc_ppp_long, aes(ln_gdppc_ppp)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# (3) Обработка показателя внешней торговли (Trade in goods and services, % of GDP)

# Границы периода анализа
YEAR_START <- 2005
YEAR_END   <- 2019

# Подготовка исходной таблицы: копирование и приведение имён столбцов к строковому типу
df <- trade_df
colnames(df) <- as.character(colnames(df))

# Выбор базовых столбцов (страна и код страны) и столбцов-годов в заданном диапазоне
base_cols <- intersect(c("Country Name", "Country Code"), colnames(df))

year_cols_all <- colnames(df)[grepl("^\\d{4}$", colnames(df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

df <- df[, c(base_cols, year_cols)]

# Преобразование формата данных из "широкого" в "длинный":
# годы становятся значениями переменной year
trade_long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "trade_pct_gdp"   # доля торговли в ВВП, %
  )

# Приведение типов и базовая очистка
trade_long$year <- as.integer(trade_long$year)
trade_long$trade_pct_gdp <- as.numeric(trade_long$trade_pct_gdp)

# Удаляем наблюдения с пропусками
trade_long <- trade_long %>%
  dplyr::filter(!is.na(trade_pct_gdp))

# Список кодов агрегатов Всемирного банка (регионы, группы стран и т.п.),
# которые необходимо исключить из выборки стран
WB_AGGREGATES <- c(
  "AFE","AFW","ARB","CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD","WBG"
)

# Шаблон для отбора строк по названию агрегатов (регионы, группы стран и т.д.)
AGG_NAME_PATTERN <- paste0(
  "(World|Euro area|European Union|\\bEU\\b|OECD|income|countries|IBRD|IDA|members|",
  "East Asia|Europe|Central Asia|Latin America|Caribbean|Middle East|North Africa|",
  "Sub-?Saharan|South Asia|Pacific|Small states|Heavily indebted|Fragile|developing)"
)

# Белый список стран с «подозрительными» названиями, которые нужно оставить
WHITELIST_NAMES <- c(
  "United States",
  "United States of America",
  "Federated States of Micronesia"
)

# Исключение агрегированных наблюдений по коду и названию
trade_long <- trade_long %>%
  dplyr::mutate(
    `__is_agg` = dplyr::case_when(
      `Country Name` %in% WHITELIST_NAMES ~ FALSE,
      `Country Code` %in% WB_AGGREGATES   ~ TRUE,
      stringr::str_detect(
        `Country Name`,
        stringr::regex(AGG_NAME_PATTERN, ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(!`__is_agg`) %>%
  dplyr::select(-`__is_agg`)

# Переименование ключевых переменных и сортировка
trade_long <- trade_long %>%
  dplyr::rename(
    country_name = `Country Name`,
    country_iso  = `Country Code`
  )

trade_long$year <- as.integer(trade_long$year)

trade_long <- trade_long %>%
  dplyr::arrange(country_iso, year)

# Преобразования показателя: исходные проценты, доли и винзоризация хвостов
# trade_pct_gdp — исходный показатель в процентах ВВП
# Вычисляем 1-й и 99-й процентили для ограничения экстремальных значений
qs <- stats::quantile(trade_long$trade_pct_gdp,
                      probs = c(0.01, 0.99),
                      na.rm = TRUE)

q_low  <- qs[1]
q_high <- qs[2]

trade_long <- trade_long %>%
  dplyr::mutate(
    trade_pct_gdp_wins = pmin(pmax(trade_pct_gdp, q_low), q_high),
    trade_share        = trade_pct_gdp / 100,
    trade_share_wins   = trade_pct_gdp_wins / 100
  )
#-----------------------------------------------------------------------------------------------------------

p1 <- ggplot(trade_long, aes(trade_pct_gdp)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(trade_long, aes(trade_share_wins)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------


# (4) Обработка показателя природных ресурсов (total natural resources rents, % of GDP)

# Границы периода анализа
YEAR_START <- 2005
YEAR_END   <- 2019

# Подготовка исходной таблицы: копирование и приведение имён столбцов к строковому типу
df <- natural_resources_df
colnames(df) <- as.character(colnames(df))

# Выбор базовых столбцов (страна и код страны) и столбцов-годов в заданном диапазоне
base_cols <- intersect(c("Country Name", "Country Code"), colnames(df))

year_cols_all <- colnames(df)[grepl("^\\d{4}$", colnames(df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

df <- df[, c(base_cols, year_cols)]

# Преобразование формата данных из "широкого" в "длинный":
# годы становятся значениями переменной year
resources_long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "resources_pct_gdp"   # природные ресурсы, % ВВП
  )

# Приведение типов и базовая очистка
resources_long$year <- as.integer(resources_long$year)
resources_long$resources_pct_gdp <- as.numeric(resources_long$resources_pct_gdp)

# Удаляем наблюдения с пропусками и отрицательными значениями
resources_long <- resources_long %>%
  dplyr::filter(!is.na(resources_pct_gdp)) %>%
  dplyr::filter(resources_pct_gdp >= 0)

# Список кодов агрегатов Всемирного банка (регионы, группы стран и т.п.),
# которые необходимо исключить из выборки стран
WB_AGGREGATES <- c(
  "AFE","AFW",
  "ARB",
  "CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD","WBG"
)

# Шаблон для отбора строк по названию агрегатов (регионы, группы стран и т.д.)
AGG_NAME_PATTERN_RES <- paste0(
  "(World|Euro area|European Union|\\bEU\\b|OECD|income|countries|members|",
  "East Asia|Europe|Central Asia|Latin America|Caribbean|Middle East|North Africa|",
  "Sub-?Saharan|South Asia|Pacific|Small states|Heavily indebted|Fragile|developing)"
)

# Белый список стран с «подозрительными» названиями, которые нужно оставить
WHITELIST_NAMES <- c(
  "United States",
  "United States of America",
  "Federated States of Micronesia"
)

# Исключение агрегированных наблюдений по коду и названию
resources_long <- resources_long %>%
  dplyr::mutate(
    `__is_agg` = dplyr::case_when(
      `Country Name` %in% WHITELIST_NAMES ~ FALSE,
      `Country Code` %in% WB_AGGREGATES   ~ TRUE,
      stringr::str_detect(
        `Country Name`,
        stringr::regex(AGG_NAME_PATTERN_RES, ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(!`__is_agg`) %>%
  dplyr::select(-`__is_agg`)

# Переименование ключевых переменных и сортировка
resources_long <- resources_long %>%
  dplyr::rename(
    country_name = `Country Name`,
    country_iso  = `Country Code`
  )

resources_long$year <- as.integer(resources_long$year)

resources_long <- resources_long %>%
  dplyr::arrange(country_iso, year)

# Преобразование показателя: из процентов в доли и логарифм с прибавлением единицы
resources_long <- resources_long %>%
  dplyr::mutate(
    resources_share        = resources_pct_gdp / 100,
    ln1p_resources_share   = log1p(resources_share)
  )
#-------------------------------------------------------------------------------------------------------------------

p1 <- ggplot(resources_long, aes(resources_pct_gdp)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(resources_long, aes(ln1p_resources_share)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# (5) Обработка показателя прямых иностранных инвестиций (FDI, % of GDP)

# Границы периода анализа
YEAR_START <- 2005
YEAR_END   <- 2019

# Подготовка исходной таблицы: копирование и приведение имён столбцов к строковому типу
df <- fdi_df
colnames(df) <- as.character(colnames(df))

# Выбор базовых столбцов (страна и код страны) и столбцов-годов в заданном диапазоне
base_cols <- intersect(c("Country Name", "Country Code"), colnames(df))

year_cols_all <- colnames(df)[grepl("^\\d{4}$", colnames(df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

df <- df[, c(base_cols, year_cols)]

# Преобразование формата данных из "широкого" в "длинный":
# годы становятся значениями переменной year
fdi_long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "fdi_pct_gdp"   # прямые иностранные инвестиции, % ВВП
  )

# Приведение типов и базовая очистка
fdi_long$year <- as.integer(fdi_long$year)
fdi_long$fdi_pct_gdp <- as.numeric(fdi_long$fdi_pct_gdp)

# Удаляем наблюдения с пропусками
fdi_long <- fdi_long %>%
  dplyr::filter(!is.na(fdi_pct_gdp))

# Список кодов агрегатов Всемирного банка (регионы, группы стран и т.п.)
WB_AGGREGATES <- c(
  "AFE","AFW",
  "ARB",
  "CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD","WBG"
)

# Шаблон для отбора строк по названию агрегатов (регионы, группы стран и т.д.)
AGG_NAME_PATTERN_FDI <- paste0(
  "(World|Euro area|European Union|\\bEU\\b|OECD|income|countries|members|",
  "East Asia|Europe|Central Asia|Latin America|Caribbean|Middle East|North Africa|",
  "Sub-?Saharan|South Asia|Pacific|Small states|Heavily indebted|Fragile|developing)"
)

# Белый список стран с «подозрительными» названиями, которые нужно оставить
WHITELIST_NAMES <- c(
  "United States",
  "United States of America",
  "Federated States of Micronesia"
)

# Исключение агрегированных наблюдений по коду и названию
fdi_long <- fdi_long %>%
  dplyr::mutate(
    `__is_agg` = dplyr::case_when(
      `Country Name` %in% WHITELIST_NAMES ~ FALSE,
      `Country Code` %in% WB_AGGREGATES   ~ TRUE,
      stringr::str_detect(
        `Country Name`,
        stringr::regex(AGG_NAME_PATTERN_FDI, ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(!`__is_agg`) %>%
  dplyr::select(-`__is_agg`)

# Переименование ключевых переменных и сортировка
fdi_long <- fdi_long %>%
  dplyr::rename(
    country_name = `Country Name`,
    country_iso  = `Country Code`
  )

fdi_long$year <- as.integer(fdi_long$year)

fdi_long <- fdi_long %>%
  dplyr::arrange(country_iso, year)

# Винзоризация FDI: ограничиваем 1-й и 99-й процентили,
# чтобы сгладить влияние экстремальных значений
qs_fdi <- stats::quantile(
  fdi_long$fdi_pct_gdp,
  probs = c(0.01, 0.99),
  na.rm = TRUE
)

q_low_fdi  <- qs_fdi[1]
q_high_fdi <- qs_fdi[2]

fdi_long <- fdi_long %>%
  dplyr::mutate(
    fdi_pct_gdp_wins = pmin(pmax(fdi_pct_gdp, q_low_fdi), q_high_fdi)
  )

#---------------------------------------------------------------------------------------------------------------


p1 <- ggplot(fdi_long, aes(fdi_pct_gdp)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(fdi_long, aes(fdi_pct_gdp_wins)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# (6) Обработка показателя пользователей интернета (% населения)

# Параметры периода и численная защита для логит-преобразования
YEAR_START <- 2005
YEAR_END   <- 2019
EPS        <- 1e-4

# Подготовка исходной таблицы: копирование и приведение имён столбцов к строковому типу
df <- internet_users_df
colnames(df) <- as.character(colnames(df))

# Выбор базовых столбцов (страна и код страны) и столбцов-годов в заданном диапазоне
base_cols <- intersect(c("Country Name", "Country Code"), colnames(df))

year_cols_all <- colnames(df)[grepl("^\\d{4}$", colnames(df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

df <- df[, c(base_cols, year_cols)]

# Преобразование формата данных из "широкого" в "длинный":
# годы становятся значениями переменной year
internet_long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "internet_pct"   # доля пользователей интернета, % населения
  )

# Приведение типов и базовая очистка
internet_long$year <- as.integer(internet_long$year)
internet_long$internet_pct <- as.numeric(internet_long$internet_pct)

# Удаляем наблюдения с пропусками и ограничиваем значения разумным диапазоном [0; 100]
internet_long <- internet_long %>%
  dplyr::filter(!is.na(internet_pct)) %>%
  dplyr::mutate(
    internet_pct = pmin(pmax(internet_pct, 0), 100)
  )

# Список кодов агрегатов Всемирного банка (регионы, группы стран и т.п.),
# которые необходимо исключить из выборки стран
WB_AGGREGATES <- c(
  "AFE","AFW","ARB","CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD","WBG"
)

# Шаблон для отбора строк по названию агрегатов (регионы, группы стран и т.д.)
AGG_NAME_PATTERN_INT <- paste0(
  "(World|Euro area|European Union|\\bEU\\b|OECD|income|countries|IBRD|IDA|members|",
  "East Asia|Europe|Central Asia|Latin America|Caribbean|Middle East|North Africa|",
  "Sub-?Saharan|South Asia|Pacific|Small states|Heavily indebted|Fragile|developing)"
)

# Белый список стран с «подозрительными» названиями, которые нужно оставить
WHITELIST_NAMES <- c(
  "United States",
  "United States of America",
  "Federated States of Micronesia"
)

# Исключение агрегированных наблюдений по коду и названию
internet_long <- internet_long %>%
  dplyr::mutate(
    `__is_agg` = dplyr::case_when(
      `Country Name` %in% WHITELIST_NAMES ~ FALSE,
      `Country Code` %in% WB_AGGREGATES   ~ TRUE,
      stringr::str_detect(
        `Country Name`,
        stringr::regex(AGG_NAME_PATTERN_INT, ignore_case = TRUE)
      ) ~ TRUE,
      TRUE ~ FALSE
    )
  ) %>%
  dplyr::filter(!`__is_agg`) %>%
  dplyr::select(-`__is_agg`)

# Переименование ключевых переменных и сортировка
internet_long <- internet_long %>%
  dplyr::rename(
    country_name = `Country Name`,
    country_iso  = `Country Code`
  )

internet_long$year <- as.integer(internet_long$year)

internet_long <- internet_long %>%
  dplyr::arrange(country_iso, year)

# Преобразования показателя:
# 1) проценты → доля в интервале [0;1]
internet_long <- internet_long %>%
  dplyr::mutate(
    internet_share = internet_pct / 100
  )

# 2) стандартизация доли (z-score по всей панели)
mean_p <- mean(internet_long$internet_share, na.rm = TRUE)
std_p  <- stats::sd(internet_long$internet_share, na.rm = TRUE)

if (is.na(std_p) || std_p == 0) {
  internet_long$internet_share_std <- 0
} else {
  internet_long$internet_share_std <- (internet_long$internet_share - mean_p) / std_p
}

# 3) логит-преобразование с защитой от 0 и 1
p_clip <- pmin(pmax(internet_long$internet_share, EPS), 1 - EPS)
internet_long$internet_logit <- log(p_clip / (1 - p_clip))

# 4) стандартизация логит-преобразованной переменной
mean_logit <- mean(internet_long$internet_logit, na.rm = TRUE)
std_logit  <- stats::sd(internet_long$internet_logit, na.rm = TRUE)

if (is.na(std_logit) || std_logit == 0) {
  internet_long$internet_logit_std <- 0
} else {
  internet_long$internet_logit_std <- (internet_long$internet_logit - mean_logit) / std_logit
}

# Итоговый набор переменных для показателя цифровизации
internet_long <- internet_long %>%
  dplyr::select(
    country_name, country_iso, year,
    internet_pct,
    internet_share,
    internet_share_std,
    internet_logit_std
  )

#------------------------------------------------------------------------------------------------
library(ggplot2)
library(patchwork)

p1 <- ggplot(internet_long, aes(internet_pct)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p2 <- ggplot(internet_long, aes(internet_logit_std)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()

p1 | p2

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# (7) Обработка показателей качества институтов (WGI) и построение интегрального индекса

# Период анализа
YEAR_START <- 2005
YEAR_END   <- 2019

# Подготовка исходной таблицы: приведение имён столбцов к строковому типу
colnames(wgi_df) <- as.character(colnames(wgi_df))

# В исходном файле обычно есть столбцы:
# "Country Name", "Country Code", "Indicator Name", "Indicator Code", "1996", "1998", ..., "2023"

# Выбор индикаторов институционального качества (оценка "Estimate")
needed_codes <- c(
  "VA.EST",  # Voice and Accountability
  "PV.EST",  # Political Stability and Absence of Violence/Terrorism
  "GE.EST",  # Government Effectiveness
  "RQ.EST",  # Regulatory Quality
  "RL.EST",  # Rule of Law
  "CC.EST"   # Control of Corruption
)

base_cols <- c("Country Name", "Country Code", "Indicator Name", "Indicator Code")

# Выбор годовых столбцов в заданном диапазоне
year_cols_all <- colnames(wgi_df)[grepl("^\\d{4}$", colnames(wgi_df))]
year_cols <- year_cols_all[
  as.integer(year_cols_all) >= YEAR_START &
    as.integer(year_cols_all) <= YEAR_END
]

# Оставляем только нужные индикаторы и выбранные годы
df <- wgi_df %>%
  dplyr::filter(`Indicator Code` %in% needed_codes) %>%
  dplyr::select(dplyr::all_of(base_cols), dplyr::all_of(year_cols))

# Преобразование формата данных из "широкого" в "длинный":
# для каждого индикатора формируется временной ряд по годам
wgi_long <- df %>%
  tidyr::pivot_longer(
    cols      = all_of(year_cols),
    names_to  = "year",
    values_to = "value"
  )

# Приведение типов и базовая очистка
wgi_long$year  <- as.integer(wgi_long$year)
wgi_long$value <- as.numeric(wgi_long$value)

wgi_long <- wgi_long %>%
  dplyr::filter(!is.na(value),
                !is.na(year),
                !is.na(`Country Code`))

# Исключение агрегатов Всемирного банка по кодам стран
WB_AGGREGATES <- c(
  "AFE","AFW",
  "ARB",
  "CEB","CSS",
  "EAP","EAR","EAS","ECA","ECS",
  "EMU","EUU",
  "FCS",
  "HIC","HPC",
  "IBD","IBT","IDA","IDB","IDX","INX",
  "LAC","LCN","LDC","LIC","LMC","LMY","LTE",
  "MEA","MIC","MNA",
  "NAC",
  "OED","OSS",
  "PRE","PSS","PST",
  "SAS","SSA","SSD","SSF","SST",
  "TEA","TEC",
  "TLA","TMN","TSA","TSS",
  "UMC",
  "WLD",
  "WBG"   # агрегаты Всемирного банка
)

wgi_long <- wgi_long %>%
  dplyr::filter(!(`Country Code` %in% WB_AGGREGATES))

# Приведение кодов стран к единому ISO3-формату
wgi_long <- wgi_long %>%
  dplyr::mutate(
    country_iso = toupper(`Country Code`)
  )

wgi_long$country_iso[wgi_long$country_iso == "ROM"] <- "ROU"  # Romania
wgi_long$country_iso[wgi_long$country_iso == "ZAR"] <- "COD"  # Congo, Dem. Rep.

wgi_long$year <- as.integer(wgi_long$year)

# Сопоставление кода индикатора и короткого названия переменной
code_to_short <- c(
  "VA.EST" = "va",
  "PV.EST" = "ps",
  "GE.EST" = "ge",
  "RQ.EST" = "rq",
  "RL.EST" = "rl",
  "CC.EST" = "cc"
)

wgi_long$ind_short <- code_to_short[wgi_long$`Indicator Code`]

# Преобразование к формату "в ширину":
# для каждой комбинации (страна, год) — шесть столбцов с индикаторами
institutions_wide <- wgi_long %>%
  dplyr::select(country_iso, year, ind_short, value) %>%
  tidyr::pivot_wider(
    names_from  = ind_short,
    values_from = value
  )

# На данном шаге получаем:
# country_iso, year, va, ps, ge, rq, rl, cc

# Стандартизация каждого индикатора по всей панели (z-score)
ind_cols <- c("va", "ps", "ge", "rq", "rl", "cc")

for (col_name in ind_cols) {
  m  <- mean(institutions_wide[[col_name]], na.rm = TRUE)
  sd_val <- stats::sd(institutions_wide[[col_name]], na.rm = TRUE)
  
  new_name <- paste0(col_name, "_std")
  
  if (is.na(sd_val) || sd_val == 0) {
    institutions_wide[[new_name]] <- NA_real_
  } else {
    institutions_wide[[new_name]] <- (institutions_wide[[col_name]] - m) / sd_val
  }
}

# Построение интегрального индекса институтов с помощью PCA
std_cols <- paste0(ind_cols, "_std")

# Отбираем наблюдения, где есть данные по всем шести стандартизированным индикаторам
mask_full <- stats::complete.cases(institutions_wide[, std_cols])

# Главные компоненты рассчитываются по уже стандартизированным переменным
pca_res <- stats::prcomp(
  institutions_wide[mask_full, std_cols],
  center  = FALSE,
  scale.  = FALSE
)

# Используем первую главную компоненту и дополнительно нормируем её до z-score
pc1 <- pca_res$x[, 1]

pc1_mean <- mean(pc1, na.rm = TRUE)
pc1_sd   <- stats::sd(pc1, na.rm = TRUE)

if (is.na(pc1_sd) || pc1_sd == 0) {
  pc1_z <- rep(NA_real_, length(pc1))
} else {
  pc1_z <- (pc1 - pc1_mean) / pc1_sd
}

institutions_wide$institutions_pca_std <- NA_real_
institutions_wide$institutions_pca_std[mask_full] <- pc1_z

# Финальный датасет с показателями качества институтов
institutions_long <- institutions_wide %>%
  dplyr::arrange(country_iso, year)

# На выходе:
# country_iso, year,
# va, ps, ge, rq, rl, cc,
# va_std, ps_std, ge_std, rq_std, rl_std, cc_std,
# institutions_pca_std

#---------------------------------------------------------------------------------------------------
ggplot(institutions_long, aes(institutions_pca_std)) +
  geom_histogram(color = "black", fill = "steelblue") +
  theme_minimal()


####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
##################Переходим к следующему этапу --> Шаг 2 Объединение данных##########################################################################
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------


# Объединение всех источников данных в единую панель

# Базовый набор — показатели ВВП на душу населения (PPP)
base_cols <- c(
  "country_name",
  "country_iso",
  "year",
  "gdppc_ppp_const_intl",
  "ln_gdppc_ppp"
)

gdp_base <- gdp_pc_ppp_long[, base_cols]

gdp_base <- gdp_base %>%
  dplyr::mutate(
    country_iso = toupper(as.character(country_iso)),
    year        = as.integer(year)
  )

# Функция «безопасного» объединения:
# 1) при необходимости удаляет country_name из правой таблицы,
# 2) приводит форматы country_iso и year,
# 3) делает inner join по стране и году.
safe_merge <- function(left, right) {
  right2 <- right
  
  if ("country_name" %in% names(right2)) {
    right2 <- dplyr::select(right2, -country_name)
  }
  
  right2 <- right2 %>%
    dplyr::mutate(
      country_iso = toupper(as.character(country_iso)),
      year        = as.integer(year)
    )
  
  dplyr::inner_join(left, right2, by = c("country_iso", "year"))
}

# Последовательное объединение всех подготовленных блоков
panel <- gdp_base

panel <- safe_merge(panel, kof_long)
panel <- safe_merge(panel, institutions_long)
panel <- safe_merge(panel, internet_long)
panel <- safe_merge(panel, resources_long)
panel <- safe_merge(panel, fdi_long)
panel <- safe_merge(panel, trade_long)

# Сортировка и расчёт длины временного ряда по каждой стране
panel <- panel %>%
  dplyr::arrange(country_iso, year) %>%
  dplyr::group_by(country_iso) %>%
  dplyr::mutate(
    n_years = dplyr::n()
  ) %>%
  dplyr::ungroup()


# Формирование основных выборок по длине временного ряда

# Основная выборка: исключаем страны, представленные только одним годом
panel_main <- panel %>%
  dplyr::filter(n_years >= 2)

# Строгая выборка: только страны с полноценным временным рядом (не менее 10 лет)
panel_strict <- panel %>%
  dplyr::filter(n_years >= 10)


####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
##################Переходим к следующему этапу --> Шаг 3 Описательная статистка######################################################################
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

# === Описательная статистика по строгой панели (panel_strict) ===

# 1. Общая информация о данных
cat("Всего наблюдений:", nrow(panel_strict), "\n")
cat("Число переменных:", ncol(panel_strict), "\n")
cat("Число стран:", dplyr::n_distinct(panel_strict$country_iso), "\n")
cat("Минимальный год:", min(panel_strict$year, na.rm = TRUE), "\n")
cat("Максимальный год:", max(panel_strict$year, na.rm = TRUE), "\n\n")

# 2. Проверка сбалансированности панели:
#    для каждой страны считаем количество доступных лет
years_per_country <- panel_strict %>%
  dplyr::group_by(country_iso) %>%
  dplyr::summarise(
    n_years_country = dplyr::n_distinct(year),
    .groups = "drop"
  )

cat("Распределение числа лет по странам (частоты):\n")
years_dist <- table(years_per_country$n_years_country)
print(years_dist)

head(years_per_country[order(years_per_country$n_years_country), ])

# 3. Пропуски по ключевым переменным

vars_of_interest <- c(
  "ln_gdppc_ppp",
  "kof_econ_dejure",
  "institutions_pca_std",
  "internet_share_std",
  "ln1p_resources_share",
  "fdi_pct_gdp_wins",
  "trade_share_wins"
)

# Оставляем только реально существующие в датасете переменные
vars_of_interest <- vars_of_interest[vars_of_interest %in% names(panel_strict)]

missing_counts <- sapply(panel_strict[, vars_of_interest, drop = FALSE],
                         function(x) sum(is.na(x)))
missing_share  <- missing_counts / nrow(panel_strict)

missing_table <- data.frame(
  variable      = vars_of_interest,
  missing_count = as.numeric(missing_counts),
  missing_share = round(as.numeric(missing_share), 3)
) %>%
  dplyr::arrange(dplyr::desc(missing_share))

cat("\nПропуски по ключевым переменным:\n")
print(missing_table)

# 4. Таблица описательной статистики (аналог describe().T из Python)

summ_one_var <- function(x) {
  x_num <- as.numeric(x)
  x_num <- x_num[!is.na(x_num)]
  
  if (length(x_num) == 0) {
    return(
      data.frame(
        N      = 0,
        mean   = NA_real_,
        sd     = NA_real_,
        min    = NA_real_,
        p25    = NA_real_,
        median = NA_real_,
        p75    = NA_real_,
        max    = NA_real_
      )
    )
  }
  
  qs <- stats::quantile(x_num, probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  
  data.frame(
    N      = length(x_num),
    mean   = mean(x_num),
    sd     = stats::sd(x_num),
    min    = min(x_num),
    p25    = qs[1],
    median = qs[2],
    p75    = qs[3],
    max    = max(x_num)
  )
}

summary_list <- lapply(vars_of_interest, function(v) {
  res <- summ_one_var(panel_strict[[v]])
  res$variable <- v
  res
})

summary_table <- do.call(rbind, summary_list) %>%
  dplyr::relocate(variable, .before = N) %>%
  dplyr::mutate(
    mean   = round(mean,   3),
    sd     = round(sd,     3),
    min    = round(min,    3),
    p25    = round(p25,    3),
    median = round(median, 3),
    p75    = round(p75,    3),
    max    = round(max,    3)
  )

cat("\nТаблица описательной статистики по ключевым переменным:\n")
print(summary_table)

# 5. Корреляционная матрица по ключевым переменным

corr_mat <- stats::cor(
  panel_strict[, vars_of_interest, drop = FALSE],
  use = "pairwise.complete.obs"
)

corr_mat_round <- round(corr_mat, 3)

cat("\nКорреляционная матрица (округление до 3 знаков):\n")
print(corr_mat_round)

# 6. Гистограммы распределения ключевых переменных

# Можно нарисовать простой набор гистограмм базовыми средствами R
# (подойдёт и для отчёта, и для черновых графиков).

old_par <- par(no.readonly = TRUE)  # сохраним настройки графики
on.exit(par(old_par))               # восстановим их после построения

n_vars <- length(vars_of_interest)
n_rows <- ceiling(n_vars / 3)

par(mfrow = c(n_rows, 3))

for (v in vars_of_interest) {
  x <- panel_strict[[v]]
  hist(
    x,
    breaks = 30,
    main   = v,
    xlab   = "",
    col    = "grey",
    border = "white"
  )
}

####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
##################Переходим к следующему этапу --> Шаг 4 Регрессионная модель########################################################################
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------

#Краткий чек-лист по шагам 
# 4.1 — записать уравнение, описать переменные и стандартизацию.
# 4.2 — оценить одну наивную pooled-модель и использовать её только как плавный вход.
# 4.3 — FE и RE → Hausman; в тексте — только вывод в пользу FE.
# 4.4 — FE baseline + FE с модераторами + FE с взаимодействиями (clustered SE); обозначить главную модель.
# 4.5 — повторить главную модель с Driscoll–Kraay; описать как проверку устойчивости.
# 4.6 — оценить одну динамическую FE-модель с лагом lnGDP как аккуратное расширение.

#------------------------------------------------------------------------------------------------------------------------------------------------------

# 4.2 — записать уравнение, описать переменные и стандартизацию.

#------------------------------------------------------------------------------------------------------------------------------------------------------

#Наивная pooled-модель: только KOF
# Убедимся, что пакет plm загружен
library(plm)

# Превращаем датафрейм в панельный формат (на всякий случай — удобно для последующих моделей)
panel_strict_p <- pdata.frame(panel_strict, index = c("country_iso", "year"))

#Наивная pooled OLS-модель: ln_gdppc_ppp ~ KOF
model_pooled_simple <- plm(
  ln_gdppc_ppp ~ kof_econ_dejure_std,
  data  = panel_strict_p,
  model = "pooling"
)

summary(model_pooled_simple)

#-------------------------------------------------------------
#-------------------визуализация------------------------------------------
#-------------------------------------------------------------
# прямая регрессии (pooled)
library(ggplot2)

ggplot(panel_strict, aes(x = kof_econ_dejure_std, y = ln_gdppc_ppp)) +
  geom_point(alpha = 0.2) +                     # полупрозрачные точки
  geom_smooth(method = "lm", se = FALSE) +      # прямая регрессии
  labs(
    x = "Экономическая глобализация (KOF, std)",
    y = "ln ВВП на душу населения (PPP)",
    title = "Наивная связь между глобализацией и уровнем дохода"
  ) +
  theme_minimal()

#--------------------------------------------------------------------

#library(dplyr)
#library(ggplot2)
# Дополнительный (опциональный) график: средний lnGDP по квинтилям KOF
# Что он показывает: разбиваем страны-годы на 5 групп по KOF (quintiles),
# считаем средний ln_gdppc_ppp в каждой группе,
# строим столбиковый график: по оси X — квинтиль KOF, по Y — средний lnGDP.

panel_strict_quint <- panel_strict %>%
  mutate(
    kof_quintile = ntile(kof_econ_dejure_std, 5)
  ) %>%
  group_by(kof_quintile) %>%
  summarise(
    mean_ln_gdppc = mean(ln_gdppc_ppp, na.rm = TRUE)
  )

ggplot(panel_strict_quint, aes(x = factor(kof_quintile), y = mean_ln_gdppc)) +
  geom_col() +
  labs(
    x = "Квинтили глобализации (KOF, std)",
    y = "Средний ln ВВП на душу населения",
    title = "Средний доход по уровням экономической глобализации"
  ) +
  theme_minimal()


#------------------------------------------------------------------------
# Pooled-модель с базовыми регрессорами
model_pooled_extended <- plm(
  ln_gdppc_ppp ~ kof_econ_dejure_std +
    institutions_pca_std +
    internet_share_std +
    trade_share_wins +
    fdi_pct_gdp_wins +
    ln1p_resources_share,
  data  = panel_strict_p,
  model = "pooling"
)

summary(model_pooled_extended)


#------------------------------------------------------------------------------------------------------------------------------------------------------

# 4.3 — FE и RE → Hausman; в тексте — только вывод в пользу FE

#------------------------------------------------------------------------------------------------------------------------------------------------------

library(plm)

# 
panel_strict_p <- pdata.frame(panel_strict, index = c("country_iso", "year"))

# Базовая спецификация (та же, что и потом в FE baseline),
# НО пока без кластеров и без взаимодействий — для Hausman.
formula_base <- ln_gdppc_ppp ~ kof_econ_dejure_std +
  institutions_pca_std +
  internet_share_std +
  trade_share_wins +
  fdi_pct_gdp_wins +
  ln1p_resources_share

# FE-модель (двухсторонние фиксированные эффекты: страна + год)
model_fe_base <- plm(
  formula_base,
  data   = panel_strict_p,
  model  = "within",
  effect = "twoways"
)

summary(model_fe_base)

# RE-модель (случайные эффекты, та же спецификация)
model_re_base <- plm(
  formula_base,
  data   = panel_strict_p,
  model  = "random",
  effect = "twoways"
)

summary(model_re_base)

# Hausman-test: FE vs RE
hausman_base <- phtest(model_fe_base, model_re_base)
hausman_base

#------------------------------------------------------------------------------------------------------------------------------------------------------

# 4.4 — FE baseline + FE с модераторами + FE с взаимодействиями (clustered SE); обозначить главную модель.

#------------------------------------------------------------------------------------------------------------------------------------------------------

library(plm)
library(lmtest)
library(sandwich)

# Если еще не сделано:
panel_strict_p <- pdata.frame(panel_strict, index = c("country_iso", "year"))

# Модель 1: FE baseline (KOF + базовые контролы, без институтов и интернета)
form_fe_m1 <- ln_gdppc_ppp ~ kof_econ_dejure_std +
  trade_share_wins +
  fdi_pct_gdp_wins +
  ln1p_resources_share

fe_m1 <- plm(
  form_fe_m1,
  data   = panel_strict_p,
  model  = "within",
  effect = "twoways"
)

fe_m1_cl <- coeftest(fe_m1,
                     vcov = vcovHC(fe_m1, type = "HC1", cluster = "group")
)


# Модель 2: FE + модераторы (institutions, internet), без взаимодействий
form_fe_m2 <- ln_gdppc_ppp ~ kof_econ_dejure_std +
  institutions_pca_std +
  internet_share_std +
  trade_share_wins +
  fdi_pct_gdp_wins +
  ln1p_resources_share

fe_m2 <- plm(
  form_fe_m2,
  data   = panel_strict_p,
  model  = "within",
  effect = "twoways"
)

fe_m2_cl <- coeftest(fe_m2,
                     vcov = vcovHC(fe_m2, type = "HC1", cluster = "group")
)


# Модель 3: FE + взаимодействия (главная модель)
form_fe_m3 <- ln_gdppc_ppp ~ 
  kof_econ_dejure_std * institutions_pca_std +
  kof_econ_dejure_std * internet_share_std +
  trade_share_wins +
  fdi_pct_gdp_wins +
  ln1p_resources_share

fe_m3 <- plm(
  form_fe_m3,
  data   = panel_strict_p,
  model  = "within",
  effect = "twoways"
)

fe_m3_cl <- coeftest(fe_m3,
                     vcov = vcovHC(fe_m3, type = "HC1", cluster = "group")
)

# Посмотреть результаты

# Модель 1: FE baseline (KOF + базовые контролы, без институтов и интернета)
fe_m1_cl
# Модель 2: FE + модераторы (institutions, internet), без взаимодействий
fe_m2_cl
# Модель 3: FE + взаимодействия (главная модель)
fe_m3_cl


#------------------------------визуализация-----------------------------------------------------

library(dplyr)
library(ggplot2)

get_coef_df <- function(ctest, model_name) {
  data.frame(
    term     = rownames(ctest),
    estimate = ctest[, 1],
    se       = ctest[, 2],
    model    = model_name,
    row.names = NULL
  )
}

df_coefs <- bind_rows(
  get_coef_df(fe_m1_cl, "M1: baseline"),
  get_coef_df(fe_m2_cl, "M2: +institutions, internet"),
  get_coef_df(fe_m3_cl, "M3: +interactions")
) %>%
  filter(term %in% c("kof_econ_dejure_std",
                     "institutions_pca_std",
                     "ln1p_resources_share"))

ggplot(df_coefs, aes(x = estimate, y = term, color = model)) +
  geom_point(position = position_dodge(width = 0.4)) +
  geom_errorbar(aes(xmin = estimate - 1.96 * se,
                    xmax = estimate + 1.96 * se),
                width = 0,
                position = position_dodge(width = 0.4)) +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    x = "Оценка коэффициента (95% ДИ)",
    y = "",
    color = "Модель",
    title = "Сравнение оценок KOF, институтов и ресурсов в FE-моделях"
  ) +
  theme_minimal()

#------------------------------------------------------------------------------------------------------------------------------------------------------

# 4.5 — повторить главную модель с Driscoll–Kraay; описать как проверку устойчивости.

#------------------------------------------------------------------------------------------------------------------------------------------------------


library(plm)
library(lmtest)
library(sandwich)

# fe_m3 уже оценен как:
# fe_m3 <- plm(form_fe_m3, data = panel_strict_p, model = "within", effect = "twoways")

# Driscoll–Kraay vcov (панель: страны x годы)
# maxlag можно взять, например, 2 или 3 (автокорреляция по времени)
vcov_dk_m3 <- vcovSCC(
  fe_m3,
  type   = "HC1",
  maxlag = 2,       # можно 2 или 3
  cluster = "group" # кластеризация по странам
)

fe_m3_dk <- coeftest(fe_m3, vcov = vcov_dk_m3)

fe_m3_dk

#---------------визуалихация-----------------------------------------------------------------------

library(broom)
library(dplyr)
library(ggplot2)

# Собираем коэффициенты для clustered и DK
# 1) clustered
coef_cl <- tidy(fe_m3_cl) %>%
  filter(term %in% c("kof_econ_dejure_std", "institutions_pca_std")) %>%
  mutate(se = std.error,
         model = "FE + clustered")

# 2) DK
coef_dk <- tidy(fe_m3_dk) %>%
  filter(term %in% c("kof_econ_dejure_std", "institutions_pca_std")) %>%
  mutate(se = std.error,
         model = "FE + Driscoll-Kraay")

coef_all <- bind_rows(coef_cl, coef_dk) %>%
  mutate(
    lower = estimate - 1.96 * se,
    upper = estimate + 1.96 * se,
    term  = recode(term,
                   "kof_econ_dejure_std" = "KOF (std)",
                   "institutions_pca_std" = "Institutions (std)")
  )

ggplot(coef_all, aes(x = term, y = estimate, colour = model)) +
  geom_point(position = position_dodge(width = 0.4)) +
  geom_errorbar(aes(ymin = lower, ymax = upper),
                width = 0.1,
                position = position_dodge(width = 0.4)) +
  labs(
    x = "",
    y = "Оценка коэффициента",
    title = "Сравнение оценок: FE + clustered vs FE + Driscoll–Kraay"
  ) +
  theme_minimal()

#------------------------------------------------------------------------------------------------------------------------------------------------------

# 4.6 — оценить одну динамическую FE-модель с лагом lnGDP как аккуратное расширение.

#------------------------------------------------------------------------------------------------------------------------------------------------------
library(plm)
library(lmtest)
library(sandwich)

# Если pdata.frame уже есть, повторно создавать не нужно:
# panel_strict_p <- pdata.frame(panel_strict, index = c("country_iso", "year"))

# Динамическая спецификация:
form_dyn <- ln_gdppc_ppp ~ lag(ln_gdppc_ppp, 1) +
  kof_econ_dejure_std +
  institutions_pca_std +
  internet_share_std +
  trade_share_wins +
  fdi_pct_gdp_wins +
  ln1p_resources_share

dyn_fe <- plm(
  form_dyn,
  data   = panel_strict_p,
  model  = "within",
  effect = "twoways"
)

# Кластерные стандартные ошибки по странам
dyn_fe_cl <- coeftest(
  dyn_fe,
  vcov = vcovHC(dyn_fe, type = "HC1", cluster = "group")
)

dyn_fe_cl

#--------------------------визуализация------------------------------------------------------------

library(dplyr)
library(ggplot2)

# Делаем лаг прямо в обычном data.frame
panel_dyn <- panel_strict %>%
  arrange(country_iso, year) %>%
  group_by(country_iso) %>%
  mutate(
    ln_gdppc_lag = dplyr::lag(ln_gdppc_ppp, 1)
  ) %>%
  ungroup() %>%
  filter(!is.na(ln_gdppc_lag))

ggplot(panel_dyn, aes(x = ln_gdppc_lag, y = ln_gdppc_ppp)) +
  geom_point(alpha = 0.2) +                     # полупрозрачные точки
  geom_smooth(method = "lm", se = FALSE) +      # прямая регрессии
  labs(
    x = "ln ВВП на душу населения (t-1)",
    y = "ln ВВП на душу населения (t)",
    title = "Инерция дохода: связь между текущим и прошлогодним ВВП на душу"
  ) +
  theme_minimal()

#---------------------------------------------------------------------------------------------

library(ggplot2)

rho <- 0.8926  # примерно твой коэффициент при лаге ln_gdppc_ppp
horizon <- 10

df_dyn <- data.frame(
  t = 0:horizon,
  effect = rho^(0:horizon)
)

ggplot(df_dyn, aes(x = t, y = effect)) +
  geom_line() +
  geom_point() +
  labs(
    x = "Годы после шока",
    y = "Относительный эффект на ln ВВП",
    title = "Инерция дохода в динамической FE-модели"
  ) +
  theme_minimal()



####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
##################Переходим к следующему этапу --> Шаг 5 Диагностики########################################################################
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
####-------------------------------------------------------------------------------------------------------------------------------------------------
#План действия
#5.1. Проверка мультиколлинеарности
#5.2. Автокорреляция и гетероскедастичность ошибок
#5.3. Кросс-секционная зависимость
#5.4. Проверка возможной эндогенности (опционально, при наличии IV)
#5.5. Выводы по диагностике и робастности


#-----------------------------------------------------------------------------------------------------------------------------------------------------
#5.1. Проверка мультиколлинеарности
#-----------------------------------------------------------------------------------------------------------------------------------------------------

# Вектор регрессоров, которые хотим проверить в M3
vif_vars <- c(
  "kof_econ_dejure_std",
  "institutions_pca_std",
  "internet_share_std",
  "trade_share_wins",
  "fdi_pct_gdp_wins",
  "ln1p_resources_share"
)

# Функция для расчёта VIF без дополнительных пакетов
vif_manual <- function(data, vars) {
  res <- numeric(length(vars))
  names(res) <- vars
  
  for (v in vars) {
    others <- setdiff(vars, v)
    # Строим формулу: v ~ остальные
    f <- as.formula(
      paste(v, "~", paste(others, collapse = " + "))
    )
    m <- lm(f, data = data)
    r2 <- summary(m)$r.squared
    res[v] <- 1 / (1 - r2)
  }
  
  return(res)
}

vif_values <- vif_manual(panel_strict, vif_vars)
vif_values


#-----------------------------------------------------------------------------------------------------------------------------------------------------
#5.2. Автокорреляция и гетероскедастичность ошибок
#-----------------------------------------------------------------------------------------------------------------------------------------------------
#5.2.1 Тест на автокорреляцию (Wooldridge для FE)
library(plm)
library(lmtest)

# Тест Wooldridge на серийную корреляцию (AR(1)) в FE-модели
wooldridge_fe_m3 <- pwartest(fe_m3)
wooldridge_fe_m3

#-----------------------------------------------------------------------------------------------------------------

#5.2.2 Гетероскедастичность
library(lmtest)

# "Плоская" модель, та же правая часть, что в M3, без FE
lm_ols_m3 <- lm(
  ln_gdppc_ppp ~ kof_econ_dejure_std * institutions_pca_std +
    kof_econ_dejure_std * internet_share_std +
    trade_share_wins +
    fdi_pct_gdp_wins +
    ln1p_resources_share,
  data = panel_strict
)

# Breusch–Pagan тест на гетероскедастичность
bp_m3 <- bptest(lm_ols_m3)
bp_m3

#-----------------------------------------------------------------------------------------------------------------------------------------------------
#5.3. Кросс-секционная зависимость
#-----------------------------------------------------------------------------------------------------------------------------------------------------
#5.3.1. Код в R (Pesaran CD / pcdtest)
library(plm)

# Тест Pesaran CD на кросс-секционную зависимость
cd_m3 <- pcdtest(fe_m3, test = "cd")
cd_m3
#----------------------------------------------------------------------------------------------------------------------------------------------
  
  
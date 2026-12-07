cfg <- list()
cfg$analysis <- list(alpha=0.10, out_dir='result')
cfg$inputs <- 'input.rds'
cfg$window <- 7
cfg$data_end_year <- 2025
cfg$stage_years <- 2016:cfg$data_end_year
cfg$conn_years <- 2016:(cfg$data_end_year-floor(cfg$window/2))
cfg$stage_score_year <- cfg$data_end_year
cfg$its <- list(cutoff=2016, h_before=7, h_after=6)

# SDG columns.
cfg$sdg_cols_full <- c("SDGIndex", paste0("SDG", 1:17))  # the overall index
cfg$sdg_goals     <- paste0("SDG", 1:17)                 # The 17 SDGs
cfg$sdg_levels    <- cfg$sdg_goals

cfg$independent_vars <- c(
  # Political factors.
  "Timescore",                 # Attention to the 2030 Agenda
  "PoliticalStability",        # Political stability and absence of violence/terrorism
  "VoiceAndAccountability",    # Voice and accountability
  "RegulatoryQuality",         # Regulatory quality
  # Economic factors.
  "GDP",                       # GDP/USD
  "GDPperCapita",              # GDP per capita/USD
  "AgricultureInGDP",          # Agriculture in GDP/%
  "IndustryInGDP",             # Industry in GDP/%
  "ResourcesInGDP",            # Resource in GDP/%
  "TradeInGDP",                # Trade in GDP/%
  # Social factors.
  "Urbanization",              # Urbanization/%
  "PopulationDensity",         # Population density/people km-2
  "SDGtotal2015"               # SDG Index score (2015)
)

# Income levels.
cfg$income_levels <- c("Low income", "Lower middle income", "Upper middle income", "High income")
cfg$stage_levels  <- c("Prioritized", "Systemic", "Targeted", "Protective")

# Colors for figs.
cfg$sdg_colors_18 <- c(
  '#EA1B2D', '#D19E28', '#269A45', '#C11E31', '#EF4129',
  '#00ADD8', '#FBB611', '#8E1737', '#F26D22', '#DF1382',
  '#F99D22', '#CC8B27', '#47773D', '#007CBA', '#3EAE48',
  '#01548A', '#1A3666', 'black'
)

cfg$sdg_colors_17 <- c(
  '#E5243B', '#DDA63A', '#4C9F38', '#C5192D', '#FF3A21',
  '#26BDE2', '#FCC30B', '#A21942', '#FD6925', '#DD1367',
  '#FD9D24', '#BF8B2E', '#3F7E44', '#0A97D9', '#56C02B',
  '#00689D', '#19486A'
)
names(cfg$sdg_colors_17) <- cfg$sdg_goals

cfg$fill_colors <- c(Stage2 = "#A8D4DC", Stage3 = "#FACBB5", Stage1 = "#CBE1D5", Stage7 = "#ADB9CC")
cfg$line_colors <- c(Stage2 = "#42A5B9", Stage3 = "#FF7134", Stage1 = "#3E7158", Stage7 = "#637FA6")

cfg$red_colors   <- grDevices::colorRampPalette(c("#913449", "#D8ABB2"))(9)
cfg$blue_colors  <- grDevices::colorRampPalette(c("#258DB5", "#B5D8E8"))(9)
cfg$green_colors <- grDevices::colorRampPalette(c("#68A95B", "#D0E5C5"))(9)


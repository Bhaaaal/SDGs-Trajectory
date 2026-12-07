if (.Platform$OS.type == 'windows')
  invisible(Sys.setlocale('LC_CTYPE', 'English_United States.utf8'))

packages <- c('dplyr', 'tidyr', 'purrr', 'tibble', 'igraph',
              'Hmisc', 'ggplot2', 'car', 'rstatix', 'multcompView',
              'sf', 'ragg', 'scales', 'its.analysis', 'stringi')
for (package in packages)
  suppressPackageStartupMessages(library(package, character.only = TRUE))
library(grid)

for (script in c('config', 'functions', 'itsa_core', 'stages', 'analysis',
                 'figures/Fig1', 'figures/Fig3', 'figures/Fig4'))
  source(paste0('scripts/', script, '.R'))
inputs <- readRDS(cfg$inputs)

old_device <- options(device = function(...) grDevices::pdf(file = NULL))
tryCatch({
  analysis <- analyze_data()
  render_fig1(analysis)
  render_fig3(analysis)
  render_fig4(analysis)
}, finally = {
  grDevices::graphics.off()
  options(old_device)
})

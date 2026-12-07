# Analyze SDG stages.
analyze_stages <- function(raw) {
  df <- raw

  all_data <- connectivity_stage(df)

  connectivity <- all_data[all_data$country != "World", ]

  connectivity <- prepare_stage(connectivity, df)

  connectivity <- assign_stage(connectivity)

  stage_summary <- connectivity %>%
    group_by(Country, stage) %>%
    summarise(SDG_list = paste(SDG, collapse = ", "), .groups = "drop") %>%
    ungroup()
  stage_wide <- stage_summary %>% pivot_wider(names_from = stage, values_from = SDG_list)

  connectivity <- calculate_delta(connectivity)

  income_data <- inputs$country_groups %>% select(Country, Income)

  data_all <- connectivity %>% left_join(income_data, by = "Country")

  list(summary=stage_wide, data=data_all)
}

# Evaluate progress against expectations.
evaluate_progress <- function(raw, stage) {
  df <- raw[raw$Country != "World", ]

  all_data <- connectivity_window(df, window_size = cfg$window, step_size = 1)

  positive_wide <- all_data %>%
    select(Country, Window_Center, SDG, wdp) %>%
    pivot_wider(names_from = SDG, values_from = wdp) %>%
    rename(Year = Window_Center)
  negative_wide <- all_data %>%
    select(Country, Window_Center, SDG, wdn) %>%
    pivot_wider(names_from = SDG, values_from = wdn) %>%
    rename(Year = Window_Center)
  stages <- stage$summary

  stage1 <- stage_expectation(stages, df, positive_wide, negative_wide, stage_col = "Stage1", mode = "improve")
  stage2 <- stage_expectation(stages, df, positive_wide, negative_wide, stage_col = "Stage2", mode = "improve")
  stage3 <- stage_expectation(stages, df, positive_wide, negative_wide, stage_col = "Stage3", mode = "improve")
  stage7 <- stage_expectation(stages, df, positive_wide, negative_wide, stage_col = "Stage7", mode = "maintain")

  final_data <- stage_proportions(stage1, stage2, stage3, stage7)

  list(positive=positive_wide, negative=negative_wide, proportions=final_data)
}

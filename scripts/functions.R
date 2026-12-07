# Fit standardized linear regression.
fit_standardized_lm <- function(df, dep_var, indep_vars) {
  df_clean <- df[, c(dep_var, indep_vars)] %>% na.omit()
  X_scaled <- as.data.frame(scale(df_clean[, indep_vars]))
  Y_scaled <- scale(df_clean[[dep_var]])
  final_df <- cbind(Y_scaled, X_scaled)
  formula <- as.formula(paste("Y_scaled ~", paste(colnames(X_scaled), collapse = " + ")))
  model <- lm(formula, data = final_df)
  coeff_matrix <- summary(model)$coefficients
  coeff_matrix[, "Pr(>|t|)"] <- base::format.pval(coeff_matrix[, "Pr(>|t|)"], digits = 6)
  list(coefficients = coeff_matrix, model = model)
}

# Mask consecutive duplicate scores.
clean_scores <- function(data, sdg_cols) {
  dedup_consecutive <- function(group) {
    for (sc in sdg_cols) {
      v <- group[[sc]]
      previous <- dplyr::lag(v)
      v[which(!is.na(v) & !is.na(previous) & v == previous)] <- NA
      group[[sc]] <- v
    }
    group
  }
  suppressWarnings(data %>% group_by(Country) %>% do(dedup_consecutive(.)))
}

# Calculate evenness for each country and year.
calculate_ES <- function(raw) {
  data <- raw[, -3]
  data$Evenness_Index <- vapply(seq_len(nrow(data)), function(i) {
    sdg_scores <- na.omit(as.numeric(data[i, grep("^SDG", names(data))]))
    n <- length(sdg_scores)
    Si <- sum(1/n*pi * sdg_scores^2)
    r_max <- max(sdg_scores)
    r_min <- min(sdg_scores)
    Li <- 2 * abs(r_max - r_min) + sum(2 * pi * sdg_scores*1/n)
    (400 * pi * Si) / (Li^2)
  }, numeric(1))
  data
}

# Check for constant values.
is_constant <- function(x) {
  if (all(is.na(x))) return(FALSE)
  length(unique(na.omit(x))) == 1
}

# Remove invalid SDG columns.
clean_sdg <- function(data) {
  cleaned_data <- data[, -c(1:3), drop = FALSE]
  cleaned_data <- cleaned_data[, !apply(cleaned_data, 2, function(x) all(is.na(x))), drop = FALSE]
  cleaned_data <- cleaned_data[, !apply(cleaned_data, 2, is_constant), drop = FALSE]
  cleaned_data
}

# Extract significant correlation edges.
build_edges <- function(cor_matrix, cor_pvalues, positive = TRUE) {
  ut <- upper.tri(cor_matrix, diag = FALSE)
  from <- rownames(cor_matrix)[row(cor_matrix)[ut]]
  to   <- rownames(cor_matrix)[col(cor_matrix)[ut]]
  r    <- cor_matrix[ut]
  p    <- cor_pvalues[ut]
  keep <- if (positive) (r > 0 & p < 0.05) else (r < 0 & p < 0.05)
  keep <- !is.na(keep) & keep
  data.frame(x = from[keep], y = to[keep], r = r[keep], stringsAsFactors = FALSE)
}

# Calculate sliding-window density for each country.
density_window <- function(df, window_size = 7) {
  country_results <- list()
  for (country_name in unique(na.omit(df$Country))) {
    country_df <- df %>% filter(Country == country_name)
    years <- sort(unique(country_df$Year))
    if (length(years) == 0 || max(years) - min(years) + 1 < window_size) {
      country_results[[as.character(country_name)]] <- data.frame()
      next
    }
    start_years <- seq(min(years), max(years) - window_size + 1, by = 1)
    results <- list()
    for (start in start_years) {
      end <- start + window_size - 1
      center_year <- start + floor(window_size / 2)
      window_data <- country_df %>% filter(Year >= start & Year <= end)
      sdg_clean <- clean_sdg(window_data)
      if (ncol(sdg_clean) < 2) next

      cor_matrix <- cor(sdg_clean, use = "pairwise.complete.obs", method = "spearman")
      cor_pvalues <- matrix(NA, ncol = ncol(sdg_clean), nrow = ncol(sdg_clean))
      for (i in 1:(ncol(sdg_clean) - 1)) {
        for (j in (i + 1):ncol(sdg_clean)) {
          test <- cor.test(sdg_clean[[i]], sdg_clean[[j]], method = "spearman")
          cor_pvalues[i, j] <- test$p.value
          cor_pvalues[j, i] <- test$p.value
        }
      }

      # Positive/negative networks
      positive_edges <- build_edges(cor_matrix, cor_pvalues, positive = TRUE)
      negative_edges <- build_edges(cor_matrix, cor_pvalues, positive = FALSE)

      max_edges <- choose(17, 2)

      estimable <- upper.tri(cor_matrix) & is.finite(cor_matrix) & is.finite(cor_pvalues)
      positive_density <- if (any(estimable)) sum(abs(positive_edges$r)) / max_edges else NA_real_
      negative_density <- if (any(estimable)) sum(abs(negative_edges$r)) / max_edges else NA_real_

      metrics <- data.frame(Country = country_name, Window_Center = center_year,
                            Window_Start = start, Window_End = end,
                            Positive_Density = positive_density,
                            Negative_Density = negative_density)
      results[[as.character(center_year)]] <- metrics
    }
    country_results[[as.character(country_name)]] <- bind_rows(results)
  }
  bind_rows(country_results)
}

# Convert correlation matrices to a long table.
flatten_corr <- function(cor_r, cor_p) {
  ut <- upper.tri(cor_r)
  data.frame(from = rownames(cor_r)[row(cor_r)[ut]],
             to = rownames(cor_r)[col(cor_r)[ut]],
             estimate = cor_r[ut],
             p.value = cor_p[ut])
}

# Remove constant columns for stage analysis.
drop_constant_stage <- function(data) {
  data[, sapply(data, function(x) n_distinct(na.omit(x)) > 1)]
}

# Calculate stage connectivity.
connectivity_stage <- function(df) {
  countries <- unique(df$Country)
  all_data <- data.frame()
  for (country in countries) {
    data <- df %>% filter(Country == !!country & Year %in% cfg$stage_years)
    data_cleaned <- drop_constant_stage(data[, -(1:3)])
    if (ncol(data_cleaned) > 1) {
      temp_corr <- Hmisc::rcorr(as.matrix(data_cleaned), type = "spearman")
      corr_list <- flatten_corr(temp_corr$r, temp_corr$P)
      edges <- corr_list[, c("from", "to", "estimate")]
      pvalue <- corr_list[, c("from", "to", "p.value")]
      net <- graph_from_data_frame(edges, directed = FALSE)
      pnet <- graph_from_data_frame(pvalue, directed = FALSE)
      pcor.r <- as_adjacency_matrix(net, type = "both", attr = "estimate", sparse = FALSE)
      pcor.p <- as_adjacency_matrix(pnet, type = "both", attr = "p.value", sparse = FALSE)
      pcor.r[pcor.p > 0.05] <- 0

      pr <- pcor.r; pr[pr < 0] <- 0
      ig <- graph_from_adjacency_matrix(pr, mode = "undirected", weighted = TRUE, diag = FALSE)
      wdp <- rowSums(pr) / (ncol(pr) - 1) * degree(ig)

      pr <- pcor.r; pr[pr > 0] <- 0
      ig <- graph_from_adjacency_matrix(pr, mode = "undirected", weighted = TRUE, diag = FALSE)
      wdn <- abs(rowSums(pr)) / (ncol(pr) - 1) * degree(ig)

      pdata <- data.frame(wdp, wdn)
      pdata$name <- row.names(pdata)
      pdata$country <- country
      all_data <- bind_rows(all_data, pdata)
    }
  }
  all_data
}

# Prepare stage classification data.
prepare_stage <- function(all_data, df) {
  connectivity <- all_data %>%
    select(country, name, wdp, wdn) %>%
    rename(Country = country, SDG = name, P = wdp, N = wdn)

  df_endpoint <- df %>% filter(Year == cfg$stage_score_year)
  connectivity$Score <- NA
  for (i in 1:nrow(connectivity)) {
    country <- connectivity$Country[i]
    sdg <- connectivity$SDG[i]
    match_row <- df_endpoint %>% filter(Country == country)
    if (nrow(match_row) > 0) {
      if (sdg %in% names(match_row)) connectivity$Score[i] <- match_row[[sdg]]
    }
  }

  country_means <- connectivity %>%
    group_by(Country) %>%
    summarise(Pmean = mean(P, na.rm = TRUE), Nmean = mean(N, na.rm = TRUE),
              Scoremean = mean(Score, na.rm = TRUE), .groups = "drop")
  connectivity <- left_join(connectivity, country_means, by = "Country")

  percentiles <- connectivity %>%
    group_by(SDG) %>%
    summarise(rank25 = quantile(Score, 0.25, na.rm = TRUE),
              rank75 = quantile(Score, 0.75, na.rm = TRUE), .groups = "drop")
  connectivity <- left_join(connectivity, percentiles, by = "SDG")

  connectivity <- connectivity %>%
    mutate(P100 = (P - min(P, na.rm = TRUE)) / (max(P, na.rm = TRUE) - min(P, na.rm = TRUE)) * 100,
           N100 = (N - min(N, na.rm = TRUE)) / (max(N, na.rm = TRUE) - min(N, na.rm = TRUE)) * 100)
  country_means2 <- connectivity %>%
    group_by(Country) %>%
    summarise(P100mean = mean(P100, na.rm = TRUE), N100mean = mean(N100, na.rm = TRUE),
              .groups = "drop")
  connectivity <- left_join(connectivity, country_means2, by = "Country")
  connectivity
}

# Assign eight stages.
assign_stage <- function(connectivity) {
  connectivity$ifP <- NA
  connectivity$ifN <- NA
  connectivity$ifS <- NA
  connectivity$stage <- NA

  connectivity$ifP <- ifelse(connectivity$P > connectivity$Pmean, 1,
                             ifelse(connectivity$P <= connectivity$Pmean, -1, connectivity$ifP))
  connectivity$ifN <- ifelse(connectivity$N > connectivity$Nmean, 1,
                             ifelse(connectivity$N <= connectivity$Nmean, -1, connectivity$ifN))

  for (i in 1:nrow(connectivity)) {
    score <- connectivity$Score[i]
    rank25 <- connectivity$rank25[i]   # Q1
    rank75 <- connectivity$rank75[i]   # Q3
    scoremean <- connectivity$Scoremean[i]
    if (score > rank75) connectivity$ifS[i] <- 1
    if (score < rank25) connectivity$ifS[i] <- -1
    if (score >= rank25 && score <= rank75) {
      connectivity$ifS[i] <- ifelse(score > scoremean, 1, -1)
    }
  }

  connectivity$stage <- paste0("Stage", 1 + (connectivity$ifP + 1) / 2 +
                                (connectivity$ifN + 1) + 2 * (connectivity$ifS + 1))
  connectivity
}

# Calculate relative importance.
calculate_delta <- function(connectivity) {
  connectivity$delta <- sqrt((connectivity$P100 - connectivity$P100mean)^2 +
                             (connectivity$N100 - connectivity$N100mean)^2 +
                             (connectivity$Score - connectivity$Scoremean)^2)
  connectivity$delta <- ifelse(connectivity$ifS == 1 & connectivity$Score < connectivity$Scoremean,
                               sqrt((connectivity$P100 - connectivity$P100mean)^2 +
                                    (connectivity$N100 - connectivity$N100mean)^2),
                               connectivity$delta)
  connectivity$delta <- ifelse(connectivity$ifS == -1 & connectivity$Score > connectivity$Scoremean,
                               sqrt((connectivity$P100 - connectivity$P100mean)^2 +
                                    (connectivity$N100 - connectivity$N100mean)^2),
                               connectivity$delta)
  connectivity
}

# Compare SDG relative importance.
compare_delta <- function(df) {
  df <- df %>% mutate(SDG = droplevels(SDG)) %>% arrange(SDG)
  groups <- levels(df$SDG)
  k <- length(groups)
  empty_kw <- tibble(n_sdg = k, statistic = NA_real_, df = NA_real_,
                     p = NA_real_, significance = NA_character_)
  empty_letters <- tibble(SDG = groups, letter = NA_character_)

  if (k < 2) return(list(kw = empty_kw, dunn = tibble(), letters = empty_letters))
  if (n_distinct(df$delta) < 2) return(list(kw = empty_kw, dunn = tibble(), letters = empty_letters))

  kw <- kruskal.test(delta ~ SDG, data = df)
  p_kw <- kw$p.value
  significance <- case_when(p_kw < 0.01 ~ "***", p_kw < 0.05 ~ "**", p_kw < 0.10 ~ "*", TRUE ~ "NS")
  kw_result <- tibble(n_sdg = k, statistic = unname(kw$statistic), df = unname(kw$parameter),
                      p = p_kw, significance = significance)

  dunn <- rstatix::dunn_test(data = df, formula = delta ~ SDG, p.adjust.method = "BH")
  if (p_kw >= 0.10) {
    letter_vector <- setNames(rep("a", k), groups)
  } else {

    adjusted_p <- setNames(dunn$p.adj, paste(dunn$group1, dunn$group2, sep = "-"))
    letter_vector <- multcompView::multcompLetters2(
      delta ~ SDG, adjusted_p, as.data.frame(df), compare = "<", threshold = 0.10
    )$Letters
  }
  letters_result <- tibble(SDG = names(letter_vector), letter = unname(letter_vector))
  list(kw = kw_result, dunn = dunn, letters = letters_result)
}

# Remove constant columns for window analysis.
drop_constant_window <- function(data) {
  data[, sapply(data, function(x) dplyr::n_distinct(na.omit(x)) > 1), drop = FALSE]
}

# Calculate connectivity within one window.
calculate_connectivity <- function(window_data, sdg_columns) {
  sdg_data <- window_data[, sdg_columns, drop = FALSE]
  data_cleaned <- drop_constant_window(sdg_data)
  result <- data.frame(SDG = sdg_columns, wdp = NA_real_, wdn = NA_real_, stringsAsFactors = FALSE)
  if (ncol(data_cleaned) < 2) return(result)

  temp_corr <- tryCatch(Hmisc::rcorr(as.matrix(data_cleaned), type = "spearman"),
                        error = function(e) NULL)
  if (is.null(temp_corr)) return(result)

  pcor.r <- temp_corr$r
  pcor.p <- temp_corr$P
  pcor.r[is.na(pcor.p) | pcor.p > 0.05] <- 0
  pcor.r[is.na(pcor.r)] <- 0
  diag(pcor.r) <- 0

  pr <- pcor.r; pr[pr < 0] <- 0
  positive_graph <- graph_from_adjacency_matrix(pr, mode = "undirected", weighted = TRUE, diag = FALSE)
  wdp <- rowSums(pr) / (ncol(pr) - 1) * degree(positive_graph)

  pr <- pcor.r; pr[pr > 0] <- 0
  negative_graph <- graph_from_adjacency_matrix(pr, mode = "undirected", weighted = TRUE, diag = FALSE)
  wdn <- abs(rowSums(pr)) / (ncol(pr) - 1) * degree(negative_graph)

  connectivity_data <- data.frame(SDG = names(wdp), wdp = as.numeric(wdp),
                                  wdn = as.numeric(wdn), stringsAsFactors = FALSE)
  result %>% select(SDG) %>% left_join(connectivity_data, by = "SDG")
}

# Calculate sliding-window connectivity for each country.
connectivity_window <- function(df, window_size = 7, step_size = 1) {
  country_results <- list()
  for (country_name in unique(na.omit(df$Country))) {
    country_df <- df %>% filter(Country == country_name)
    years <- sort(unique(na.omit(country_df$Year)))
    if (length(years) < window_size) {
      country_results[[as.character(country_name)]] <- data.frame()
      next
    }

    start_years <- seq(min(years), max(years) - window_size + 1, by = step_size)
    results <- list()
    counter <- 1
    for (start in start_years) {
      end <- start + window_size - 1
      center_year <- start + floor(window_size / 2)
      window_data <- country_df %>% filter(Year >= start, Year <= end)
      if (length(unique(window_data$Year)) < window_size) next
      connectivity <- calculate_connectivity(window_data, cfg$sdg_goals)
      connectivity$Country <- country_name
      connectivity$Window_Center <- center_year
      connectivity$Window_Start <- start
      connectivity$Window_End <- end
      connectivity <- connectivity %>% select(Country, Window_Center, Window_Start, Window_End, SDG, wdp, wdn)
      results[[counter]] <- connectivity
      counter <- counter + 1
    }
    country_results[[as.character(country_name)]] <- bind_rows(results)
  }
  bind_rows(country_results)
}

# Evaluate stage expectations.
stage_expectation <- function(stages, sdg_data, pos_data, neg_data, stage_col, mode) {
  out <- data.frame(Country = character(), SDG = character(), coef = numeric(), P = numeric(),
                    coef1 = numeric(), P1 = numeric(), IF1 = integer(), IF2 = integer(),
                    IF3 = integer(), IF = integer(), stringsAsFactors = FALSE)
  for (i in 1:nrow(stages)) {
    country <- stages$Country[i]
    sdg_list <- unlist(strsplit(as.character(stages[i, stage_col]), ", "))
    for (sdg in sdg_list) {
      country_sdg <- sdg_data[sdg_data$Country == country & sdg_data$Year %in% cfg$stage_years, ]
      country_pos <- pos_data[pos_data$Country == country & pos_data$Year %in% cfg$conn_years, ]
      country_neg <- neg_data[neg_data$Country == country & neg_data$Year %in% cfg$conn_years, ]

      if (sdg %in% colnames(country_sdg) && sdg %in% colnames(country_pos) && sdg %in% colnames(country_neg)) {
        sdg_vals <- country_sdg[[sdg]]; years_sdg <- country_sdg$Year
        valid <- !is.na(sdg_vals)
        if (sum(valid) >= 2) {
          m <- lm(sdg_vals[valid] ~ years_sdg[valid]); coef_value <- coef(m)[2]
          p_value <- coef(summary(m))[2, 4]
        } else { coef_value <- NA; p_value <- NA }

        pos_vals <- country_pos[[sdg]]; years_pos <- country_pos$Year
        validp <- !is.na(pos_vals)
        if (sum(validp) >= 2) {
          m_pos <- lm(pos_vals[validp] ~ years_pos[validp]); coef_pos <- coef(m_pos)[2]
          p_pos <- coef(summary(m_pos))[2, 4]
        } else { coef_pos <- NA; p_pos <- NA }

        neg_vals <- country_neg[[sdg]]; years_neg <- country_neg$Year
        validn <- !is.na(neg_vals)
        if (sum(validn) >= 2) {
          m_neg <- lm(neg_vals[validn] ~ years_neg[validn]); coef_neg <- coef(m_neg)[2]
          p_neg <- coef(summary(m_neg))[2, 4]
        } else { coef_neg <- NA; p_neg <- NA }

        if (mode == "improve") {
          IF1 <- ifelse(!is.na(coef_value) && !is.na(p_value) && coef_value > 0 && p_value < 0.05, 1, 0)
        } else {
          IF1 <- ifelse(is.na(coef_value) || is.na(p_value) || !(coef_value < 0 && p_value < 0.05), 1, 0)
        }
        IF2 <- ifelse(is.na(coef_pos) || is.na(p_pos) || !(coef_pos < 0 && p_pos < 0.05), 1, 0)
        IF3 <- ifelse(is.na(coef_neg) || is.na(p_neg) || !(coef_neg > 0 && p_neg < 0.05), 1, 0)
        IF <- ifelse(IF1 == 1 && IF2 == 1 && IF3 == 1, 1, 0)

        out <- rbind(out, data.frame(Country = country, SDG = sdg, coef = coef_value, P = p_value,
                                     coef1 = coef_pos, P1 = p_pos, IF1 = IF1, IF2 = IF2, IF3 = IF3, IF = IF))
      } else {
        out <- rbind(out, data.frame(Country = country, SDG = sdg, coef = NA, P = NA,
                                     coef1 = NA, P1 = NA, IF1 = NA, IF2 = NA, IF3 = NA, IF = NA))
      }
    }
  }
  out
}

# Calculate and combine country proportions by stage.
stage_proportions <- function(stage1, stage2, stage3, stage7) {
  stages <- list(Stage1=stage1, Stage2=stage2, Stage3=stage3, Stage7=stage7)
  summaries <- lapply(names(stages), function(name) {
    data <- stages[[name]] %>%
      group_by(Country) %>%
      mutate(N = sum(!is.na(SDG) & nzchar(trimws(SDG))),
             N1 = sum(IF == 1 & !is.na(SDG) & nzchar(trimws(SDG)), na.rm = TRUE),
             prop = if_else(N > 0L, N1 / N, NA_real_)) %>%
      summarise(prop=first(prop), .groups="drop")
    names(data)[2] <- name
    data
  })
  reduce(summaries, full_join, by="Country") %>% arrange(Country)
}

# Estimate trend directions.
fit_trends <- function(sdg_data, pos_data, neg_data, sdg_columns) {
  result_df <- data.frame(country = character(), SDG = character(),
                          coef1 = numeric(), P1 = numeric(), IF1 = integer(),
                          coef2 = numeric(), P2 = numeric(), IF2 = integer(),
                          coef3 = numeric(), P3 = numeric(), IF3 = integer(),
                          stringsAsFactors = FALSE)

  regress_and_flag <- function(data, years_min, years_max) {
    data_filtered <- data %>% filter(Year >= years_min & Year <= years_max) %>% drop_na()
    if (nrow(data_filtered) < 2) return(c(NA, NA, NA))
    if (var(data_filtered$value, na.rm = TRUE) == 0) return(c(0, NA, 0))
    lm_result <- lm(value ~ Year, data = data_filtered)
    coef_value <- coef(lm_result)[2]
    p_value <- summary(lm_result)$coefficients[2, 4]
    flag <- ifelse(p_value <= 0.05, ifelse(coef_value > 0, 1, ifelse(coef_value < 0, -1, 0)), 0)
    c(coef_value, p_value, flag)
  }

  for (country in unique(sdg_data$Country)) {
    for (sdg in sdg_columns) {
      if (sdg %in% colnames(sdg_data)) {
        sdg_values <- sdg_data %>% filter(Country == country) %>% select(Year, all_of(sdg)) %>% rename(value = all_of(sdg))
        res1 <- regress_and_flag(sdg_values, min(cfg$stage_years), max(cfg$stage_years))
      } else res1 <- c(NA, NA, NA)
      if (sdg %in% colnames(pos_data)) {
        pos_values <- pos_data %>% filter(Country == country) %>% select(Year, all_of(sdg)) %>% rename(value = all_of(sdg))
        res2 <- regress_and_flag(pos_values, min(cfg$conn_years), max(cfg$conn_years))
      } else res2 <- c(NA, NA, NA)
      if (sdg %in% colnames(neg_data)) {
        neg_values <- neg_data %>% filter(Country == country) %>% select(Year, all_of(sdg)) %>% rename(value = all_of(sdg))
        res3 <- regress_and_flag(neg_values, min(cfg$conn_years), max(cfg$conn_years))
      } else res3 <- c(NA, NA, NA)

      result_df <- result_df %>% add_row(
        country = country, SDG = sdg,
        coef1 = res1[1], P1 = res1[2], IF1 = res1[3],
        coef2 = res2[1], P2 = res2[2], IF2 = res2[3],
        coef3 = res3[1], P3 = res3[2], IF3 = res3[3])
    }
  }
  result_df
}

# Assign 27 trend categories.
assign_trend_stage <- function(result_df) {
  result_df$stage <- 9 * (match(result_df$IF1, c(1, 0, -1)) - 1) +
                    3 * (match(result_df$IF2, c(1, 0, -1)) - 1) +
                    match(result_df$IF3, c(-1, 0, 1))
  result_df
}

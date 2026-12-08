
library(tidyverse)
library(grid)
library(showtext)
library(sysfonts)

## ============================================================
## 1. Directories
## ============================================================

data_dir <- "/Users/Yuki/Dropbox/isodata/sanriku/07"

input_file <- file.path(
  data_dir,
  "SMap_trend_check",
  "relative_coverage_timeseries.csv"
)

if (!file.exists(input_file)) {
  candidates <- list.files(
    file.path(data_dir, "SMap_trend_check"),
    pattern = "^relative_coverage_timeseries\\.csv$",
    recursive = TRUE,
    full.names = TRUE
  )
  
  if (length(candidates) == 0) {
    stop("relative_coverage_timeseries.csv が見つかりません。")
  }
  
  input_file <- candidates[which.max(file.info(candidates)$mtime)]
}

OUT <- file.path(
  data_dir,
  "Smap_Hashimoto",
  paste0("run_", format(Sys.time(), "%Y%m%d_%H%M%S"))
)

dir.create(OUT, recursive = TRUE, showWarnings = FALSE)

message("Input: ", input_file)
message("Output: ", OUT)


## ============================================================
## 2. Parameters
## ============================================================

PLOTS <- c(
  paste0("MJ", 1:5),
  paste0("AG", 1:5),
  paste0("OR", 1:5),
  paste0("KG", 1:5),
  paste0("AK", 1:3)
)

YEARS <- 2002:2026
N_SPECIES <- 5

THETA <- c(
  0, .1, .5, 1, 1.5, 2,
  2.5, 3, 4, 6, 8
)

LAMBDA <- c(
  0, .0001, .001, .01,
  .1, .5, 1, 2
)

PERIOD_LEVELS <- c("Pre", "Middle", "Post")

VALUE_TYPE <- "relative_coverage"

period_of <- function(y) {
  case_when(
    y >= 2002 & y <= 2010 ~ "Pre",
    y >= 2011 & y <= 2017 ~ "Middle",
    y >= 2018 & y <= 2026 ~ "Post",
    TRUE ~ NA_character_
  )
}


## ============================================================
## 3. Japanese fonts
## ============================================================

font_candidates <- c(
  "/System/Library/Fonts/ヒラギノ角ゴシック W3.ttc",
  "/System/Library/Fonts/ヒラギノ角ゴシック W4.ttc",
  "/System/Library/Fonts/ヒラギノ角ゴシック W5.ttc",
  "/System/Library/Fonts/Supplemental/Arial Unicode.ttf"
)

font_candidates <- font_candidates[
  file.exists(font_candidates)
]

if (length(font_candidates) == 0) {
  stop("日本語フォントが見つかりません。")
}

sysfonts::font_add(
  family = "jp",
  regular = font_candidates[1]
)

showtext::showtext_auto(TRUE)


## ============================================================
## 4. Output functions
## ============================================================

save_csv <- function(x, filename) {
  readr::write_excel_csv(
    x,
    file.path(OUT, filename),
    na = ""
  )
}

save_pdf <- function(plots, filename, width, height) {
  
  grDevices::pdf(
    file.path(OUT, filename),
    width = width,
    height = height,
    onefile = TRUE,
    useDingbats = FALSE
  )
  
  tryCatch(
    {
      for (i in seq_along(plots)) {
        message(
          "Writing ", filename,
          ": ", i, "/", length(plots)
        )
        print(plots[[i]])
      }
    },
    finally = {
      grDevices::dev.off()
    }
  )
}

plot_theme <- theme_bw(
  base_size = 10,
  base_family = "jp"
) +
  theme(
    panel.grid.minor = element_blank(),
    strip.text = element_text(size = 8),
    legend.position = "bottom"
  )

period_colors <- c(
  Pre = "#2876B9",
  Middle = "#999999",
  Post = "#D55E00"
)


## ============================================================
## 5. Read relative coverage data
## ============================================================

dat <- readr::read_csv(
  input_file,
  locale = readr::locale(encoding = "UTF-8"),
  show_col_types = FALSE
)

required_columns <- c(
  "shore", "plot", "period",
  "year", "species", "relative_coverage"
)

if (!all(required_columns %in% names(dat))) {
  stop(
    "Required columns are missing: ",
    paste(
      setdiff(required_columns, names(dat)),
      collapse = ", "
    )
  )
}

dat <- dat %>%
  mutate(
    shore = as.character(shore),
    plot = as.character(plot),
    year = as.integer(year),
    species = trimws(as.character(species)),
    relative_coverage = as.numeric(relative_coverage),
    period = period_of(year),
    value = relative_coverage
  ) %>%
  filter(
    plot %in% PLOTS,
    year %in% YEARS
  ) %>%
  arrange(plot, year, species)

if (nrow(dat) == 0) {
  stop("No observations found.")
}

if (anyNA(dat[c("plot", "year", "species")])) {
  stop("Missing plot/year/species identifiers.")
}

if (anyDuplicated(dat[c("plot", "year", "species")])) {
  stop("Duplicated plot/year/species records.")
}

if (any(dat$value < 0, na.rm = TRUE)) {
  stop("Negative relative coverage detected.")
}

if (any(is.infinite(dat$value))) {
  stop("Infinite relative coverage detected.")
}

message("Available years:")
print(sort(unique(dat$year)))

if (!any(dat$period == "Middle")) {
  warning(
    "2011–2017年のデータがありません。",
    "Middleの係数は推定しません。"
  )
}

save_csv(dat, "species_timeseries.csv")


## ============================================================
## 6. Data availability
## ============================================================

data_availability <- expand_grid(
  plot = PLOTS,
  year = YEARS
) %>%
  left_join(
    dat %>%
      group_by(plot, year) %>%
      summarise(
        n_species = n_distinct(species),
        n_valid = sum(is.finite(value)),
        .groups = "drop"
      ),
    by = c("plot", "year")
  ) %>%
  mutate(
    n_species = replace_na(n_species, 0L),
    n_valid = replace_na(n_valid, 0L),
    period = period_of(year),
    status = case_when(
      n_species == 0 ~ "no_data",
      n_valid < N_SPECIES ~ "incomplete",
      TRUE ~ "available"
    )
  )

save_csv(
  data_availability,
  "data_availability.csv"
)


## ============================================================
## 7. Select five species per plot
## ============================================================

top5 <- dat %>%
  filter(period %in% c("Pre", "Post")) %>%
  group_by(plot, species) %>%
  summarise(
    mean_value = if (all(is.na(value))) {
      NA_real_
    } else {
      mean(value, na.rm = TRUE)
    },
    .groups = "drop"
  ) %>%
  filter(is.finite(mean_value)) %>%
  group_by(plot) %>%
  arrange(
    desc(mean_value),
    species,
    .by_group = TRUE
  ) %>%
  slice_head(n = N_SPECIES) %>%
  mutate(rank = row_number()) %>%
  ungroup()

species_check <- tibble(plot = PLOTS) %>%
  left_join(
    top5 %>% count(plot, name = "n_species"),
    by = "plot"
  ) %>%
  mutate(
    n_species = replace_na(n_species, 0L)
  )

save_csv(top5, "top5_species.csv")
save_csv(species_check, "species_check.csv")

if (any(species_check$n_species != N_SPECIES)) {
  print(
    species_check %>%
      filter(n_species != N_SPECIES)
  )
  
  stop("Some plots do not have five species.")
}

dat <- expand_grid(
  plot = PLOTS,
  year = YEARS
) %>%
  left_join(
    top5 %>%
      select(plot, species, rank),
    by = "plot",
    relationship = "many-to-many"
  ) %>%
  left_join(
    dat %>%
      select(plot, year, species, value),
    by = c("plot", "year", "species")
  ) %>%
  mutate(
    shore = substr(plot, 1, 2),
    period = period_of(year)
  ) %>%
  arrange(plot, year, rank)

save_csv(
  dat,
  "top5_species_timeseries.csv"
)


## ============================================================
## 8. Weighted ridge S-map
## ============================================================

smap_fit <- function(X, y, xq, theta, lambda) {
  
  X <- as.matrix(X)
  xq <- as.numeric(xq)
  
  if (
    nrow(X) < 4 ||
    anyNA(X) ||
    anyNA(y) ||
    anyNA(xq)
  ) {
    return(NULL)
  }
  
  d <- sqrt(
    rowSums(
      sweep(X, 2, xq, "-")^2
    )
  )
  
  md <- mean(d)
  
  w <- if (theta == 0 || md < 1e-12) {
    rep(1, length(d))
  } else {
    exp(-theta * d / md)
  }
  
  if (
    !all(is.finite(w)) ||
    sum(w) < 1e-12
  ) {
    return(NULL)
  }
  
  w <- w / mean(w)
  
  Z <- cbind(1, X)
  
  penalty <- diag(
    c(0, rep(lambda, ncol(X)))
  )
  
  A <- crossprod(Z, Z * w) + penalty
  b <- crossprod(Z, y * w)
  
  beta <- tryCatch(
    as.numeric(solve(A, b)),
    error = function(e) NULL
  )
  
  if (
    is.null(beta) ||
    any(!is.finite(beta))
  ) {
    return(NULL)
  }
  
  list(
    beta = beta,
    prediction = sum(c(1, xq) * beta)
  )
}


## ============================================================
## 9. Standardization
## ============================================================

standardize_train <- function(X, Xq, y) {
  
  X <- as.matrix(X)
  Xq <- as.matrix(Xq)
  
  mu <- colMeans(X)
  sdv <- apply(X, 2, sd)
  
  sdv[
    !is.finite(sdv) | sdv < 1e-10
  ] <- 1
  
  ym <- mean(y)
  ys <- sd(y)
  
  if (!is.finite(ys) || ys < 1e-10) {
    ys <- 1
  }
  
  list(
    X = sweep(
      sweep(X, 2, mu, "-"),
      2, sdv, "/"
    ),
    Xq = sweep(
      sweep(Xq, 2, mu, "-"),
      2, sdv, "/"
    ),
    y = (y - ym) / ys,
    mu = mu,
    sdv = sdv,
    ym = ym,
    ys = ys
  )
}


## ============================================================
## 10. LOOCV
## ============================================================

cv_one <- function(X, y, theta, lambda) {
  
  pred <- rep(NA_real_, length(y))
  
  for (k in seq_along(y)) {
    
    train <- setdiff(seq_along(y), k)
    
    st <- standardize_train(
      X[train, , drop = FALSE],
      X[k, , drop = FALSE],
      y[train]
    )
    
    fit <- smap_fit(
      st$X,
      st$y,
      st$Xq[1, ],
      theta,
      lambda
    )
    
    if (!is.null(fit)) {
      pred[k] <- fit$prediction * st$ys + st$ym
    }
  }
  
  if (anyNA(pred)) {
    return(Inf)
  }
  
  sqrt(mean((y - pred)^2))
}


## ============================================================
## 11. Main S-map analysis
## ============================================================

all_coeff <- list()
all_params <- list()
all_cv <- list()
all_diagnostics <- list()

for (pl in PLOTS) {
  
  message("Processing: ", pl)
  
  spp <- top5 %>%
    filter(plot == pl) %>%
    arrange(rank) %>%
    pull(species)
  
  if (length(spp) != N_SPECIES) {
    warning("Skipping plot: ", pl)
    next
  }
  
  wide <- dat %>%
    filter(
      plot == pl,
      species %in% spp
    ) %>%
    select(year, species, value) %>%
    pivot_wider(
      names_from = species,
      values_from = value
    ) %>%
    arrange(year)
  
  Xall <- as.matrix(
    wide[, spp, drop = FALSE]
  )
  
  years <- wide$year
  
  idx <- which(diff(years) == 1)
  
  X <- Xall[idx, , drop = FALSE]
  Y <- Xall[idx + 1, , drop = FALSE]
  
  transition_years <- years[idx]
  
  valid <- complete.cases(X) &
    complete.cases(Y)
  
  X <- X[valid, , drop = FALSE]
  Y <- Y[valid, , drop = FALSE]
  
  transition_years <- transition_years[valid]
  
  design <- cbind(
    rep(1, nrow(X)),
    X
  )
  
  matrix_rank <- if (nrow(X) > 0) {
    qr(design)$rank
  } else {
    NA_integer_
  }
  
  diagnostic_row <- tibble(
    plot = pl,
    n_transitions = nrow(X),
    n_species = length(spp),
    n_parameters = ncol(design),
    matrix_rank = matrix_rank,
    n_pre_transitions = sum(
      period_of(transition_years) == "Pre"
    ),
    n_middle_transitions = sum(
      period_of(transition_years) == "Middle"
    ),
    n_post_transitions = sum(
      period_of(transition_years) == "Post"
    ),
    first_year = if (nrow(X) > 0) {
      min(transition_years)
    } else {
      NA_integer_
    },
    last_year = if (nrow(X) > 0) {
      max(transition_years)
    } else {
      NA_integer_
    }
  )
  
  all_diagnostics[[length(all_diagnostics) + 1L]] <- diagnostic_row
  
  if (nrow(X) < 8) {
    warning("Insufficient transitions: ", pl)
    next
  }
  
  for (j in seq_along(spp)) {
    
    target <- spp[j]
    y <- Y[, j]
    
    cv_grid <- expand_grid(
      theta = THETA,
      lambda = LAMBDA
    )
    
    cv_grid$rmse <- map2_dbl(
      cv_grid$theta,
      cv_grid$lambda,
      ~cv_one(X, y, .x, .y)
    )
    
    cv_grid <- cv_grid %>%
      mutate(
        plot = pl,
        target = target,
        .before = 1
      )
    
    all_cv[[length(all_cv) + 1L]] <- cv_grid
    
    best <- cv_grid %>%
      filter(is.finite(rmse)) %>%
      arrange(rmse, lambda, theta) %>%
      slice_head(n = 1)
    
    if (nrow(best) == 0) {
      warning(
        "No valid parameter combination: ",
        pl, " / ", target
      )
      next
    }
    
    all_params[[length(all_params) + 1L]] <- best
    
    st <- standardize_train(X, X, y)
    
    valid_query <- which(
      complete.cases(Xall)
    )
    
    Xquery <- Xall[
      valid_query, ,
      drop = FALSE
    ]
    
    query_years <- years[valid_query]
    
    Xquery_std <- sweep(
      sweep(Xquery, 2, st$mu, "-"),
      2, st$sdv, "/"
    )
    
    for (k in seq_len(nrow(Xquery_std))) {
      
      fit <- smap_fit(
        st$X,
        st$y,
        Xquery_std[k, ],
        best$theta,
        best$lambda
      )
      
      if (is.null(fit)) next
      
      slopes <- fit$beta[-1] *
        st$ys / st$sdv
      
      coef_row <- tibble(
        plot = pl,
        shore = substr(pl, 1, 2),
        year = query_years[k],
        period = period_of(query_years[k]),
        target = target,
        predictor = spp,
        coefficient = as.numeric(slopes),
        theta = best$theta,
        lambda = best$lambda,
        interaction_type = if_else(
          target == spp,
          "self",
          "cross"
        )
      )
      
      all_coeff[[length(all_coeff) + 1L]] <- coef_row
    }
  }
}

coeff <- bind_rows(all_coeff)
params <- bind_rows(all_params)
cv_results <- bind_rows(all_cv)
diagnostics <- bind_rows(all_diagnostics)

if (nrow(coeff) == 0) {
  stop("No coefficients were estimated.")
}

coeff <- coeff %>%
  mutate(
    period = factor(
      period,
      levels = PERIOD_LEVELS
    )
  )

save_csv(coeff, "coefficients_yearly.csv")
save_csv(params, "selected_parameters.csv")
save_csv(cv_results, "theta_lambda_cv.csv")
save_csv(diagnostics, "diagnostics.csv")


## ============================================================
## 12. Annual coefficient time series
## ============================================================

timeseries_plots <- list()

for (pl in PLOTS) {
  
  d <- coeff %>%
    filter(plot == pl)
  
  if (nrow(d) == 0) next
  
  d <- d %>%
    group_by(target, predictor) %>%
    complete(year = YEARS) %>%
    ungroup()
  
  g <- ggplot(
    d,
    aes(x = year, y = coefficient)
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dotted",
      color = "grey55"
    ) +
    geom_vline(
      xintercept = c(2010.5, 2017.5),
      linetype = "dashed",
      color = "grey70"
    ) +
    geom_line(
      linewidth = .45,
      na.rm = TRUE
    ) +
    geom_point(
      size = .9,
      na.rm = TRUE
    ) +
    facet_grid(
      target ~ predictor,
      scales = "free_y"
    ) +
    scale_x_continuous(
      breaks = seq(2002, 2026, 4),
      limits = c(2002, 2026)
    ) +
    labs(
      title = paste(
        "S-map interaction coefficients:", pl
      ),
      subtitle = paste(
        "Rows: recipients | Columns: predictors |",
        VALUE_TYPE
      ),
      x = "Year",
      y = "S-map coefficient"
    ) +
    plot_theme +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )
  
  timeseries_plots[[pl]] <- g
}

save_pdf(
  timeseries_plots,
  "interaction_timeseries.pdf",
  width = 16,
  height = 12
)


## ============================================================
## 13. Period mean coefficients
## ============================================================

period_summary <- coeff %>%
  group_by(
    plot, shore, period,
    target, predictor, interaction_type
  ) %>%
  summarise(
    n_years = n(),
    mean_coefficient = mean(coefficient),
    sd_coefficient = if (n() > 1) {
      sd(coefficient)
    } else {
      NA_real_
    },
    median_coefficient = median(coefficient),
    positive_fraction = mean(coefficient > 0),
    .groups = "drop"
  )

save_csv(
  period_summary,
  "period_mean_coefficients.csv"
)

period_comparison <- period_summary %>%
  select(
    plot, shore, target, predictor,
    interaction_type, period,
    mean_coefficient
  ) %>%
  pivot_wider(
    names_from = period,
    values_from = mean_coefficient,
    names_expand = TRUE
  ) %>%
  mutate(
    Middle_minus_Pre = Middle - Pre,
    Post_minus_Middle = Post - Middle,
    Post_minus_Pre = Post - Pre
  )

save_csv(
  period_comparison,
  "period_comparison.csv"
)


## ============================================================
## 14. Period mean plots
## ============================================================

period_mean_plots <- list()

for (pl in PLOTS) {
  
  d <- period_summary %>%
    filter(plot == pl)
  
  if (nrow(d) == 0) next
  
  d <- d %>%
    group_by(target, predictor) %>%
    complete(
      period = factor(
        PERIOD_LEVELS,
        levels = PERIOD_LEVELS
      )
    ) %>%
    ungroup()
  
  g <- ggplot(
    d,
    aes(
      x = period,
      y = mean_coefficient,
      group = 1
    )
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dotted"
    ) +
    geom_line(
      color = "grey50",
      na.rm = TRUE
    ) +
    geom_point(
      aes(color = period),
      size = 2,
      na.rm = TRUE
    ) +
    scale_color_manual(
      values = period_colors
    ) +
    scale_x_discrete(drop = FALSE) +
    facet_grid(
      target ~ predictor,
      scales = "free_y"
    ) +
    labs(
      title = paste(
        "Period mean coefficients:", pl
      ),
      x = "Period",
      y = "Mean S-map coefficient"
    ) +
    plot_theme +
    theme(legend.position = "none")
  
  period_mean_plots[[pl]] <- g
}

save_pdf(
  period_mean_plots,
  "interaction_period_means.pdf",
  width = 16,
  height = 12
)


## ============================================================
## 15. Period boxplots
## ============================================================

period_boxplots <- list()

for (pl in PLOTS) {
  
  d <- coeff %>%
    filter(plot == pl)
  
  if (nrow(d) == 0) next
  
  g <- ggplot(
    d,
    aes(x = period, y = coefficient)
  ) +
    geom_hline(
      yintercept = 0,
      linetype = "dotted",
      color = "grey55"
    ) +
    geom_boxplot(
      aes(fill = period),
      width = .6,
      outlier.shape = NA,
      alpha = .4
    ) +
    geom_jitter(
      width = .12,
      height = 0,
      size = .9,
      alpha = .6
    ) +
    stat_summary(
      fun = mean,
      geom = "point",
      shape = 18,
      size = 2.5
    ) +
    scale_fill_manual(
      values = period_colors
    ) +
    scale_x_discrete(drop = FALSE) +
    facet_grid(
      target ~ predictor,
      scales = "free_y"
    ) +
    labs(
      title = paste(
        "Period comparison:", pl
      ),
      subtitle = "Diamond = period mean",
      x = "Period",
      y = "S-map coefficient"
    ) +
    plot_theme +
    theme(legend.position = "none")
  
  period_boxplots[[pl]] <- g
}

save_pdf(
  period_boxplots,
  "interaction_period_boxplots.pdf",
  width = 16,
  height = 12
)


## ============================================================
## 16. Interaction network settings
## ============================================================

NETWORK_MIN_ABS <- 0

NETWORK_POS_COLOR <- "#D55E00"
NETWORK_NEG_COLOR <- "#0072B2"

NETWORK_CURVATURE <- .18

NETWORK_N_POINTS <- 40

EXPECTED_EDGES <- N_SPECIES * (N_SPECIES - 1)

network_colors <- c(
  Positive = NETWORK_POS_COLOR,
  Negative = NETWORK_NEG_COLOR
)

# Fixed species positions across years.

network_nodes <- top5 %>%
  arrange(plot, rank) %>%
  group_by(plot) %>%
  mutate(
    angle = pi / 2 -
      2 * pi * (rank - 1) / N_SPECIES,
    x = cos(angle),
    y = sin(angle)
  ) %>%
  ungroup() %>%
  select(
    plot, species, rank, x, y
  )

# Exclude self-effects.

network_coeff <- coeff %>%
  filter(
    target != predictor,
    is.finite(coefficient)
  ) %>%
  mutate(
    strength = abs(coefficient),
    sign = case_when(
      coefficient > 0 ~ "Positive",
      coefficient < 0 ~ "Negative",
      TRUE ~ "Zero"
    )
  )

# Common width scale across years within a plot.

network_scale <- network_coeff %>%
  group_by(plot) %>%
  summarise(
    max_strength = max(strength),
    .groups = "drop"
  )

network_edges <- network_coeff %>%
  filter(strength > NETWORK_MIN_ABS) %>%
  left_join(
    network_nodes %>%
      transmute(
        plot,
        predictor = species,
        x_from = x,
        y_from = y
      ),
    by = c("plot", "predictor")
  ) %>%
  left_join(
    network_nodes %>%
      transmute(
        plot,
        target = species,
        x_to = x,
        y_to = y
      ),
    by = c("plot", "target")
  ) %>%
  left_join(
    network_scale,
    by = "plot"
  ) %>%
  mutate(
    width_scaled = if_else(
      max_strength > 0,
      .25 + 2.75 * strength / max_strength,
      0
    ),
    edge_id = row_number()
  )

if (anyNA(
  network_edges[
    c("x_from", "y_from", "x_to", "y_to")
  ]
)) {
  stop("Missing network node coordinates.")
}

save_csv(
  network_nodes,
  "interaction_network_nodes.csv"
)

save_csv(
  network_edges,
  "interaction_network_edges.csv"
)


## ============================================================
## 17. Network availability
## ============================================================

network_availability <- expand_grid(
  plot = PLOTS,
  year = YEARS
) %>%
  left_join(
    network_coeff %>%
      count(
        plot,
        year,
        name = "n_estimated"
      ),
    by = c("plot", "year")
  ) %>%
  mutate(
    n_estimated = replace_na(
      n_estimated, 0L
    ),
    period = period_of(year),
    status = case_when(
      n_estimated == 0 ~ "No estimate",
      n_estimated < EXPECTED_EDGES ~ "Incomplete",
      n_estimated == EXPECTED_EDGES ~ "Complete",
      TRUE ~ "Unexpected"
    )
  )

save_csv(
  network_availability,
  "interaction_network_availability.csv"
)


## ============================================================
## 18. Calculate Bezier curve coordinates
##
## No geom_curve()
## Draw curves using geom_path()
##
## Opposite directions follow different curves.
## Shorten edges to keep arrowheads visible.
## ============================================================

make_edge_paths <- function(
    edges,
    node_gap = .12,
    curvature = NETWORK_CURVATURE,
    n_points = NETWORK_N_POINTS
) {
  
  if (nrow(edges) == 0) {
    
    return(
      tibble(
        plot = character(),
        year = integer(),
        edge_id = integer(),
        sign = character(),
        width_scaled = numeric(),
        step = integer(),
        x = numeric(),
        y = numeric()
      )
    )
  }
  
  path_list <- vector(
    "list",
    nrow(edges)
  )
  
  for (i in seq_len(nrow(edges))) {
    
    e <- edges[i, ]
    
    dx <- e$x_to - e$x_from
    dy <- e$y_to - e$y_from
    
    distance <- sqrt(dx^2 + dy^2)
    
    if (
      !is.finite(distance) ||
      distance < 1e-12
    ) {
      next
    }
    
    ux <- dx / distance
    uy <- dy / distance
    
    # Perpendicular direction.
    
    px <- -uy
    py <- ux
    
    # Quadratic Bezier control point.
    
    cx <- (e$x_from + e$x_to) / 2 +
      curvature * distance * px
    
    cy <- (e$y_from + e$y_to) / 2 +
      curvature * distance * py
    
    # Sample the full curve.
    
    tt <- seq(
      0, 1,
      length.out = 201
    )
    
    xx <- (1 - tt)^2 * e$x_from +
      2 * (1 - tt) * tt * cx +
      tt^2 * e$x_to
    
    yy <- (1 - tt)^2 * e$y_from +
      2 * (1 - tt) * tt * cy +
      tt^2 * e$y_to
    
    # Distance from source and target.
    
    dist_from <- sqrt(
      (xx - e$x_from)^2 +
        (yy - e$y_from)^2
    )
    
    dist_to <- sqrt(
      (xx - e$x_to)^2 +
        (yy - e$y_to)^2
    )
    
    keep <- which(
      dist_from >= node_gap &
        dist_to >= node_gap
    )
    
    if (length(keep) < 2) {
      next
    }
    
    # Resample the shortened curve.
    
    tt_new <- seq(
      min(tt[keep]),
      max(tt[keep]),
      length.out = n_points
    )
    
    x_new <- (1 - tt_new)^2 * e$x_from +
      2 * (1 - tt_new) * tt_new * cx +
      tt_new^2 * e$x_to
    
    y_new <- (1 - tt_new)^2 * e$y_from +
      2 * (1 - tt_new) * tt_new * cy +
      tt_new^2 * e$y_to
    
    path_row <- tibble(
      plot = e$plot,
      year = as.integer(e$year),
      edge_id = as.integer(e$edge_id),
      sign = e$sign,
      width_scaled = e$width_scaled,
      step = seq_len(n_points),
      x = x_new,
      y = y_new
    )
    
    path_list[[i]] <- path_row
  }
  
  result <- bind_rows(path_list)
  
  if (nrow(result) == 0) {
    return(
      tibble(
        plot = character(),
        year = integer(),
        edge_id = integer(),
        sign = character(),
        width_scaled = numeric(),
        step = integer(),
        x = numeric(),
        y = numeric()
      )
    )
  }
  
  result %>%
    arrange(edge_id, step)
}

# Separate coordinates for annual and
# multi-panel temporal network figures.

network_paths_annual <- make_edge_paths(
  network_edges,
  node_gap = .12
)

network_paths_temporal <- make_edge_paths(
  network_edges,
  node_gap = .16
)

save_csv(
  network_paths_annual,
  "interaction_network_paths.csv"
)


## ============================================================
## 19. Annual interaction networks
## ============================================================

plot_network <- function(pl, yr) {
  
  nodes <- network_nodes %>%
    filter(plot == pl)
  
  paths <- network_paths_annual %>%
    filter(
      plot == pl,
      year == yr
    )
  
  availability <- network_availability %>%
    filter(
      plot == pl,
      year == yr
    )
  
  n_estimated <- availability$n_estimated
  status <- availability$status
  
  g <- ggplot() +
    coord_equal(
      xlim = c(-1.8, 1.8),
      ylim = c(-1.55, 1.55),
      clip = "off"
    ) +
    labs(
      title = paste(
        "Interaction network:", pl, yr
      ),
      subtitle = paste(
        period_of(yr),
        "|",
        n_estimated,
        "/",
        EXPECTED_EDGES,
        "coefficients estimated |",
        status
      ),
      color = "Coefficient sign"
    ) +
    theme_void(
      base_family = "jp"
    ) +
    theme(
      legend.position = "bottom",
      plot.title = element_text(
        size = 14,
        face = "bold"
      ),
      plot.subtitle = element_text(
        size = 10
      ),
      plot.margin = margin(
        15, 25, 15, 25
      )
    )
  
  # No estimated coefficients.
  
  if (n_estimated == 0) {
    
    return(
      g +
        annotate(
          "text",
          x = 0,
          y = 0,
          label = "No estimate",
          family = "jp",
          size = 5
        )
    )
  }
  
  # Draw edges only when present.
  
  if (nrow(paths) > 0) {
    
    g <- g +
      geom_path(
        data = paths,
        aes(
          x = x,
          y = y,
          group = edge_id,
          color = sign,
          linewidth = width_scaled
        ),
        arrow = grid::arrow(
          length = grid::unit(.16, "cm"),
          type = "closed",
          ends = "last"
        ),
        lineend = "round",
        alpha = .8
      ) +
      scale_color_manual(
        values = network_colors,
        limits = c("Positive", "Negative"),
        drop = FALSE
      ) +
      scale_linewidth_identity()
  }
  
  g +
    geom_point(
      data = nodes,
      aes(x = x, y = y),
      shape = 21,
      fill = "white",
      color = "black",
      size = 4,
      stroke = .7
    ) +
    geom_text(
      data = nodes,
      aes(
        x = x * 1.27,
        y = y * 1.27,
        label = species
      ),
      family = "jp",
      size = 4
    )
}

annual_network_plots <- list()

for (pl in PLOTS) {
  
  for (yr in YEARS) {
    
    key <- paste(pl, yr, sep = "_")
    
    annual_network_plots[[key]] <- plot_network(pl, yr)
  }
}

save_pdf(
  annual_network_plots,
  "interaction_network_annual.pdf",
  width = 9,
  height = 8
)


## ============================================================
## 20. Temporal interaction networks
##
## One plot per page
## 25 annual panels
##
## No geom_curve()
## No constant-length aesthetics
## ============================================================

plot_network_temporal <- function(pl) {
  
  nodes <- network_nodes %>%
    filter(plot == pl)
  
  availability <- network_availability %>%
    filter(plot == pl)
  
  valid_years <- availability %>%
    filter(n_estimated > 0) %>%
    pull(year)
  
  # Construct node-year data explicitly.
  
  if (length(valid_years) > 0) {
    
    nodes_year <- expand_grid(
      year = valid_years,
      species = nodes$species
    ) %>%
      left_join(
        nodes,
        by = "species"
      ) %>%
      mutate(
        label_x = x * 1.28,
        label_y = y * 1.28
      )
    
  } else {
    
    nodes_year <- tibble(
      year = integer(),
      species = character(),
      plot = character(),
      rank = integer(),
      x = numeric(),
      y = numeric(),
      label_x = numeric(),
      label_y = numeric()
    )
  }
  
  paths <- network_paths_temporal %>%
    filter(plot == pl) %>%
    mutate(
      temporal_width = width_scaled * .65
    )
  
  # Explicit coordinates and labels
  # for every missing year.
  
  missing_years <- availability %>%
    filter(n_estimated == 0) %>%
    transmute(
      year,
      x = 0,
      y = 0,
      label = "No estimate"
    )
  
  incomplete_years <- availability %>%
    filter(
      n_estimated > 0,
      n_estimated < EXPECTED_EDGES
    ) %>%
    transmute(
      year,
      x = 0,
      y = -1.5,
      label = paste0(
        n_estimated,
        "/",
        EXPECTED_EDGES
      )
    )
  
  # Ensure that all 25 years have a panel.
  
  blank_panels <- tibble(
    year = YEARS,
    x = rep(0, length(YEARS)),
    y = rep(0, length(YEARS))
  )
  
  g <- ggplot() +
    geom_blank(
      data = blank_panels,
      aes(x = x, y = y)
    )
  
  # Draw Bezier paths.
  # Each directed edge has a unique group.
  
  if (nrow(paths) > 0) {
    
    g <- g +
      geom_path(
        data = paths,
        aes(
          x = x,
          y = y,
          group = edge_id,
          color = sign,
          linewidth = temporal_width
        ),
        arrow = grid::arrow(
          length = grid::unit(.10, "cm"),
          type = "closed",
          ends = "last"
        ),
        lineend = "round",
        alpha = .8
      ) +
      scale_color_manual(
        values = network_colors,
        limits = c("Positive", "Negative"),
        drop = FALSE
      ) +
      scale_linewidth_identity()
  }
  
  # Draw nodes only for estimated years.
  
  if (nrow(nodes_year) > 0) {
    
    g <- g +
      geom_point(
        data = nodes_year,
        aes(x = x, y = y),
        shape = 21,
        fill = "white",
        color = "black",
        size = 2.5,
        stroke = .4
      ) +
      geom_text(
        data = nodes_year,
        aes(
          x = label_x,
          y = label_y,
          label = species
        ),
        family = "jp",
        size = 2.6
      )
  }
  
  # Missing-year labels.
  
  if (nrow(missing_years) > 0) {
    
    g <- g +
      geom_text(
        data = missing_years,
        aes(
          x = x,
          y = y,
          label = label
        ),
        family = "jp",
        color = "grey50",
        size = 3
      )
  }
  
  # Incomplete-network labels.
  
  if (nrow(incomplete_years) > 0) {
    
    g <- g +
      geom_text(
        data = incomplete_years,
        aes(
          x = x,
          y = y,
          label = label
        ),
        family = "jp",
        color = "grey50",
        size = 2.5
      )
  }
  
  g +
    facet_wrap(
      ~ year,
      ncol = 5
    ) +
    coord_equal(
      xlim = c(-1.8, 1.8),
      ylim = c(-1.6, 1.6)
    ) +
    labs(
      title = paste(
        "Temporal interaction networks:", pl
      ),
      subtitle = paste(
        "Pre: 2002–2010 |",
        "Middle: 2011–2017 |",
        "Post: 2018–2026"
      ),
      color = "Coefficient sign"
    ) +
    theme_void(
      base_family = "jp"
    ) +
    theme(
      legend.position = "bottom",
      strip.text = element_text(
        size = 12,
        face = "bold"
      ),
      strip.background = element_rect(
        fill = "grey90",
        color = NA
      ),
      panel.border = element_rect(
        color = "grey80",
        fill = NA,
        linewidth = .3
      ),
      panel.spacing = grid::unit(
        .5, "cm"
      ),
      plot.title = element_text(
        size = 18,
        face = "bold"
      ),
      plot.subtitle = element_text(
        size = 12
      ),
      plot.margin = margin(
        15, 15, 15, 15
      )
    )
}

temporal_network_plots <- list()

for (pl in PLOTS) {
  
  temporal_network_plots[[pl]] <- plot_network_temporal(pl)
}

save_pdf(
  temporal_network_plots,
  "interaction_network_temporal.pdf",
  width = 20,
  height = 18
)


## ============================================================
## 21. Network metrics
##
## Calculated only when all 20 cross-species
## coefficients are available.
## ============================================================

network_summary <- network_coeff %>%
  group_by(plot, year) %>%
  summarise(
    n_estimated = n(),
    n_positive = sum(coefficient > 0),
    n_negative = sum(coefficient < 0),
    n_zero = sum(coefficient == 0),
    mean_abs_coefficient = mean(
      abs(coefficient)
    ),
    sum_abs_coefficient = sum(
      abs(coefficient)
    ),
    .groups = "drop"
  ) %>%
  right_join(
    expand_grid(
      plot = PLOTS,
      year = YEARS
    ),
    by = c("plot", "year")
  ) %>%
  mutate(
    n_estimated = replace_na(
      n_estimated, 0L
    ),
    
    complete_network =
      n_estimated == EXPECTED_EDGES,
    
    n_positive = if_else(
      complete_network,
      n_positive,
      NA_integer_
    ),
    
    n_negative = if_else(
      complete_network,
      n_negative,
      NA_integer_
    ),
    
    n_zero = if_else(
      complete_network,
      n_zero,
      NA_integer_
    ),
    
    mean_abs_coefficient = if_else(
      complete_network,
      mean_abs_coefficient,
      NA_real_
    ),
    
    sum_abs_coefficient = if_else(
      complete_network,
      sum_abs_coefficient,
      NA_real_
    ),
    
    shore = substr(plot, 1, 2),
    
    period = factor(
      period_of(year),
      levels = PERIOD_LEVELS
    )
  ) %>%
  arrange(plot, year)

save_csv(
  network_summary,
  "interaction_network_metrics.csv"
)


## ============================================================
## 22. Temporal changes in network metrics
## ============================================================

network_metrics_plots <- list()

for (pl in PLOTS) {
  
  d <- network_summary %>%
    filter(plot == pl) %>%
    select(
      year,
      n_positive,
      n_negative,
      mean_abs_coefficient,
      sum_abs_coefficient
    ) %>%
    pivot_longer(
      cols = -year,
      names_to = "metric",
      values_to = "value"
    ) %>%
    mutate(
      metric = factor(
        metric,
        levels = c(
          "n_positive",
          "n_negative",
          "mean_abs_coefficient",
          "sum_abs_coefficient"
        ),
        labels = c(
          "Number of positive interactions",
          "Number of negative interactions",
          "Mean absolute coefficient",
          "Sum of absolute coefficients"
        )
      )
    )
  
  g <- ggplot(
    d,
    aes(x = year, y = value)
  ) +
    geom_vline(
      xintercept = c(2010.5, 2017.5),
      linetype = "dashed",
      color = "grey65"
    ) +
    geom_line(
      linewidth = .6,
      na.rm = TRUE
    ) +
    geom_point(
      size = 1.5,
      na.rm = TRUE
    ) +
    facet_wrap(
      ~ metric,
      ncol = 1,
      scales = "free_y"
    ) +
    scale_x_continuous(
      breaks = seq(2002, 2026, 2),
      limits = c(2002, 2026)
    ) +
    labs(
      title = paste(
        "Temporal network metrics:", pl
      ),
      x = "Year",
      y = NULL
    ) +
    plot_theme +
    theme(
      axis.text.x = element_text(
        angle = 45,
        hjust = 1
      )
    )
  
  network_metrics_plots[[pl]] <- g
}

save_pdf(
  network_metrics_plots,
  "interaction_network_metrics.pdf",
  width = 12,
  height = 10
)


## ============================================================
## 23. Final checks
## ============================================================

message("Measurement: ", VALUE_TYPE)

message(
  "Number of plots analysed: ",
  n_distinct(coeff$plot)
)

message("Coefficient years:")

print(
  coeff %>%
    distinct(plot, year) %>%
    count(plot, name = "n_years")
)

message("Number of transitions:")

print(
  diagnostics %>%
    select(
      plot,
      n_transitions,
      n_pre_transitions,
      n_middle_transitions,
      n_post_transitions
    )
)

message("Selected theta:")

print(
  params %>%
    count(theta)
)

message("Selected lambda:")

print(
  params %>%
    count(lambda)
)

message("Network availability:")

print(
  network_availability %>%
    count(period, status)
)

message("Completed.")
message("Input: ", input_file)
message("Output directory: ", OUT)



## ============================================================
## 24. Temporal interaction networks: Pre and Post only
##
## One plot per page
## Upper row: 2002–2010
## Lower row: 2018–2026
## ============================================================

PRE_POST_YEARS <- c(
  2002:2010,
  2018:2026
)

plot_network_prepost <- function(pl) {
  
  ## ----------------------------------------------------------
  ## Node coordinates
  ## ----------------------------------------------------------
  
  nodes <- network_nodes %>%
    filter(plot == pl)
  
  availability <- network_availability %>%
    filter(
      plot == pl,
      year %in% PRE_POST_YEARS
    )
  
  valid_years <- availability %>%
    filter(n_estimated > 0) %>%
    pull(year)
  
  nodes_year <- expand_grid(
    year = valid_years,
    species = nodes$species
  ) %>%
    left_join(
      nodes,
      by = "species"
    ) %>%
    mutate(
      label_x = x * 1.28,
      label_y = y * 1.28
    )
  
  ## ----------------------------------------------------------
  ## Edge coordinates
  ## ----------------------------------------------------------
  
  paths <- network_paths_temporal %>%
    filter(
      plot == pl,
      year %in% PRE_POST_YEARS
    ) %>%
    mutate(
      temporal_width = width_scaled * .65
    ) %>%
    arrange(edge_id, step)
  
  ## ----------------------------------------------------------
  ## Panel settings
  ## ----------------------------------------------------------
  
  panels <- tibble(
    year = PRE_POST_YEARS,
    x = 0,
    y = 0
  )
  
  incomplete_years <- availability %>%
    filter(
      n_estimated > 0,
      n_estimated < EXPECTED_EDGES
    ) %>%
    transmute(
      year,
      x = 0,
      y = -1.5,
      label = paste0(
        n_estimated,
        "/",
        EXPECTED_EDGES
      )
    )
  
  ## ----------------------------------------------------------
  ## Base plot
  ## ----------------------------------------------------------
  
  g <- ggplot() +
    geom_blank(
      data = panels,
      aes(x = x, y = y)
    )
  
  ## ----------------------------------------------------------
  ## Draw directed edges
  ## ----------------------------------------------------------
  
  if (nrow(paths) > 0) {
    
    g <- g +
      geom_path(
        data = paths,
        aes(
          x = x,
          y = y,
          group = edge_id,
          color = sign,
          linewidth = temporal_width
        ),
        arrow = grid::arrow(
          length = grid::unit(.12, "cm"),
          type = "closed",
          ends = "last"
        ),
        lineend = "round",
        alpha = .8
      ) +
      scale_color_manual(
        values = network_colors,
        limits = c("Positive", "Negative"),
        drop = FALSE
      ) +
      scale_linewidth_identity()
  }
  
  ## ----------------------------------------------------------
  ## Draw species nodes and labels
  ## ----------------------------------------------------------
  
  if (nrow(nodes_year) > 0) {
    
    g <- g +
      geom_point(
        data = nodes_year,
        aes(x = x, y = y),
        shape = 21,
        fill = "white",
        color = "black",
        size = 2.5,
        stroke = .4
      ) +
      geom_text(
        data = nodes_year,
        aes(
          x = label_x,
          y = label_y,
          label = species
        ),
        family = "jp",
        size = 2.8
      )
  }
  
  ## ----------------------------------------------------------
  ## Incomplete networks
  ## ----------------------------------------------------------
  
  if (nrow(incomplete_years) > 0) {
    
    g <- g +
      geom_text(
        data = incomplete_years,
        aes(
          x = x,
          y = y,
          label = label
        ),
        family = "jp",
        color = "grey50",
        size = 2.5
      )
  }
  
  ## ----------------------------------------------------------
  ## Arrange 18 annual networks
  ## ----------------------------------------------------------
  
  g +
    facet_wrap(
      ~ year,
      ncol = 9,
      nrow = 2
    ) +
    coord_equal(
      xlim = c(-1.8, 1.8),
      ylim = c(-1.6, 1.6)
    ) +
    labs(
      title = paste(
        "Temporal interaction networks:", pl
      ),
      subtitle = paste(
        "Upper: Pre (2002–2010)",
        "| Lower: Post (2018–2026)"
      ),
      color = "Coefficient sign"
    ) +
    theme_void(
      base_family = "jp"
    ) +
    theme(
      legend.position = "bottom",
      
      strip.text = element_text(
        size = 13,
        face = "bold"
      ),
      
      strip.background = element_rect(
        fill = "grey90",
        color = NA
      ),
      
      panel.border = element_rect(
        color = "grey80",
        fill = NA,
        linewidth = .3
      ),
      
      panel.spacing.x = grid::unit(
        .3, "cm"
      ),
      
      panel.spacing.y = grid::unit(
        .8, "cm"
      ),
      
      plot.title = element_text(
        size = 20,
        face = "bold"
      ),
      
      plot.subtitle = element_text(
        size = 14
      ),
      
      legend.text = element_text(
        size = 12
      ),
      
      legend.title = element_text(
        size = 12
      ),
      
      plot.margin = margin(
        15, 15, 15, 15
      )
    )
}


## ============================================================
## 25. Export Pre/Post temporal networks
## ============================================================

prepost_network_plots <- list()

for (pl in PLOTS) {
  
  prepost_network_plots[[pl]] <- plot_network_prepost(pl)
}

save_pdf(
  prepost_network_plots,
  "interaction_network_temporal_PrePost.pdf",
  width = 36,
  height = 9
)

message(
  "Completed: ",
  file.path(
    OUT,
    "interaction_network_temporal_PrePost.pdf"
  )
)
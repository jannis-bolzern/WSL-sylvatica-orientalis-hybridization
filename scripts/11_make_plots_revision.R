#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# 11_make_plots_revision.R
#
# Purpose:
#   Build figures for REVISED manuscript
#
# Dependencies:
#   requires processed outputs from 08_build_datasets.R and 09_calculate_productivity.R
#
# Outputs:
#   Figures in .png and .pdf format
# ------------------------------------------------------------------------------

suppressPackageStartupMessages({
  library(data.table)
  library(stringr)
  library(ggplot2)
  library(terra)
  library(ggh4x)
  library(ggpubr)
  library(patchwork)
  library(readr)
  library(readxl)
  library(dplyr)
  library(forcats)
  library(scales)
  library(tidyr)
  library(forcats)
})


res_path <- "C:/Users/stefanin/Dropbox/WSL_PhD/Projects/Hybridization2/output/analysis/revision"
dir.create("C:/Users/stefanin/Dropbox/WSL_PhD/Projects/Hybridization2/manuscript/Revision_EvoA/Figures_manuscript_revision")
fig_path <- "C:/Users/stefanin/Dropbox/WSL_PhD/Projects/Hybridization2/manuscript/Revision_EvoA/Figures_manuscript_revision"


## for Evolutionary applications: 
# figure legends double-spaced on a separate sheet = CAPTION / LEGEND TEXT BELOW THE FIGUREM SUBMITTED SEPARATELY IN THE MANUSCRIPT FILE
# final size of lettering on figures at least 1.5 mm 
# capital letters to label figure parts
# save in PDF format
# resolution at least 300 dpi

######## plotting settings ###############

prop_ori_palette <- c(
  "0.1" = "#CE93D8", 
  "0.25" = "#8E24AA",  
  "0.4" = "#311B92"   
)

## order colol by cost
config_palette <- c(
  "Dispersed" = "#d7191c",
  "Multiple clusters" = "#E69F00",
  "Transects" = "#abd9e9",
  "Single cluster" = "#2c7bb6", 
  "No introduction" = "grey"
)

# 1 point = 0.3528 mm
# 1.5 mm = 4.25 pt minimum
# Use >= 8 pt in final figure to be safe after reduction


theme_fig <- theme_bw(base_size = 10) +
  theme(
    axis.title = element_text(size = 12),
    axis.text  = element_text(size = 8),
    axis.line = element_line(linewidth = 0.3, colour = "black"),
    axis.ticks = element_line(linewidth = 0.3),
    axis.ticks.length = unit(1.5, "mm"),
    
    strip.text = element_text(size = 13),
    strip.background = element_blank(),
    
    legend.title = element_text(size = 11),
    legend.text  = element_text(size =10),
    legend.key = element_blank(),
    
    plot.title = element_text(size = 12, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    
    panel.grid = element_blank(),
    panel.background = element_blank()
    
  )

######## FIGURE 1       (questionnaires plots) ##########

path <- "C:/Users/stefanin/Dropbox/WSL_PhD/Projects/Hybridization2/questionnaires"
file <- file.path(path, "Questionnaire_pag1_summary.xlsx")
dat <- read_excel(file, sheet = 1)

dat <- dat %>%
  mutate(
    respondent_group = str_to_title(respondent_group),
    answer_label = factor(
      answer_label,
      levels = c("does_not_apply", "partially_applies", "assumed", "applies", "missing_or_invalid", "unknown"),
      labels = c("Does not apply", "Partially applies", "Assumed", "Applies", "Missing", "Unknown")
    )
  )


dat_plot <- dat %>%
  filter(answer_label != "Missing")%>%
  mutate(
    respondent_group = factor(respondent_group, levels = c("Forester", "Researcher")),
    answer_label = factor(
      answer_label,
      levels = c("Does not apply", "Partially applies", "Assumed", "Applies", "Unknown")
    )
  )


############ FISHER TEST ON FORESTERS/RESEARCHERS ANSWERS 
library(dplyr)
library(tidyr)
library(purrr)
library(broom)

dat_test <- dat_plot %>%
  mutate(
    response_binary = case_when(
      answer_label %in% c("Applies", "Partially applies") ~ "Positive",
      answer_label %in% c("Does not apply") ~ "Negative",
      TRUE ~ NA_character_
    )
  ) %>%
  filter(!is.na(response_binary)) %>%
  group_by(
    question_type,
    question_group,
    question,
    species,
    respondent_group,
    response_binary
  ) %>%
  summarise(
    n = sum(n),
    .groups = "drop"
  )


# complete combinations to avoid uncomplete data
dat_test_complete <- dat_test %>%
  group_by(
    question_type,
    question_group,
    question,
    species,
    respondent_group
  ) %>%
  complete(
    response_binary = c("Positive", "Negative"),
    fill = list(n = 0)
  ) %>%
  ungroup()

## filter valid tests
results_fisher <- dat_test_complete %>%
  pivot_wider(
    names_from = response_binary,
    values_from = n,
    values_fill = 0
  ) %>%
  group_by(
    question_type,
    question_group,
    question,
    species
  ) %>%
  filter(n_distinct(respondent_group) == 2) %>%
  group_modify(~{
    
    tab <- .x %>%
      arrange(respondent_group) %>%
      select(Positive, Negative) %>%
      as.matrix()
    
    # skip empty tables
    if (sum(tab) == 0) {
      return(tibble(
        p_value = NA_real_,
        odds_ratio = NA_real_
      ))
    }
    
    test <- fisher.test(tab)
    
    tibble(
      p_value = test$p.value,
      odds_ratio = unname(test$estimate)
    )
  }) %>%
  ungroup() %>%
  mutate(
    p_adjust = p.adjust(p_value, method = "BH")
  ) %>%
  arrange(p_adjust)


ggplot(results_fisher,
       aes(
         x = log2(odds_ratio),
         y = fct_reorder(question, log2(odds_ratio)),
         color = p_adjust < 0.05
       )) +
  geom_point(size = 3) +
  geom_vline(xintercept = 0,
             linetype = "dashed") +
  facet_grid(question_type ~ species)+
  labs(
    x = "Log2 odds ratio\n(Foresters more positive →)",
    y = NULL
  ) +
  theme_bw()

######### SPLIT RESEARCHERS AND FORESTERS

dat_div <- dat_plot %>%
  mutate(
    answer_side = case_when(
      answer_label %in% c("Does not apply") ~ -1,
      answer_label %in% c("Assumed", "Partially applies","Applies", "Unknown") ~ 1
    ),
    prop_div = proportion * answer_side,
    group_question = paste(respondent_group, question, sep = " — ")
  )


dat_div <- dat_div %>%
  mutate(
    respondent_short = recode(
      respondent_group,
      "Forester" = "F",
      "Researcher" = "R"
    ),
    question = str_wrap(question, width = 45),
    group_question = respondent_short
  )


## set order based on Applies % of researchers
question_order_existing <- dat_div %>%
  filter(
    str_detect(question_type, "existing introductions"),
    respondent_group == "Researcher",
    answer_label == "Applies"
  ) %>%
  group_by(species, question_group, question) %>%
  summarise(prop_applies_researcher = sum(proportion, na.rm = TRUE), .groups = "drop")

# join back the order
dat_div_existing <- dat_div %>%
  filter(str_detect(question_type, "existing introductions")) %>%
  left_join(
    question_order_existing,
    by = c("species", "question_group", "question")
  ) %>%
  mutate(
    prop_applies_researcher = replace_na(prop_applies_researcher, 0),
    question_ord = fct_reorder(
      question,
      prop_applies_researcher,
      .fun = mean,
      .desc = TRUE
    )
  )


p_existing <- ggplot(
  dat_div_existing %>% filter(answer_label != "Unknown"),
  aes(
    x = prop_div,
    y = fct_rev(fct_inorder(group_question)),
    fill = answer_label
  )
) +
  geom_col(width = 0.75, color = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  facet_nested(
    question_group + question_ord ~ species,
    scales = "free_y",
    space = "free_y",
    switch = "y"
  ) +
  scale_x_continuous(
    labels = function(x) scales::percent(abs(x)),
    limits = c(-1, 1)
  ) +
  scale_fill_manual(
    values = c(
      "Applies" = "#009E73",
      "Partially applies" = "#78C679",
      "Assumed" = "#0072B2",
      "Does not apply" = "#CC79A7",
      "Unknown" = "#999999"
    ))+
  labs(
    x = "Percentage of answers",
    y = NULL,
    fill = "Answer category"
  ) +
  theme_bw() +
  theme(
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust = 1),
    strip.text.y = element_text(angle = 90),
    axis.title.y = element_blank(),
    legend.position = "bottom"
  )

p_existing


########## FIGURE 1

library(tidytext)
library(tidyr)

dat_plot <- dat_plot %>%
  mutate(
    answer_side = case_when(
      answer_label %in% c("Does not apply", "Unknown") ~ -1,
      answer_label %in% c("Assumed", "Partially applies","Applies") ~ 1
    ),
    prop_div = proportion * answer_side
  )

dat_existing_sum <- dat_plot %>%
  filter(str_detect(question_type, "Assessment of the existing introductions based on presentations and your own experience")) %>%
  group_by(question_type,species,question_group,question_id,question,answer_label
  ) %>%
  summarise(
    n = sum(n, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(question_type, species, question_group, question_id, question) %>%
  mutate(
    proportion = n / sum(n, na.rm = TRUE),
    answer_side = case_when(
      answer_label %in% c("Does not apply","Unknown") ~ -1,
      answer_label %in% c("Assumed", "Partially applies", "Applies") ~ 1
    ),
    prop_div = proportion * answer_side
  ) %>%
  ungroup()


question_order_ref <- dat_existing_sum %>%
  filter(
    species == "Oriental beech from the Greater Caucasus",
    answer_label %in% c("Applies", "Partially applies")
  ) %>%
  group_by(question_type, question_group, question_id, question) %>%
  summarise(
    prop_positive = sum(proportion, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(question_group, desc(prop_positive), question_id)


dat_existing_plot <- dat_existing_sum %>%
  left_join(
    question_order_ref %>%
      select(question_type, question_group, question_id, prop_positive),
    by = c("question_type", "question_group", "question_id")
  ) %>%
  mutate(
    prop_positive = replace_na(prop_positive, 0),
    
    question_ord = reorder_within(
      question,
      prop_positive,
      interaction(question_type, question_group),
      fun = mean,
      .desc = TRUE
    )
  )

## reorder question group
dat_existing_plot$question_group <- factor(
  dat_existing_plot$question_group,
  levels = unique(
    dat_plot$question_group[
      str_detect(dat_plot$question_type, "Assessment of the existing introductions based on presentations and your own experience")
    ]
  )
)

facilitator_groups <- c(
  "Climate change extremes",
  "Use in forestry",
  "Genetic risks and benefits"
)

dat_div_existing2 <- dat_existing_plot %>%
  mutate(
    am_role = if_else(
      question_group %in% facilitator_groups,
      "Facilitate assisted migration",
      "Barriers to assisted migration"
    ),
    am_role = factor(
      am_role,
      levels = c(
        "Facilitate assisted migration",
        "Barriers to assisted migration"
      )
    )
  )


# plot 
p_existing <- ggplot(
  dat_div_existing2,
  aes(
    x = prop_div,
    y = question_ord,
    fill = answer_label
  )
) +
  geom_col(width = 0.75, color = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  facet_nested(
    question_group ~ species,
    scales = "free_y",
    space = "free_y",
    switch = "y", 
    labeller =  labeller(question_group = c("Invasive potential"="Invasive potential          ", 
                                            "Pests and diseases" = "Pests and diseases      ", 
                                            "Legal status" = "Legal status                    "), 
                         species = c("European beech in the Rhine valley" = "European beech\nin the Rhine valley", 
                                     "Oriental beech from the Greater Caucasus" = "Oriental beech\nfrom the Greater Caucasus"))
  ) +
  scale_y_reordered(drop = TRUE)+
  scale_x_continuous(
    labels = function(x) scales::percent(abs(x)),
    limits = c(-1, 1)
  ) +
  scale_fill_manual(
    values = c(
      "Applies" = "#009E73",
      "Partially applies" = "#78C679",
      "Assumed" = "#0072B2",
      "Does not apply" = "#CC79A7",
      "Unknown" = "#999999"
    ),guide = guide_legend(title.position = "top" ))+
  labs(
    x = "Percentage of answers",
    y = NULL,
    fill = "Answer category", 
    #tag = "A"
  ) +
  theme_fig +
  theme(
    ggh4x.facet.nestline = element_line(linewidth = 1),
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust =0),
    strip.text.y = element_text(angle = 90),
    axis.title.y = element_blank(),
    legend.position = "bottom",
    plot.tag = element_text(size = 14,face = "bold"),
    plot.tag.position = c(0.01, 0.99), 
    
  )


p_existing


## split and remove "others"
p_A <- p_existing %+%
  filter(dat_div_existing2,question!= "Other"& am_role == "Facilitate assisted migration") +
  labs(tag= "A")

p_B <- p_existing %+%
  filter(dat_div_existing2, question!= "Other"&am_role == "Barriers to assisted migration") +
  labs(tag= "B")

p_final <- p_A / p_B +
  plot_layout(guides = "collect",heights = c(1, 1), widths = c(1,1)) &
  theme(legend.position = "bottom")

p_final

ggsave(
  filename = file.path(fig_path, "Figure1.png"),
  plot = p_final,
  width = 10.5,
  height = 12,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "Figure1.pdf"),
  plot = p_final,
  width = 10.5,
  height = 12,
  units = "in",
  device = cairo_pdf
)

##### future introductions

## remove missing or invalid

dat_future_sum <- dat_plot %>%
  filter(str_detect(question_type, "Assessment of future introductions" )) %>%
  group_by(question_type,species,question_group,question_id,question,answer_label
  ) %>%
  summarise(
    n = sum(n, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  group_by(question_type, species, question_group, question_id, question) %>%
  mutate(
    proportion = n / sum(n, na.rm = TRUE),
    answer_side = case_when(
      answer_label %in% c("Does not apply","Unknown") ~ -1,
      answer_label %in% c("Assumed", "Partially applies", "Applies") ~ 1
    ),
    prop_div = proportion * answer_side
  ) %>%
  ungroup()


question_order_ref <- dat_future_sum %>%
  filter(
    species == "Oriental beech from the Greater Caucasus",
    answer_label %in% c("Applies", "Partially applies")
  ) %>%
  group_by(question_type, question_group, question_id, question) %>%
  summarise(
    prop_positive = sum(proportion, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  arrange(question_group, desc(prop_positive), question_id)


dat_future_plot <- dat_future_sum %>%
  left_join(
    question_order_ref %>%
      select(question_type, question_group, question_id, prop_positive),
    by = c("question_type", "question_group", "question_id")
  ) %>%
  mutate(
    prop_positive = replace_na(prop_positive, 0),
    
    question_ord = reorder_within(
      question,
      prop_positive,
      interaction(question_type, question_group),
      fun = mean,
      .desc = TRUE
    )
  )

## reorder question group
dat_future_plot$question_group <- factor(
  dat_future_plot$question_group,
  levels = unique(
    dat_plot$question_group[
      str_detect(dat_plot$question_type, "Assessment of future introductions")
    ]
  )
)


## reorder question group
dat_future_plot$question_group <- factor(
  dat_future_plot$question_group,
  levels = unique(
    dat_plot$question_group[
      str_detect(dat_plot$question_type, "Assessment of future introductions")
    ]
  )
)

facilitator_groups <- c(
  "Climate change extremes",
  "Use in forestry",
  "Genetic risks and benefits"
)

dat_future_plot2 <- dat_future_plot %>%
  mutate(
    am_role = if_else(
      question_group %in% facilitator_groups,
      "Facilitate assisted migration",
      "Barriers to assisted migration"
    ),
    am_role = factor(
      am_role,
      levels = c(
        "Facilitate assisted migration",
        "Barriers to assisted migration"
      )
    )
  )



# plot (remove "other")
p_future <- ggplot(
  subset(dat_future_plot2,question!= "Other"),
  aes(
    x = prop_div,
    y = question_ord,
    fill = answer_label
  )
) +
  geom_col(width = 0.75, color = "white", linewidth = 0.2) +
  geom_vline(xintercept = 0, linewidth = 0.3) +
  facet_nested(
    question_group ~ species,
    scales = "free_y",
    space = "free_y",
    switch = "y", 
    labeller = labeller(question_group = c("Invasive potential"="Invasive potential           ", 
                                           "Pests and diseases" = "Pests and diseases       ", 
                                           "Legal status" = "Legal status                     "), 
                        species = c("Reasons to introduce more Oriental beech from the Greater Caucasus" = "Reasons to introduce more Oriental\nbeech from the Greater Caucasus", 
                                    "Reasons to introduce “other Oriental beeches”, which one?" = "Reasons to introduce “other\nOriental beeches” (which one)?"))
  ) +
  scale_y_reordered(drop = TRUE)+
  scale_x_continuous(
    labels = function(x) scales::percent(abs(x)),
    limits = c(-1, 1)
  ) +
  scale_fill_manual(
    values = c(
      "Applies" = "#009E73",
      "Partially applies" = "#78C679",
      "Assumed" = "#0072B2",
      "Does not apply" = "#CC79A7",
      "Unknown" = "#999999"
    )
  )+
  labs(
    x = "Percentage of answers",
    y = NULL,
    fill = "Answer category", 
    tag = "B"
  ) +
  theme_fig +
  theme(
    ggh4x.facet.nestline = element_line(linewidth = 1),
    strip.background = element_blank(),
    strip.placement = "outside",
    strip.text.y.left = element_text(angle = 0, hjust =0),
    strip.text.y = element_text(angle = 90),
    axis.title.y = element_blank(),
    legend.position = "bottom",
    plot.tag = element_text(size = 14,face = "bold"),
    plot.tag.position = c(0.01, 0.99), 
  )


p_future


## split and remove "others"
p_A <- p_future %+%
  filter(dat_future_plot2,question!= "Other"& am_role == "Facilitate assisted migration") +
  labs(tag= "A")

p_B <- p_future %+%
  filter(dat_future_plot2, question!= "Other"&am_role == "Barriers to assisted migration") +
  labs(tag= "B")

p_final <- p_A / p_B +
  plot_layout(guides = "collect",heights = c(1, 1), widths = c(1,1)) &
  theme(legend.position = "bottom")

p_final


ggsave(
  filename = file.path(fig_path, "FigureS1.png"),
  plot = p_final,
  width = 11,
  height = 12,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "FigureS1.pdf"),
  plot = p_final,
  width = 11,
  height = 12,
  units = "in",
  device = cairo_pdf
)

######## FIGURE 2A      (starting scenarios) ##########


cfg_labels <- c(
  "dispersed" = "Dispersed",
  "multi_cluster" = "Multiple clusters",
  "one_cluster" = "Single cluster",
  "transects" = "Transects"
)

prop_labels <- c(
  "0.10" = "10%",
  "0.25" = "25%",
  "0.40" = "40%"
)

## modified script from 04_qc_layourt_overviews.R

suppressPackageStartupMessages({
  library(data.table)
  library(ggplot2)
  library(terra)
  library(cowplot)
})

source('scripts/00_control_panel.R')

INPUT_ROOT <- if (exists('IN') && is.list(IN) && !is.null(IN$files)) IN$files else file.path('input', 'input_files')
QC_ROOT    <- if (exists('OUT') && is.list(OUT) && !is.null(OUT$qc)) OUT$qc else file.path('output', 'qc')

MANIFEST   <- file.path(SCRIPTS$manifests, 'manifest_scenarios.tsv')
GRID_SHP   <- file.path(INPUT_ROOT, 'grid', 'Grid_4x4m_100x100m.shp')
PLOT_DIR   <- file.path(QC_ROOT, 'layout_overviews')

dir.create(PLOT_DIR, showWarnings = FALSE, recursive = TRUE)

if (!file.exists(MANIFEST)) {
  stop('Missing ', MANIFEST, '\nRun the scenario-generation script first (e.g., scripts/02_*).', call. = FALSE)
}
if (!file.exists(GRID_SHP)) {
  # fallback: first .shp found under input/grid
  hits <- list.files(file.path(INPUT_ROOT, 'grid'), pattern = '\\.(shp)$', full.names = TRUE)
  if (length(hits) == 0) stop('Could not find grid shapefile under: ', file.path(INPUT_ROOT, 'grid'), call. = FALSE)
  GRID_SHP <- hits[1]
}

# ---- helpers
coords_from_grid <- function(grid) {
  cent <- terra::centroids(grid)
  xy   <- as.data.frame(terra::crds(cent))
  names(xy) <- c('x', 'y')
  
  # assumes patchID exists and is 1..N^2 in raster order
  patchID <- as.integer(grid$patchID)
  n_patches <- length(patchID)
  N <- as.integer(round(sqrt(n_patches)))
  if (N * N != n_patches) stop('Grid is not square (n_patches=', n_patches, ').', call. = FALSE)
  
  coords <- data.table(patchID = patchID, x = xy$x, y = xy$y)
  coords[, row := ((patchID - 1L) %/% N) + 1L]
  coords[, col := ((patchID - 1L) %%  N) + 1L]
  coords[, y_plot := N - row + 1L]
  coords[, x_plot := col]
  coords[]
}


plot_layout_binary <- function(conf_dt, coords_dt, title = NULL) {
  df <- merge(coords_dt[, .(patchID, x_plot, y_plot)], conf_dt, by = 'patchID', all.x = TRUE)
  df[, patch_value := fifelse(is.na(patch_value), 'S', patch_value)]
  
  ggplot(df, aes(x = x_plot, y = y_plot)) +
    geom_tile(aes(fill = patch_value), color = 'white', linewidth = 0.050) +
    coord_equal(expand = FALSE) +
    scale_x_continuous(expand = c(0, 0)) +
    scale_y_continuous(expand = c(0, 0)) +
    scale_fill_manual(
      values = c(S = '#ffcc00', O = '#482173FF'),
      labels = c(S = "Resident", O = "Introduced")
    ) +
    labs(title = title, x = NULL, y = NULL, fill = NULL) +
    theme_void(base_size = 9) +
    theme(
      legend.position = "none",
      plot.title = element_text(hjust = 0.5, size = 8),
      plot.margin = margin(1, 1, 1, 1, "mm"),
      plot.background = element_rect(fill = "white", color = NA),
      panel.background = element_rect(fill = "white", color = NA)
    )
}

# ---- load inputs 
manifest <- fread(MANIFEST)
need <- c('sim_name', 'cfg_file', 'configuration', 'prop_orientalis', 'n_orientalis')
if (!all(need %in% names(manifest))) {
  stop('manifest_scenarios.tsv missing columns: ', paste(setdiff(need, names(manifest)), collapse = ', '), call. = FALSE)
}

grid   <- terra::vect(GRID_SHP)
coords <- coords_from_grid(grid)
n_patches <- nrow(coords)

manifest[, scenario_key := sub('_r[0-9]+$', '', sim_name)]

groups <- manifest[
  , .(
    cfg_files    = list(cfg_file),
    sims         = list(sim_name),
    configuration = configuration[1],
    prop         = prop_orientalis[1],
    n_orientalis = n_orientalis[1]
  ),
  by = .(scenario_key)
]

# ---- CREATE PANELS 

plot_list <- list()

for (i in seq_len(nrow(groups))) {
  key <- groups$scenario_key[i]
  cfg <- groups$configuration[i]
  p   <- groups$prop[i]
  
  cfg_files <- unlist(groups$cfg_files[i])
  sims      <- unlist(groups$sims[i])
  
  ord <- order(sims)
  cfg_files <- cfg_files[ord]
  sims      <- sims[ord]
  
  plist <- lapply(seq_along(cfg_files), function(j) {
    if (!file.exists(cfg_files[j])) return(NULL)
    dt <- fread(cfg_files[j], showProgress = FALSE)[, .(patchID, patch_value)]
    nO_run <- sum(dt$patch_value == 'O')
    rep_lab <- sprintf('r%02d | %d (%.2f%%)', j, nO_run, 100 * nO_run / n_patches)
    plot_layout_binary(dt, coords, NULL)
  })
  plist <- Filter(Negate(is.null), plist)
  if (length(plist) == 0) next
  
  main_title <- sprintf(
    '%s | requested %.0f%% (%.1f/%d) | used %d/%d = %.2f%%',
    cfg, 100 * p, p * n_patches, n_patches, 
    groups$n_orientalis[i], n_patches,
    100 * groups$n_orientalis[i] / n_patches
  )
  
  panel <- plist[[1]]   # select only first run for plotting
  final <- cowplot::plot_grid(
    cowplot::ggdraw() + cowplot::draw_label(main_title, fontface = 'bold', size = 20),
    panel,
    ncol = 1,
    rel_heights = c(0.18, 1)
  )
  
  plot_list[[key]] <- panel
}

plot_list

configs <- c("dispersed", "multi_cluster", "one_cluster", "transects")
props   <- c(0.10, 0.25, 0.40)

panel_grid <- list()

for (p in props) {
  for (cfg in configs) {
    
    key <- groups$scenario_key[
      groups$configuration == cfg & groups$prop == p
    ][1]
    
    panel_grid[[paste(cfg, p, sep = "_")]] <- plot_list[[key]]
  }
}

layout_grid <- cowplot::plot_grid(
  plotlist = panel_grid,
  ncol = length(configs),
  align = "hv",
  axis = "tblr"
)

col_labels <- cowplot::plot_grid(
  plotlist = lapply(configs, function(cfg) {
    cowplot::ggdraw() +
      cowplot::draw_label(
        cfg_labels[[cfg]],
        size = 13,
        hjust = 0.5,
        vjust = 0.5
      )
  }),
  ncol = length(configs),
  align = "h"
)

row_labels <- cowplot::plot_grid(
  plotlist = lapply(props, function(p) {
    cowplot::ggdraw() +
      cowplot::draw_label(
        prop_labels[[sprintf("%.2f", p)]],
        size = 13,
        angle = 270,
        hjust = 0.5,
        vjust = 0.5
      )
  }),
  ncol = 1,
  align = "v"
)

empty_corner <- cowplot::ggdraw()

final_grid <- cowplot::plot_grid(
  cowplot::plot_grid(
    col_labels, empty_corner,
    ncol = 2, rel_widths = c( 1, 0.08)
  ),
  cowplot::plot_grid(
    layout_grid,row_labels,
    ncol = 2, rel_widths = c(1, 0.08)
  ),
  ncol = 1,  rel_heights = c(0.08, 1)
)

final_grid


######## FIGURE 2b      (selection scheme) #########

library(tidyverse)

selection_strength_map <- list(
  Low = c(40, 60, 120, 180),
  Intermediate = c(20, 30, 80, 120),
  High = c(10, 15, 50, 80)
)

fitness <- function(z, theta, w2) {
  1 - ((z - theta)^2) / w2
}

stages <- c("Seedlings", "Saplings", "Juveniles", "Adults")

genotypes <- tibble(
  genotype = c("Resident", "F1", "Introduced"),
  z = c(-1, 0, 1)
)

theta_df <- tibble(
  theta_name = c("Wint > Wf1 > Wres", 
                 "Wres > Wf1 > Wint", 
                 "Wf1 > Wres = Wint"),
  theta = c(1, -1, 0)
)

plot_data <- expand_grid(
  strength = names(selection_strength_map),
  theta_df,
  genotypes,
  stage = stages
) %>%
  group_by(strength, theta_name) %>%
  mutate(
    stage_id = match(stage, stages),
    w2 = selection_strength_map[[unique(strength)]][stage_id],
    W = fitness(z, theta, w2)
  ) %>%
  ungroup() %>%
  mutate(
    strength = factor(strength, levels = c("Low", "Intermediate", "High")),
    stage = factor(stage, levels = stages),
    theta_name = factor(
      theta_name,
      levels = c("Wint > Wf1 > Wres", "Wres > Wf1 > Wint", "Wf1 > Wres = Wint")
    )
  )


beech_cols <- c(
  "Resident" = "#ffcc00",
  "F1"   = "#25858EFF",
  "Introduced" = "#482173FF"
)

selection <- ggplot(plot_data, aes(stage, W, color = genotype, group = genotype)) +
  geom_line(linewidth = 0.6) +
  geom_point(size = 1.6) +
  facet_grid(
    strength ~ theta_name,
    labeller = labeller(
      strength = c("Low"="Low\nselection", "Intermediate"="Intermediate\nselection", "High"="High\nselection"),
      theta_name = as_labeller(c(
        "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
        "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
        "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
      ), label_parsed)
    )
  ) +
  scale_y_continuous(limits = c(0.5, 1), breaks = seq(0.5, 1, 0.1)) +
  scale_color_manual(values = beech_cols) +
  labs(
    x = "Age class",
    y = "Fitness (W)",
    color = "Genotype"
  ) +
  theme_fig +
  theme(
    axis.text.x = element_text(angle = 35, hjust = 1),
    legend.title = element_text(size = 14),
    legend.text  = element_text(size = 12),
    legend.position = "right"
  )
selection

######## FINAL FIGURE 2  #########

# combine plots
plot2 <- (
  (final_grid + theme(plot.margin = margin(b = 0, l = 20))) /
    (selection + theme( plot.margin = margin(t = 0, r = 45, b = 5, l = 20))) 
) +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "right",

    plot.tag = element_text(size = 14, face = "bold")
  )
plot2


ggsave(
  filename = file.path(fig_path, "Figure2.png"),
  plot = plot2,
  width = 9,
  height = 12,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "Figure2.pdf"),
  plot = plot2,
  width =9,
  height = 12,
  units = "in",
  device = cairo_pdf
)



######## FIGURE S2      (demographic / density-regulation parameterization) ##########

suppressPackageStartupMessages({
  library(data.table)
  library(stringr)
  library(ggplot2)
  library(scales)
  library(patchwork)
})

## ---- paths: point this at the parameterization runs 
param_root <- file.path("manuscript", "supplementary", "parameterization")
runs_root  <- file.path(param_root, "parameterization_runs")

## ---- which slice to summarise 
configuration          <- "dispersed"   # representative config used for calibration
layout_run             <- 1
p_focus                <- 25             # 25% introduction
gen_max                <- 1000
max_internal_replicate <- 50
GEN_MAX_PLOT           <- 200            # x-axis window for the figure

## ---- find demography .txt files for this config + run
run_str     <- sprintf("r%02d", as.integer(layout_run))
demog_files <- list.files(file.path(runs_root, configuration),
                          recursive = TRUE, full.names = TRUE, pattern = "\\.txt$")
path_norm   <- gsub("\\\\", "/", demog_files)
demog_files <- demog_files[
  grepl("/run/[^/]+\\.txt$", path_norm) &
    !grepl("_bygen\\.txt$", path_norm) &
    !grepl("\\.log$", path_norm) &
    grepl(paste0("/", run_str, "/"), path_norm)
]
if (!is.na(p_focus)) {
  demog_files <- demog_files[grepl(sprintf("_p%d_", as.integer(p_focus)),
                                   basename(demog_files))]
}
stopifnot(length(demog_files) > 0)

parse_meta <- function(path) {
  m <- str_match(
    basename(path),
    "^(.+?)_p(\\d+)_r(\\d+)_k(\\d+(?:\\.\\d+)?)_b(\\d+(?:\\.\\d+)?)(?:_|\\.|$)"
  )
  if (any(is.na(m))) stop("Could not parse metadata from: ", basename(path))
  data.table(configuration = m[, 2], ori_proportion = as.integer(m[, 3]),
             layout_run = as.integer(m[, 4]),
             k = as.numeric(m[, 5]), b = as.numeric(m[, 6]))
}

cols_to_read <- c("replicate", "generation", "pop.tot",
                  "off.tot", "a0.tot", "a1.tot", "a2.tot", "a3.tot")

## read + reshape once (one rbindlist; no redundant work inside a loop)
demog_long <- rbindlist(lapply(demog_files, function(f) {
  meta   <- parse_meta(f)
  header <- names(fread(f, nrows = 0))
  dt     <- fread(f, select = intersect(cols_to_read, header))
  if ("off.tot" %in% names(dt) && !"a0.tot" %in% names(dt)) {
    setnames(dt, "off.tot", "a0.tot")            # harmonise offspring column name
  }
  dt <- cbind(dt, meta)
  melt(dt,
       id.vars = c("replicate", "generation", "configuration",
                   "ori_proportion", "layout_run", "k", "b"),
       measure.vars  = patterns("\\.tot$"),
       variable.name = "stage", value.name = "N")
}), use.names = TRUE, fill = TRUE)

demog_long <- demog_long[replicate %between% c(1, max_internal_replicate) &
                           generation <= gen_max]
if (!is.na(p_focus)) demog_long <- demog_long[ori_proportion == as.integer(p_focus)]

## ---- stage labels: match the age classes used in Fig. 1b 
stage_labs <- c("pop.tot" = "Total", "a0.tot" = "Seedlings", "a1.tot" = "Saplings",
                "a2.tot" = "Juveniles", "a3.tot" = "Adults")
demog_long[, stage_label := stage_labs[as.character(stage)]]   # index by name, not factor code

stage_levels <- c("Seedlings", "Saplings", "Juveniles", "Adults")

## Okabe-Ito (colour-blind safe), ordered seedling -> adult; adults = strong blue
stage_pal <- c("Seedlings" = "#E69F00", "Saplings" = "#009E73",
               "Juveniles" = "#56B4E9", "Adults" = "#0072B2")

## ---- median + IQR across replicates (per k, b, stage, generation) 
demog_iqr <- demog_long[
  stage_label %in% stage_levels & generation <= GEN_MAX_PLOT,
  .(med = median(N, na.rm = TRUE),
    q25 = quantile(N, 0.25, na.rm = TRUE),
    q75 = quantile(N, 0.75, na.rm = TRUE)),
  by = .(k, b, stage_label, generation)
]
demog_iqr[, stage_label := factor(stage_label, levels = stage_levels)]

## retained (K, b) combination to outline in both panels
retained <- data.table(k = 30, b = 0.03)

## italic K / b strip labels (matches the math styling used in Figs 2-4)
lab_kb <- label_bquote(rows = italic(b) == .(b), cols = italic(K) == .(k))

TARGET_LO <- 40; TARGET_HI <- 60; TARGET_MID <- 50

## ---- Panel A: all life stages 
pA <- ggplot(demog_iqr, aes(generation, colour = stage_label)) +
  geom_ribbon(aes(ymin = q25, ymax = q75, fill = stage_label),
              alpha = 0.18, linewidth = 0, show.legend = FALSE) +
  geom_line(aes(y = med), linewidth = 0.6) +
  geom_rect(data = retained, inherit.aes = FALSE,
            aes(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf),
            fill = NA, colour = "grey15", linewidth = 0.9) +
  facet_grid(b ~ k, scales = "free_y", labeller = lab_kb) +
  scale_colour_manual(values = stage_pal, drop = FALSE) +
  scale_fill_manual(values = stage_pal, drop = FALSE, guide = "none") +
  scale_x_continuous(limits = c(0, GEN_MAX_PLOT), breaks = c(0, 50, 100, 150, 200),
                     expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(labels = scales::comma) +
  labs(x = "Years", y = "Abundance", colour = "Life stage") +
  guides(colour = guide_legend(override.aes = list(linewidth = 2, alpha = 1))) +
  theme_fig +
  theme(legend.position = "bottom",
        strip.text = element_text(size = 10))

## ---- Panel B: adults only, with target band (40-60) and reference at 50 
adult_iqr  <- demog_iqr[stage_label == "Adults"]
facet_keys <- unique(adult_iqr[, .(k, b)])

pB <- ggplot(adult_iqr, aes(generation)) +
  geom_rect(data = facet_keys, inherit.aes = FALSE,
            aes(xmin = -Inf, xmax = Inf, ymin = TARGET_LO, ymax = TARGET_HI),
            fill = "grey80", alpha = 0.5) +
  geom_hline(yintercept = TARGET_MID, linetype = "dashed",
             linewidth = 0.3, colour = "grey40") +
  geom_ribbon(aes(ymin = q25, ymax = q75),
              fill = stage_pal[["Adults"]], alpha = 0.35, linewidth = 0) +
  geom_line(aes(y = med), colour = stage_pal[["Adults"]], linewidth = 0.8) +
  geom_rect(data = retained, inherit.aes = FALSE,
            aes(xmin = -Inf, xmax = Inf, ymin = -Inf, ymax = Inf),
            fill = NA, colour = "grey15", linewidth = 0.9) +
  facet_grid(b ~ k, scales = "free_y", labeller = lab_kb) +
  scale_x_continuous(limits = c(0, GEN_MAX_PLOT), breaks = c(0, 50, 100, 150, 200),
                     expand = expansion(mult = c(0.01, 0.02))) +
  scale_y_continuous(breaks = scales::pretty_breaks(n = 4), labels = scales::comma,
                     expand = expansion(mult = c(0.02, 0.06))) +
  labs(x = "Years", y = "Adult abundance") +
  theme_fig +
  theme(strip.text = element_text(size = 10))

## ---- combine: A (all stages) over B (adults) 
figS2 <- pA / pB +
  plot_layout(heights = c(2, 1.35), guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "bottom",
        plot.tag = element_text(size = 14, face = "bold"))

figS2

ggsave(file.path(fig_path, "FigureS2.png"), figS2,
       width = 9, height = 11, units = "in", dpi = 600, bg = "white")
ggsave(file.path(fig_path, "FigureS2.pdf"), figS2,
       width = 9, height = 11, units = "in", device = cairo_pdf)


######## FIGURE 3 AND FIGURE S3 (genotype P1 trends) #############

dt <- readRDS(file.path(res_path, "Quanti_data_processed.RDS"))

dt$selection_type <- factor(dt$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))
gc()

# P1 bins
dt[, P1_clean := round(P1, 1)]

# Year bins (20-year intervals)
dt[, year_bin := cut(year,breaks = seq(0, max(year) + 20, by = 20),include.lowest = TRUE)]

# midpoint of bins for axis label
dt[, year_mid := floor(year / 20) * 20 + 10]

# proprotion of individuals in each P1 bin for each replicate
dt_rep <- dt[, .N, 
             by = .(configuration,proportion_orientalis,selection_type,selection_strength,age_class,run,replicate,year_mid,P1_clean)]
dt_rep[, prop := N / sum(N), 
       by = .(configuration,proportion_orientalis,selection_type,selection_strength,age_class,run,replicate, year_mid)]

#median across replicates
dt_med <- dt_rep[, .(
  prop_median = median(prop)
), by = .(configuration, proportion_orientalis,selection_type,selection_strength,age_class,year_mid, P1_clean)]

dt_med$selection_type <- factor(dt_med$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))

# remove NA from neutral 
dt_med[, selection_strength := as.character(selection_strength)]
dt_med[, selection_strength := factor(selection_strength,levels = c("low", "mid", "high", NA))]
dt_med[dt_med$selection_type=="Neutral","selection_strength"] <- " "

## SUPP FIGURE 2
p1_plot_full <- ggplot(
  dt_med[age_class == 3 & configuration != "No introduction"],
  aes(x = year_mid, y = P1_clean, alpha = prop_median, fill = P1_clean)
) +
  geom_tile(width = 20, height = 0.1) +
  scale_fill_gradientn(
    colours = c("#ffcc00", "#25858EFF", "#482173FF"),
    values = scales::rescale(c(-1, 0, 1)),
    limits = c(-1, 1),
    breaks = c(-1, 0, 1),
    labels = c("Resident", "Hybrid", "Introduced"),
    name = "Genotype",
    guide = guide_colorbar(
      title.position = "top",
      barwidth = 8,
      barheight = 0.8
    )
  )+
  scale_alpha_continuous(
    range = c(0.25, 1),
    name = "Proportion of individuals",
    guide = guide_legend(
      override.aes = list(fill = "grey50"),
      title.position = "top" 
      
    )
  )+
  scale_x_continuous(breaks = seq(0, max(dt_med$year_mid), by = 400)) +
  scale_y_continuous(breaks = c(-1, 0, 1))+
  facet_nested(
    proportion_orientalis + configuration ~ selection_type + selection_strength,
    labeller = labeller(
      selection_strength = c(
        "low" = "Low\nselection",
        "mid" = "Intermediate\nselection",
        "high" = "High\nselection"
      ),
      proportion_orientalis = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),
      selection_type = as_labeller(c(
        "Neutral" = "Neutral",
        "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
        "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
        "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
      ), label_parsed)
    )
  )+
  theme_fig +
  theme(
    ggh4x.facet.nestline = element_line(size = 1),
    strip.text = element_text(size = 10),
    strip.background = element_blank(),
    strip.text.y = element_text(angle = 0),
    plot.title = element_text(size = 12, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "bold"),
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    legend.key = element_blank(),
    legend.position = "bottom", 
    legend.spacing.x = unit(8, "mm"),
    legend.box.spacing = unit(4, "mm")
  ) +
  labs(
    x = "Year",
    y = "Median genotype value",
    alpha = "Proportion of individuals"
  ) 
p1_plot_full

ggsave(
  filename = file.path(fig_path, "FigureS3.png"),
  plot = p1_plot_full,
  width = 10.8,
  height = 8.5,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "FigureS3.pdf"),
  plot = p1_plot_full,
  width = 10.8,
  height = 8.5,
  units = "in",
  device = cairo_pdf
)

### MAIN FIGURE 2
sub <-  dt_med[age_class == 3 & configuration != "No introduction" & proportion_orientalis == 0.25 & configuration == "Multiple clusters"]

## place neutral on top
## assign Intermediate to neutral data
sub[, selection_strength := as.character(selection_strength)]
sub[, selection_strength := factor(selection_strength,levels = c("low", "mid", "high", NA))]
sub[sub$selection_type=="Neutral","selection_strength"] <- "mid"


p1_plot_main <- ggplot(sub,
                       aes(x = year_mid, y = P1_clean, alpha = prop_median, fill = P1_clean)
) +
  geom_tile(width = 20, height = 0.1) +
  scale_fill_gradientn(
    colours = c("#ffcc00", "#25858EFF", "#482173FF"),
    values = scales::rescale(c(-1, 0, 1)),
    limits = c(-1, 1),
    breaks = c(-1, 0, 1),
    labels = c("Resident", "Hybrid", "Introduced"),
    name = "Genotype",
    guide = guide_colorbar(
      title.position = "top",
      barwidth = 1,
      barheight = 6
    )
  )+
  scale_alpha_continuous(
    range = c(0.25, 1),
    name = "Proportion of individuals", 
    guide = guide_legend(
      override.aes = list(fill = "grey50"),
      title.position = "top" 
      
    )
  )+
  scale_x_continuous(breaks = seq(0, max(dt_med$year_mid), by = 400)) +
  scale_y_continuous(breaks = c(-1,0, 1))+
  facet_nested(
    selection_strength ~ selection_type,
    labeller = labeller(selection_strength = c(
      "low" = "Low\nselection",
      "mid" = "Intermediate\nselection",
      "high" = "High\nselection"
    ),
    selection_type = as_labeller(c(
      "Neutral" = "Neutral",
      "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
      "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
      "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
    ), label_parsed)
    )
  )+
  #theme_fig +
  theme(
    
    axis.text.x = element_text(hjust = 0.5),
    axis.line = element_line(linewidth = 0.3, colour = "black"),
    axis.ticks = element_line(linewidth = 0.3),
    axis.ticks.length = unit(1.5, "mm"),
    axis.title = element_text(size = 12),
    axis.text  = element_text(size = 10),
    
    strip.text = element_text(size = 11),
    strip.background = element_blank(),
    
    legend.title = element_text(size = 12),
    legend.text  = element_text(size = 10),
    legend.key = element_blank(),
    legend.position = "right",
    
    panel.grid = element_blank(),
    panel.background = element_blank(), 
    
    plot.title = element_text(size = 12, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    
    
  )+
  labs(
    x = "Year",
    y = "Median genotype value",
    alpha = "Proportion of individuals"
  ) 
p1_plot_main


ggsave(
  filename = file.path(fig_path, "Figure3.png"),
  plot = p1_plot_main,
  width = 10,
  height = 6,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "Figure3.pdf"),
  plot = p1_plot_main,
  width = 10,
  height = 6,
  units = "in",
  device = cairo_pdf
)


######## FIGURE S4       (pure and hybrid proportions trends) ##############

### ADDed panel for the early stages of the seedlings

### unify the selection strength labels
dt <- readRDS(file.path(res_path, "Quanti_data_processed.RDS"))

dt$selection_type <- factor(dt$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))
gc()

dt3_prop <- dt[,.( 
  prop_orientalis = mean(P1 > 0.9),
  prop_sylvatica  = mean(P1 < -0.9),
  prop_hybrid     = mean(P1 >= -0.9 & P1 <= 0.9)
),
by = .(configuration, proportion_orientalis, cost, selection_type,selection_strength, year, age_class, run, replicate) ]


dt3_genot_long <- dt3_prop %>%
  tidyr::pivot_longer(
    cols = starts_with("prop_"),
    names_to = c(".value", "Genotype"),
    names_pattern = "(prop)_(.*)"
  )


## check replicates by plotting each replicate = 1 line
dt3_genot_long$replicate2<- paste0(dt3_genot_long$run, "_",dt3_genot_long$replicate)

my_cols1 <- c(
  orientalis = "#482173FF", 
  sylvatica  = "#ffcc00",  
  hybrid     = "#25858EFF" 
)

# remove no introduction (no hybrids)
ggplot(subset(dt3_genot_long, configuration != "No introduction"), 
       aes(x = year,
           y = prop,
           color =factor(Genotype),
           linetype= factor(configuration),
           group = interaction(replicate2, configuration, Genotype))) +
  geom_line() +
  scale_linetype_manual(values = c("solid", "dashed", "dotted", "longdash")) +
  
  scale_colour_manual(values = my_cols1) +
  scale_fill_manual(values = my_cols1) +
  labs(x = "Year", y = "Proportion")+
  facet_nested(proportion_orientalis  ~  selection_type + selection_strength) +
  theme_bw()


# summarize across replicates using quantiles
dt3_prop_quant <- dt3_prop[, .(
  
  q10_ori = quantile(prop_orientalis, 0.1, na.rm = TRUE),
  q50_ori = quantile(prop_orientalis, 0.5, na.rm = TRUE),
  q90_ori = quantile(prop_orientalis, 0.9, na.rm = TRUE),
  
  q10_syl = quantile(prop_sylvatica, 0.1, na.rm = TRUE),
  q50_syl = quantile(prop_sylvatica, 0.5, na.rm = TRUE),
  q90_syl = quantile(prop_sylvatica, 0.9, na.rm = TRUE),
  
  q10_hyb = quantile(prop_hybrid, 0.1, na.rm = TRUE),
  q50_hyb = quantile(prop_hybrid, 0.5, na.rm = TRUE),
  q90_hyb = quantile(prop_hybrid, 0.9, na.rm = TRUE)
  
),
by = .(configuration, proportion_orientalis, cost,selection_type, selection_strength,age_class, year)]


# check replicates variability across years (spread q90-q10)

ggplot(
  dt3_prop_quant %>%
    mutate(spread_hyb = q90_hyb - q10_hyb),
  aes(year, spread_hyb)
) +
  geom_line(aes(group = factor(age_class), color = factor(age_class))) +
  stat_summary(fun = median,geom = "line",linewidth = 0.5 )+
  facet_nested(selection_type+selection_strength~configuration+proportion_orientalis)

ggplot(
  dt3_prop_quant %>%
    mutate(spread_ori = q90_ori - q10_ori),
  aes(year, spread_ori)
) +
  geom_line(aes(group = factor(age_class), color = factor(age_class))) +
  stat_summary(fun = median,geom = "line",linewidth = 0.5 )+
  facet_nested(selection_type+selection_strength~configuration+proportion_orientalis)



dt3_genot_quant_long <- dt3_prop_quant %>%
  tidyr::pivot_longer(
    cols = starts_with("q"),
    names_to = c("quantile", "Genotype"),
    names_pattern = "(q[0-9]+)_(.*)"
  )

# get the ribbons back
dt3_genot_quant_wide <- dt3_genot_quant_long %>%
  tidyr::pivot_wider(
    names_from = quantile,
    values_from = value
  )

my_cols2 <- c(
  ori = "#482173FF", 
  syl  = "#ffcc00",  
  hyb     = "#25858EFF" 
)

############# FIGURE S4

dt3_genot_quant_wide$selection_type <- factor(dt3_genot_quant_wide$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))
dt3_genot_quant_wide$selection_strength <- as.character(dt3_genot_quant_wide$selection_strength)
dt3_genot_quant_wide$selection_strength <- factor(dt3_genot_quant_wide$selection_strength,levels = c("low", "mid", "high", " "))
dt3_genot_quant_wide[dt3_genot_quant_wide$selection_type=="Neutral","selection_strength"] <- " "

genotypes <- ggplot(subset(dt3_genot_quant_wide, age_class ==3& configuration!= "No introduction"),
                    aes(x = year,
                        y = q50,
                        colour = Genotype,
                        fill = Genotype,
                        linetype = factor(configuration),
                        group = interaction(Genotype, configuration))) +
  geom_line(linewidth = 0.7) +
  geom_ribbon(aes(ymin = q10, ymax = q90),alpha = 0.08,colour = NA) +
  scale_linetype_manual(values = c("solid", "dashed", "dotted", "longdash"), name = "Configuration") +
  scale_colour_manual(
    values = my_cols2,
    name = "Genotype",
    labels = c(
      ori = "Introduced",
      hyb = "Hybrid",
      syl = "Resident"
    )
  ) +
  
  scale_fill_manual(
    values = my_cols2,
    name = "Genotype",
    labels = c(
      ori = "Introduced",
      hyb = "Hybrid",
      syl = "Resident"
    )
  ) +
  labs(x = "Year", y = "Proportion") +
  facet_nested(proportion_orientalis ~ selection_type + selection_strength,
               labeller = labeller(
                 selection_strength = c(
                 "low" = "Low\nselection",
                 "mid" = "Intermediate\nselection",
                 "high" = "High\nselection"
               ),proportion_orientalis = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%")),
  )+
  theme_fig+

  theme(
    ggh4x.facet.nestline = element_line(size = 1),
    axis.text.x = element_text(hjust = 0.5),
    axis.line = element_line(linewidth = 0.3, colour = "black"),
    axis.ticks = element_line(linewidth = 0.3),
    axis.ticks.length = unit(1.5, "mm"),
    axis.title = element_text(size = 11),
    axis.text  = element_text(size = 8),
    
    strip.text = element_text(size = 11),
    strip.background = element_blank(),
    
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    legend.key = element_blank(),
    legend.position = "right",
    
    panel.grid = element_blank(),
    panel.background = element_blank(), 
    
    plot.title = element_text(size = 11, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    
    
  )
genotypes


## add the seedlings in the first years
genotypes_seedlings <- ggplot(subset(dt3_genot_quant_wide, age_class ==1& configuration!= "No introduction"& year > 30 &year < 70),
       aes(x = year,
           y = q50,
           colour = Genotype,
           fill = Genotype,
           linetype = factor(configuration),
           group = interaction(Genotype, configuration))) +
  geom_line(linewidth = 0.7) +
  geom_ribbon(aes(ymin = q10, ymax = q90),alpha = 0.08,colour = NA) +
  scale_linetype_manual(values = c("solid", "dashed", "dotted", "longdash"), name = "Configuration") +
  scale_colour_manual(
    values = my_cols2,
    name = "Genotype",
    labels = c(
      ori = "Introduced",
      hyb = "Hybrid",
      syl = "Resident"
    )
  ) +
  
  scale_fill_manual(
    values = my_cols2,
    name = "Genotype",
    labels = c(
      ori = "Introduced",
      hyb = "Hybrid",
      syl = "Resident"
    )
  ) +
  labs(x = "Year", y = "Proportion") +
  facet_nested(proportion_orientalis ~ selection_type + selection_strength,
               labeller = labeller(selection_strength = c(
                 "low" = "Low\nselection",
                 "mid" = "Intermediate\nselection",
                 "high" = "High\nselection"
               ),proportion_orientalis = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%")),
  )+
  theme_fig+
  theme(
    ggh4x.facet.nestline = element_line(size = 1),
    axis.text.x = element_text(hjust = 0.5),
    axis.line = element_line(linewidth = 0.3, colour = "black"),
    axis.ticks = element_line(linewidth = 0.3),
    axis.ticks.length = unit(1.5, "mm"),
    axis.title = element_text(size = 11),
    axis.text  = element_text(size = 8),
    
    strip.text = element_text(size = 11),
    strip.background = element_blank(),
    
    legend.title = element_text(size = 11),
    legend.text  = element_text(size =10),
    legend.key = element_blank(),
    legend.position = "right",
    
    panel.grid = element_blank(),
    panel.background = element_blank(), 
    
    plot.title = element_text(size = 11, hjust = 0.5),
    plot.tag = element_text(size = 14, face = "bold"),
    plot.background = element_rect(fill = "white", colour = NA),
    
    
  )
genotypes_seedlings 

figS4 <- genotypes / genotypes_seedlings +
  plot_layout(guides = "collect") +
  plot_annotation(tag_levels = "A") &
  theme(legend.position = "right",
        plot.tag = element_text(size = 14, face = "bold"))

figS4


ggsave(
  filename = file.path(fig_path, "FigureS4.png"),
  plot = figS4,   
  width = 13,
  height = 10,
  units = "in"
)

ggsave(
  filename = file.path(fig_path, "FigureS4.pdf"),
  plot = figS4,
  width = 13,
  height = 10,
  units = "in",
  device = cairo_pdf
)


######## FIGURE S5       (time to reach 80% NW and 50% hybrids) ##################

## compute the time to threshold but after the initial fluctuation: 
get_time_to_threshold <- function(dt, var, threshold, label, min_year = 0) {
  
  all_reps <- unique(dt[, .(
    configuration, proportion_orientalis,selection_type, selection_strength,replicate2
  )])
  
  # apply filter for transient removal
  dt_sub <- dt[year >= min_year]
  
  t_cross <- dt_sub[get(var) >= threshold,
                    .SD[1],
                    by = .(configuration, proportion_orientalis,selection_type, selection_strength,replicate2)]
  
  t_full <- merge(all_reps, t_cross,
                  by = c("configuration", "proportion_orientalis","selection_type", "selection_strength", "replicate2"),
                  all.x = TRUE)
  
  t_full[, value := year]   # still absolute time
  t_full[, metric := label]
  
  return(t_full[, .(configuration, proportion_orientalis,selection_type, selection_strength,replicate2, value, metric)])
}

# read main dataset with all metrics replicate level
dt <- readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS"))

t_hyb <- get_time_to_threshold(dt, "Hyb_proportion", 0.5, "Time to 50% hybrids",min_year = 75)
t_prod <- get_time_to_threshold(dt, "NW_rel", 0.8, "Time to 80% NW",  min_year = 75)

# combine
dt_final <- rbindlist(list(t_hyb,t_prod))
dt_final[, metric := factor(metric,levels = c("Time to 50% hybrids","Time to 80% NW"))]
dt_final$selection_type <- factor(dt_final$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))
dt_final[, selection_strength := as.character(selection_strength)]
dt_final[, selection_strength := factor(selection_strength,levels = c("low", "mid", "high", NA))]
dt_final[dt_final$selection_type=="Neutral","selection_strength"] <- "mid"

s5_a <- ggplot(subset(dt_final,metric == "Time to 50% hybrids" & configuration!="No introduction" ),
                   aes(x = factor(proportion_orientalis),
                       y = value,
                       fill = configuration,
                       group = interaction(proportion_orientalis, configuration)), 
                   colour = "black") +
  geom_boxplot(outlier.shape = NA,width=0.4,  position = position_dodge(width = 0.6, preserve = "single")) +
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), 
                     method = "kruskal.test",  label = "p.signif", hide.ns = TRUE, label.y=600) +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_color_manual(values = config_palette) +
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%", "0.4" = "40%"))+
  scale_y_continuous( limits = c(0, 700), breaks = seq(0, 700, by = 100),  expand = c(0, 0))+
  facet_nested(
    selection_strength ~ selection_type  ,scales = "free",
    labeller = labeller(
      selection_strength = c(
        "low" = "Low\nselection",
        "mid" = "Intermediate\nselection",
        "high" = "High\nselection"
      ),
      selection_type = as_labeller(c(
        "Neutral" = "Neutral",
        "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
        "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
        "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
      ), label_parsed)
    )
  )+
  
  labs(x = "Introduction Intensity",
       y = "Years") +
  guides() +
  theme_fig+ 
  theme(#panel.grid.major = element_line(color="grey90"),
        panel.grid.major = element_blank())
s5_a


s5_b <-  ggplot(subset(dt_final,metric == "Time to 80% NW" & configuration!="No introduction" ),
                   aes(x = factor(proportion_orientalis),
                       y = value,
                       fill = configuration,
                       group = interaction(proportion_orientalis, configuration)), 
                   colour = "black") +
  geom_boxplot(outlier.shape = NA,width=0.4,  position = position_dodge(width = 0.6, preserve = "single")) +
  
  scale_y_continuous(limits = c(0, 700), breaks = seq(0, 700, by = 100),  expand = c(0, 0))+
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), 
                     method = "kruskal.test",  label = "p.signif", hide.ns = TRUE, label.y=600) +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%", "0.4" = "40%"))+
  scale_color_manual(values = config_palette) +
  facet_nested(
    selection_strength ~ selection_type  ,scales = "free",
    labeller = labeller(
      selection_strength = c(
        "low" = "Low\nselection",
        "mid" = "Intermediate\nselection",
        "high" = "High\nselection"
      ),
      selection_type = as_labeller(c(
        "Neutral" = "Neutral",
        "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
        "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
        "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
      ), label_parsed)
    )
  )+    
  labs(x = "Introduction Intensity",
       y = "Years") +
  guides(color = "none") +
  theme_fig+ 
  theme(#panel.grid.major = element_line(color="grey90"),
    panel.grid.major = element_blank())
s5_b


s5 <- (s5_a / s5_b) +
  plot_layout(guides = "collect", heights = c(1, 1)) +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = 14, face = "bold")
  )
s5


ggsave(
  filename = file.path(fig_path, "FigureS5.png"),
  plot = s5, 
  width =10,
  height = 9,
  units = "in", 
  dpi = 600
)

ggsave(
  filename = file.path(fig_path, "FigureS5.pdf"),
  plot = s5, 
  width =10,
  height = 9,
  units = "in", 
  device = cairo_pdf
)


######## FIGURE 4a       (hybrid proportions trends) ############

dt3 <- readRDS(file.path(res_path, "Quanti_data_processed.RDS"))

dt3_prop <- dt3[,.( 
  prop_orientalis = mean(P1 > 0.9),
  prop_sylvatica  = mean(P1 < -0.9),
  prop_hybrid     = mean(P1 >= -0.9 & P1 <= 0.9)
),
by = .(configuration, proportion_orientalis, cost, selection_type,selection_strength, year, age_class, run, replicate) ]


dt3_genot_long <- dt3_prop %>%
  tidyr::pivot_longer(
    cols = starts_with("prop_"),
    names_to = c(".value", "Genotype"),
    names_pattern = "(prop)_(.*)"
  )

dt3_genot_long$replicate2<- paste0(dt3_genot_long$run, "_",dt3_genot_long$replicate)

# summarize across replicates using quantiles
dt3_prop_quant <- dt3_prop[, .(
  
  q10_ori = quantile(prop_orientalis, 0.1, na.rm = TRUE),
  q50_ori = quantile(prop_orientalis, 0.5, na.rm = TRUE),
  q90_ori = quantile(prop_orientalis, 0.9, na.rm = TRUE),
  
  q10_syl = quantile(prop_sylvatica, 0.1, na.rm = TRUE),
  q50_syl = quantile(prop_sylvatica, 0.5, na.rm = TRUE),
  q90_syl = quantile(prop_sylvatica, 0.9, na.rm = TRUE),
  
  q10_hyb = quantile(prop_hybrid, 0.1, na.rm = TRUE),
  q50_hyb = quantile(prop_hybrid, 0.5, na.rm = TRUE),
  q90_hyb = quantile(prop_hybrid, 0.9, na.rm = TRUE)
  
),
by = .(configuration, proportion_orientalis, cost,selection_type, selection_strength,age_class, year)]


dt3_genot_quant_long <- dt3_prop_quant %>%
  tidyr::pivot_longer(
    cols = starts_with("q"),
    names_to = c("quantile", "Genotype"),
    names_pattern = "(q[0-9]+)_(.*)"
  )

# get the ribbons back
dt3_genot_quant_wide <- dt3_genot_quant_long %>%
  tidyr::pivot_wider(
    names_from = quantile,
    values_from = value
  )

dt3_genot_quant_wide$selection_type <- factor(dt3_genot_quant_wide$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))


############ only orientalis optimum --- removed selection type from facte nested!

## get neutral data to plot under
neutral_data <- dt3_genot_quant_wide %>%
  dplyr::filter(selection_type == "Neutral",age_class == 3 & year < 500 )

non_neutral <- dt3_genot_quant_wide %>%
  dplyr::filter(selection_type != "Neutral",age_class == 3 & year < 500 )

facet_combos <- non_neutral %>%
  dplyr::distinct(selection_type, selection_strength)
neutral_expanded <- merge( neutral_data, facet_combos, by = NULL)

hybprop_trend_main <- ggplot(subset(non_neutral,age_class=="3"& Genotype=="hyb"&selection_type =="Wint > Wf1 > Wres" & configuration != "No introduction"),  
                             aes(year, q50,colour =configuration,fill=configuration,
                                 linewidth = proportion_orientalis,
                                 group  =interaction(configuration, proportion_orientalis) 
                             )) +
  # neutral baseline in all facets
  geom_ribbon(data = subset(neutral_expanded,age_class=="3"& Genotype=="hyb"& selection_type.y =="Wint > Wf1 > Wres" & configuration != "No introduction"), 
              aes(x = year,
                  ymin = q10,
                  ymax = q90, 
                  alpha = proportion_orientalis,
                  group = interaction(selection_strength.y, proportion_orientalis, configuration)),
              inherit.aes = FALSE,
              fill = "grey80",
  ) +
  
  geom_line(size = 1) +
  #geom_vline(xintercept=100, linetype="dashed")+
  
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_fill_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.3,"0.25" = 0.7,"0.4" = 0.9), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity")+
  scale_linewidth_manual(values = c( "0.1" = 0.5,"0.25" = 0.8, "0.4" = 1.20), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity" )+
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  
  facet_nested(
    ~   selection_type + selection_strength,
    labeller = labeller( selection_strength = c("low"="Low\nselection", "mid"="Intermediate \nselection", "high"="High\nselection"),
                         selection_type = as_labeller(c(
                           "Neutral" = "Neutral",
                           "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
                           "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
                           "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
                         ), label_parsed)
    )
  )+
  labs(x = "Year", y = "Hybrid proportions")+
  guides(fill="none", color = "none", linetype = "none")+
  theme_fig+
  theme(panel.spacing.x = unit(4, "pt"))

hybprop_trend_main


######## FIGURE S6a #############

hybprop_trend_supp <- ggplot(subset(non_neutral,Genotype=="hyb"&selection_type%in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint") & configuration != "No introduction"),  
                             aes(year, q50,colour =configuration,fill=configuration,
                                 linewidth = proportion_orientalis,
                                 group  =interaction(configuration, proportion_orientalis),  
                             )) +
  # neutral baseline in all facets
  geom_ribbon(data = subset(neutral_expanded,Genotype=="hyb"&selection_type.y %in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint")& configuration != "No introduction"), 
              aes(x = year,
                  ymin = q10,
                  ymax = q90, 
                  alpha = proportion_orientalis,
                  group = interaction(selection_strength.y, proportion_orientalis, configuration)),
              inherit.aes = FALSE,
              fill = "grey70",
  ) +
  geom_line(size = 1) +
  #geom_vline(xintercept=100, linetype="dashed")+
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_fill_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.3,"0.25" = 0.7,"0.4" = 0.9), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity")+
  scale_linewidth_manual(values = c( "0.1" = 0.5,"0.25" = 0.8, "0.4" = 1.20), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity" )+
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  
  labs(x = "Year", y = "Hybrid proportions")+
  
  facet_nested(
    ~  selection_type+ selection_strength,
    labeller = labeller(selection_strength = c("low"="Low\nselection", "mid"="Intermediate \nselection", "high"="High\nselection"),
                        selection_type = as_labeller(c(
                          "Neutral" = "Neutral",
                          "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
                          "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
                          "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
                        ), label_parsed)
    )
  )+
  
  guides(fill="none", color = "none", linetype = "none")+
  theme_fig+
  theme(ggh4x.facet.nestline = element_line(size = 1),
        panel.spacing.x = unit(4, "pt"))

hybprop_trend_supp


######## FIGURE 4c           (productivity trends) #################

dt <- readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS"))
dt$selection_type <- factor(dt$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))

#### overall NW trends 
ggplot(dt,
       aes(year,  NW,
           group = interaction(configuration, replicate2) ))+  
  geom_line() +
  labs(x = "Year", y = "RSP")+
  facet_nested(proportion_orientalis+ configuration~ selection_type + selection_strength, labeller = labeller(selection_strength = c("low"="Low", "mid"="Intermediate", "high"="High"))) +
  theme_minimal() +
  
  theme(strip.text.y = element_text(angle = 0), 
        legend.position = "bottom", 
  )



# summarize across replicates using quantiles
dt_summary <- dt[, .(
  
  q10_NW = quantile(NW, 0.1, na.rm = TRUE),
  q50_NW = quantile(NW, 0.5, na.rm = TRUE),
  q90_NW = quantile(NW, 0.9, na.rm = TRUE)
  
),
by = .(configuration, proportion_orientalis, year,selection_type, selection_strength)]

# replace NA in No introduction with 0
dt_summary[configuration == "No introduction" & is.na(q50_NW), q50_NW := 0]
dt_summary$selection_type <- factor(dt_summary$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))

############ only oreintal favoured

## needs to be tibble
neutral_data <- dt_summary %>%
  as_tibble() %>%
  filter(selection_type == "Neutral", year < 500)

non_neutral <- dt_summary %>%
  as_tibble() %>%
  filter(selection_type != "Neutral",year < 500)

facet_combos <- non_neutral %>%
  distinct(selection_type, selection_strength)

neutral_expanded <- merge(neutral_data, facet_combos, by = NULL)

NW_trend_main <- ggplot()+
  # neutral baseline in all facets
  geom_ribbon(data = subset(neutral_expanded,selection_type.y =="Wint > Wf1 > Wres" & configuration != "No introduction"), 
              aes(x = year,
                  ymin = q10_NW,
                  ymax = q90_NW,  
                  alpha = proportion_orientalis,
                  group = interaction(selection_strength.y, proportion_orientalis, configuration)),
              inherit.aes = FALSE,
              fill = "grey80",
  ) +
  
  geom_line(data = subset(non_neutral,selection_type =="Wint > Wf1 > Wres" & configuration != "No introduction"),  
            aes(x = year, 
                y = q50_NW,
                colour =configuration,
                linewidth = proportion_orientalis,
                group =interaction(configuration, proportion_orientalis)
            )) +
  
  # median NW for case of No introduction
  geom_line(data = subset(non_neutral,configuration=="No introduction"& year <700),
            aes(x = year,y = q50_NW),
            color = "black",
            linewidth = 1.3) +
  #geom_vline(xintercept=100, linetype="dashed")+
  
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_fill_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.3,"0.25" = 0.7,"0.4" = 0.9), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity")+
  scale_linewidth_manual(values = c( "0.1" = 0.5,"0.25" = 0.8, "0.4" = 1.20), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity" )+
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  
  labs(x = "Year", y = "RSP")+
  facet_nested( ~  selection_strength) +
  guides(fill="none", alpha = "none", linewidth = "none")+
  theme_fig+
  theme(panel.spacing.x = unit(4, "pt"))
NW_trend_main



######## FIGURE S6c #############

NW_trend_supp <- ggplot()+
  # neutral baseline in all facets
  geom_ribbon(data = subset(neutral_expanded,selection_type.y%in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint") & configuration != "No introduction"),  
              aes(x = year,
                  ymin = q10_NW,
                  ymax = q90_NW,  
                  alpha = proportion_orientalis,
                  group = interaction(selection_strength.y, proportion_orientalis, configuration)),
              inherit.aes = FALSE,
              fill = "grey80",
  ) +
  
  geom_line(data = subset(non_neutral,selection_type%in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint") & configuration != "No introduction"),  
            aes(x = year, 
                y = q50_NW,
                colour =configuration,
                linewidth = proportion_orientalis,
                group =interaction(configuration, proportion_orientalis)
            )) +
  #geom_vline(xintercept=100, linetype="dashed")+
  
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_fill_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.3,"0.25" = 0.7,"0.4" = 0.9), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity")+
  scale_linewidth_manual(values = c( "0.1" = 0.5,"0.25" = 0.8, "0.4" = 1.20), labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),name = "Introduction Intensity" )+
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  
  labs(x = "Year", y = "RSP")+
  facet_nested(
    ~  selection_type+ selection_strength,
    labeller = labeller(selection_strength = c(
      "low" = "Low",
      "mid" = "Intermediate",
      "high" = "High"
    ),
    selection_type = as_labeller(c(
      "Neutral" = "Neutral",
      "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
      "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
      "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
    ), label_parsed)
    )
  )+
  
  guides(fill="none", alpha = "none", linewidth = "none")+
  theme_fig+
  theme(panel.spacing.x = unit(4, "pt"))

NW_trend_supp

######## FIGURE 4b and d     (HYBRID PROPORTIONS and NW at t=100) ###############

dt <- readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS"))

## target year 
y = 100

dt_sub <- subset(dt, year == y)

# reshape
dt_long <- melt(dt_sub,
                measure.vars = c("Hyb_proportion", "Hyb_corr_neutral", "NW","NW_corr_neutral"),
                variable.name = "metric",
                value.name = "value")

dt_long$selection_type <- factor(dt_long$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))

# extract the neutral ranges
neutral_ranges <- dt_long[
  selection_type == "Neutral" & metric %in% c("Hyb_proportion", "NW"),
  .(
    ymin = quantile(value,0.1, na.rm = TRUE),
    ymax = quantile(value,0.9, na.rm = TRUE)
  ),
  by = .(metric, proportion_orientalis)
]
neutral_ranges[, x := as.numeric(factor(proportion_orientalis))]
neutral_ranges[, `:=`(xmin = x-0.4,xmax = x+0.4 )]

# subset orientals favoured
hybprop_t100_main <- ggplot(subset(dt_long,metric%in%c("Hyb_proportion")&selection_type=="Wint > Wf1 > Wres"& proportion_orientalis != 0),
                            aes(x = factor(proportion_orientalis),
                                y = value,
                                fill = configuration,
                                group = interaction(proportion_orientalis, configuration)), 
                            color = "black") +
  geom_rect(
    data = subset(neutral_ranges,metric%in%c("Hyb_proportion")),
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, alpha = proportion_orientalis),
    inherit.aes = FALSE,
    fill = "grey70"
  ) +
  geom_boxplot() +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_color_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.5,"0.25" = 0.7,"0.4" = 0.9))+
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%","0.4" = "40%"))+
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), method = "kruskal.test", label = "p.signif", hide.ns = TRUE, label.y = 0.63) +
  facet_nested(metric ~  selection_strength,scales = "free_y") +
  labs(x = "Introduction Intensity", y = "Hybrid proportions") +
  guides(color = "none", alpha = "none") +
  #theme_fig+
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing.x = unit(4, "pt"),
    panel.border = element_rect(fill = NA,linewidth = 1,linetype = "dashed"),
    axis.line = element_blank(),
    
    strip.text = element_text(),
    strip.background = element_rect(fill = "white"),
    legend.key = element_rect(colour = "white"),
    legend.key.spacing.y = unit(0.3, "cm"),
    plot.title = element_text(hjust = 0.5)
  )
hybprop_t100_main


NW_t100_main <-  ggplot(subset(dt_long,metric%in%c("NW")&selection_type=="Wint > Wf1 > Wres"& proportion_orientalis != 0),
                        aes(x = factor(proportion_orientalis),
                            y = value,
                            fill = configuration,
                            
                            group = interaction(proportion_orientalis, configuration)), 
                        colour = "black") +
  geom_rect(
    data = subset(neutral_ranges,metric%in%c("NW")),
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, alpha = proportion_orientalis),
    inherit.aes = FALSE,
    fill = "grey80"
  ) +
  geom_boxplot() +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_color_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.5,"0.25" = 0.7,"0.4" = 0.9))+
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%","0.4" = "40%"))+
  
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), method = "kruskal.test"  ,  label = "p.signif", hide.ns = TRUE, label.y = 63) +
  facet_nested(metric ~  selection_strength,scales = "free_y", labeller=labeller(metric=c("Hyb_proportion"="Hybrid proportions"), 
  )) +
  labs(x = "Introduction Intensity", y = "RSP") +
  guides(color = "none", alpha = "none") +
  #theme_fig+
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing.x = unit(4, "pt"),
    panel.border = element_rect(fill = NA,linewidth = 1,linetype = "dashed"),
    axis.line = element_blank(),
    
    strip.text = element_text(),
    strip.background = element_rect(fill = "white"),
    legend.key = element_rect(colour = "white"),
    legend.key.spacing.y = unit(0.3, "cm"),
    plot.title = element_text(hjust = 0.5)
  )

NW_t100_main

######## FIGURE S6b and d    (HYBRID PROPORTIONS and NW at t=100) ###############

hybprop_t100_supp <- ggplot(subset(dt_long,metric%in%c("Hyb_proportion")&selection_type%in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint") & proportion_orientalis != 0),
                            aes(x = factor(proportion_orientalis),
                                y = value,
                                fill = configuration,
                                
                                group = interaction(proportion_orientalis, configuration)), 
                            colour = "black") +
  geom_rect(
    data = subset(neutral_ranges,metric%in%c("Hyb_proportion")),
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, alpha = proportion_orientalis),
    inherit.aes = FALSE,
    fill = "grey80"
  ) +
  
  geom_boxplot() +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_color_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.5,"0.25" = 0.7,"0.4" = 0.9))+
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%","0.4" = "40%"))+
  
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), method = "kruskal.test",  label = "p.signif", hide.ns = TRUE,label.y = 0.63) +
  facet_nested(metric ~ selection_type + selection_strength,scales = "free_y", 
               labeller=labeller(metric=c("Hyb_proportion"="Hybrid proportions"), 
                                 selection_strength = c("low"="Low", "mid"="Intermediate", "high"="High"),
                                 selection_type = as_labeller(c(
                                   "Neutral" = "Neutral",
                                   "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
                                   "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
                                   "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
                                 ), label_parsed)
               )
  )+
  labs(x = "Introduction Intensity", y = "Hybrid proportions") +
  guides(color = "none", alpha = "none") +
  #theme_fig+
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing.x = unit(4, "pt"),
    panel.border = element_rect(fill = NA,linewidth = 1,linetype = "dashed"),
    axis.line = element_blank(),
    
    strip.text = element_text(),
    strip.background = element_rect(fill = "white"),
    legend.key = element_rect(colour = "white"),
    legend.key.spacing.y = unit(0.3, "cm"),
    plot.title = element_text(hjust = 0.5)
  )

hybprop_t100_supp


NW_t100_supp <- ggplot(subset(dt_long,metric%in%c("NW")&selection_type%in% c("Wres > Wf1 > Wint", "Wf1 > Wres = Wint") & proportion_orientalis != 0),
                       aes(x = factor(proportion_orientalis),
                           y = value,
                           fill = configuration,
                           
                           group = interaction(proportion_orientalis, configuration)), 
                       colour = "black") +
  geom_rect(
    data = subset(neutral_ranges,metric%in%c("NW")),
    aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax, alpha = proportion_orientalis),
    inherit.aes = FALSE,
    fill = "grey80"
  ) +
  
  geom_boxplot() +
  scale_fill_manual(values = config_palette, name = "Configuration") +
  scale_color_manual(values = config_palette) +
  scale_alpha_manual(values = c("0.1" = 0.5,"0.25" = 0.7,"0.4" = 0.9))+
  scale_x_discrete(labels = c("0.1" = "10%","0.25" = "25%","0.4" = "40%"))+
  
  stat_compare_means(aes(group = interaction(configuration, proportion_orientalis)), method = "kruskal.test",  label = "p.signif", hide.ns = TRUE, label.y = 70) +
  facet_nested(metric ~ selection_type + selection_strength,scales = "free_y", 
               labeller=labeller(metric=c("Hyb_proportion"="Hybrid proportions"), 
                                 selection_type = as_labeller(c(
                                   "Neutral" = "Neutral",
                                   "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
                                   "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
                                   "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
                                 ), label_parsed)
               )
  )+
  labs(x = "Introduction Intensity", y = "RSP") +
  guides(color = "none", alpha = "none") +
  #theme_fig+
  theme(
    panel.background = element_rect(fill = "white"),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing.x = unit(4, "pt"),
    panel.border = element_rect(fill = NA,linewidth = 1,linetype = "dashed"),
    axis.line = element_blank(),
    
    strip.text = element_text(),
    strip.background = element_rect(fill = "white"),
    legend.key = element_rect(colour = "white"),
    legend.key.spacing.y = unit(0.3, "cm"),
    plot.title = element_text(hjust = 0.5)
  )

NW_t100_supp


######## FINAL FIGURE 4 ############

fig4_main <- (
  (hybprop_trend_main + theme(plot.margin = margin(b = 0))) /
    (hybprop_t100_main + theme(strip.text.x = element_blank(), strip.text.y = element_blank(),plot.margin = margin(t = 0, b = 5))) /
    (NW_trend_main + theme(strip.text.x = element_blank(),plot.margin = margin(b = 0))) /
    (NW_t100_main + theme(strip.text.x = element_blank(), strip.text.y = element_blank(), plot.margin = margin(t = 0, b = 5)))
) +
  plot_layout(guides = "collect", heights = c(1.3,0.8,1.3,0.8)) +
  plot_annotation(tag_levels = "A") &
  theme(
    legend.position = "right",
    plot.tag = element_text(size = 14, face = "bold")
  )
fig4_main

ggsave(
  filename = file.path(fig_path, "Figure4.png"),
  plot = fig4_main, 
  width =10,
  height = 10,
  units = "in", 
  dpi = 600
)

ggsave(
  filename = file.path(fig_path, "Figure4.pdf"),
  plot = fig4_main, 
  width =10,
  height =10,
  units = "in", 
  device = cairo_pdf
)

######## FIGURE 5  ##########

suppressPackageStartupMessages({
  library(grid)
  library(data.table)
  library(ggplot2)
  library(ggh4x)
  library(patchwork)
  library(scales)
})

# relative to the project root (repo or Dropbox project folder)
res_path <- "output/analysis/revision"                            # Final_dataset_replicate_level.RDS
fig_path <- "manuscript/Revision_EvoA/Figures_manuscript_revision"
dir.create(fig_path, recursive = TRUE, showWarnings = FALSE)

SEL <- "Wint > Wf1 > Wres"         # selection scenario shown in the main figure

config_palette <- c("Dispersed" = "#d7191c", "Multiple clusters" = "#E69F00",
                    "Transects" = "#abd9e9", "Single cluster" = "#2c7bb6")
strength_labs  <- c(low = "Low\nselection", mid = "Intermediate\nselection",
                    high = "High\nselection")

theme_fig <- theme_bw(base_size = 10) +
  theme(axis.title = element_text(size = 11), axis.text = element_text(size = 8),
        axis.ticks.length = unit(1.5, "mm"), strip.background = element_blank(),
        strip.text = element_text(size = 11), legend.title = element_text(size = 9),
        legend.text = element_text(size = 8), legend.key = element_blank(),
        panel.grid = element_blank(), plot.tag = element_text(size = 14, face = "bold"))

# ---- data, effort, Pareto front
dt <- as.data.table(readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS")))
stopifnot(SEL %in% dt$selection_type)
dt[, `:=`(configuration = as.character(configuration),
          proportion_orientalis = as.character(proportion_orientalis))]

# relative implementation effort: planted saplings x configuration multiplier
# (former "estimated cost", script 08), scaled so the cheapest strategy = 1
effort <- CJ(proportion_orientalis = c("0.1", "0.25", "0.4"),
             configuration = names(config_palette))
effort[, effort := c("0.1" = 1240, "0.25" = 3120, "0.4" = 5000)[proportion_orientalis] *
         c("Single cluster" = 1, "Transects" = 1.1, "Multiple clusters" = 1.25,
           "Dispersed" = 1.5)[configuration]]
effort[, effort := effort / min(effort)]
dt <- merge(dt, effort, by = c("configuration", "proportion_orientalis"), all.x = TRUE)

smry <- dt[, .(med_NW = median(NW, na.rm = TRUE),
               med_hyb_prop = median(Hyb_proportion, na.rm = TRUE),
               effort = effort[1]),
           by = .(selection_type, selection_strength, configuration,
                  proportion_orientalis, year)]
smry[configuration == "No introduction" & is.na(med_NW), med_NW := 0]
smry[, selection_strength := factor(as.character(selection_strength), names(strength_labs))]

# dominated = another strategy is at least as good on RSP, hybrid proportion and
# effort, and strictly better on one (same rule as script 10). "No introduction"
# has no effort and is left out: in script 10 its NA cost silently dropped
# strategies with 0 hybrids (only years < 75 are affected).
strat <- smry[configuration != "No introduction"]
strat[, dominated := sapply(seq_len(.N), function(i) any(
  med_NW >= med_NW[i] & med_hyb_prop >= med_hyb_prop[i] & effort <= effort[i] &
    (med_NW > med_NW[i] | med_hyb_prop > med_hyb_prop[i] | effort < effort[i]))),
  by = .(selection_type, selection_strength, year)]

best <- strat[dominated == FALSE]
best[, strategy_id := paste(configuration, proportion_orientalis, sep = "_")]
setorder(best, selection_type, selection_strength, strategy_id, year)
best[, segment_id := cumsum(c(TRUE, diff(year) > 20)),
     by = .(selection_type, selection_strength, strategy_id)]

# ---- panel A: RSP over time of Pareto-optimal strategies (as in script 11) ---
neutral_area <- best[selection_type == "Neutral" & year < 700,
                     .(ymin = quantile(med_NW, 0.1, na.rm = TRUE),
                       ymax = quantile(med_NW, 0.9, na.rm = TRUE)), by = year]
neutral_area <- neutral_area[, .(selection_type = SEL,
                                 selection_strength = factor(names(strength_labs), names(strength_labs))),
                             by = names(neutral_area)]

ZOOM_YEARS <- c(100, 500)          # years shown in panel B
zoom_gp    <- list(linetype = "dashed", colour = "grey30", linewidth = 0.4)

pA <- ggplot() +
  geom_ribbon(data = neutral_area, aes(year, ymin = ymin, ymax = ymax),
              fill = "grey70", alpha = 0.5) +
  geom_vline(xintercept = ZOOM_YEARS, linetype = zoom_gp$linetype,
             colour = zoom_gp$colour, linewidth = zoom_gp$linewidth) +
  geom_line(data = smry[configuration == "No introduction" & selection_type == SEL & year < 600],
            aes(year, med_NW), colour = "black", linewidth = 1.3) +
  # from year 40: before that no introduced tree is adult (zero hybrids in every
  # strategy), and the submitted figure also starts there
  geom_line(data = best[selection_type == SEL & year >= 40 & year < 700],
            aes(year, med_NW, colour = configuration, linewidth = proportion_orientalis,
                group = interaction(strategy_id, segment_id))) +
  geom_point(data = best[selection_type == SEL & year >= 40 & year < 700],
             aes(year, med_NW, colour = configuration), size = 0.7) +
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_linewidth_manual(values = c("0.1" = 0.4, "0.25" = 0.8, "0.4" = 1.2),
                         labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),
                         name = "Introduction intensity") +
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  facet_nested(~ selection_type + selection_strength,
               labeller = labeller(
                 selection_type = as_labeller(c("Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]"),
                                              label_parsed),
                 selection_strength = strength_labs)) +
  labs(x = "Year", y = "RSP") +
  theme_fig + theme(panel.spacing.x = unit(4, "pt"))

# ---- panel B: one column per intensity, t = 100 and t = 500
b_dat <- strat[selection_type == SEL & year %in% c(100, 500)]
b_dat[, `:=`(
  intensity = factor(paste0(as.numeric(proportion_orientalis) * 100, "%"),
                     levels = c("10%", "25%", "40%")),
  status    = factor(ifelse(dominated, "Dominated", "Pareto-optimal"),
                     levels = c("Pareto-optimal", "Dominated")))]

# one facet column per selection strength x intensity, labelled by intensity
# only: selection strength is shown by panel A right above (zoom lines)
col_levels <- paste(rep(names(strength_labs), each = 3), levels(b_dat$intensity))
col_labs   <- setNames(rep(levels(b_dat$intensity), 3), col_levels)
b_dat[, col := factor(paste(selection_strength, intensity), col_levels)]

# no-introduction RSP at t = 100, repeated in every intensity column
no_intro <- smry[configuration == "No introduction" & selection_type == SEL & year == 100,
                 .(intensity = levels(b_dat$intensity)),
                 by = .(selection_strength, year, med_NW)]
no_intro[, col := factor(paste(selection_strength, intensity), col_levels)]

pB <- ggplot(b_dat, aes(effort, med_NW)) +
  geom_hline(data = no_intro, aes(yintercept = med_NW, linetype = "No introduction"),
             linewidth = 0.4) +
  geom_point(aes(colour = configuration, size = med_hyb_prop, shape = status),
             stroke = 0.7) +
  scale_colour_manual(values = config_palette, guide = "none") +
  scale_shape_manual(values = c("Pareto-optimal" = 16, "Dominated" = 1), name = NULL) +
  scale_size_area(max_size = 6, limits = c(0, 1), breaks = c(0.1, 0.5, 1),
                  labels = percent, name = "Hybrid\nproportion") +
  scale_linetype_manual(values = "dashed", name = NULL) +
  # effort is a theoretical index: no ticks, an arrow per selection strength
  # is drawn under the panels instead (see draw_fig5)
  scale_x_continuous(breaks = NULL, expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.12)) +
  facet_nested(year ~ col, scales = "free",
               labeller = labeller(col = col_labs,
                                   year = c("100" = "t = 100", "500" = "t = 500"))) +
  labs(x = NULL, y = "RSP") +
  guides(shape = guide_legend(order = 1, override.aes = list(size = 3)),
         size = guide_legend(order = 2), linetype = guide_legend(order = 3)) +
  theme_fig +
  theme(panel.spacing.x = unit(rep(c(2, 2, 10), length.out = 8), "pt"),
        panel.spacing.y = unit(24, "pt"), strip.text.x = element_text(size = 9),
        plot.margin = margin(t = 18, r = 5.5, b = 36, l = 5.5))   # room for the arrows

# ---- combine
fig5 <- (pA / pB) + plot_layout(heights = c(0.8, 1.2)) +
  plot_annotation(tag_levels = "A")

# ---- zoom lines from panel A to panel B
# Drawn on the finished layout from the real panel positions, so they follow
# any change in size or spacing. t = 100 fans out to the top row of B,
# t = 500 to the bottom row (from the gap between the rows).
vp_boxes <- function(pattern) {
  v <- grid.ls(grobs = FALSE, viewports = TRUE, print = FALSE)
  k <- v$type == "vpListing" & grepl(pattern, v$name)
  paths <- sub("^ROOT::", "", paste(v$vpPath[k], v$name[k], sep = "::"))
  b <- t(vapply(paths, function(p) {
    downViewport(do.call(vpPath, as.list(strsplit(p, "::")[[1]])))
    l <- deviceLoc(unit(0:1, "npc"), unit(0:1, "npc"))
    upViewport(0)
    as.numeric(c(l$x, l$y))
  }, numeric(4)))
  unique(setNames(as.data.table(round(b, 4)), c("x0", "x1", "y0", "y1")))
}

draw_fig5 <- function() {
  grid.newpage()
  grid.draw(patchworkGrob(fig5))
  grid.force()
  pan <- vp_boxes("^panel-\\d+-\\d+\\.")
  a   <- pan[y0 == max(y0)][order(x0)]                       # panel A (3 panels)
  b   <- pan[y1 < min(a$y0)]                                  # panel B (2 x 9)
  b[, row := frank(-y1, ties.method = "dense")]
  setorder(b, row, x0)
  b[, grp := rep(1:3, each = 3), by = row]
  strip_top <- max(vp_boxes("^strip-t-\\d+\\.")[y1 < min(a$y0), y1])
  xlab_a    <- vp_boxes("^xlab-b\\.")[y0 == max(y0)]          # "Year" in panel A
  fan1      <- xlab_a$y0 - 0.04
  xr        <- ggplot_build(pA)$layout$panel_params[[1]]$x.range
  gp        <- gpar(lty = zoom_gp$linetype, col = zoom_gp$colour,
                    lwd = zoom_gp$linewidth * .pt)
  seg <- function(x0, y0, x1, y1) grid.segments(x0, y0, x1, y1, default.units = "in", gp = gp)
  for (s in 1:3) {
    xt <- a$x0[s] + (ZOOM_YEARS - xr[1]) / diff(xr) * (a$x1[s] - a$x0[s])
    r1 <- b[row == 1 & grp == s]
    r2 <- b[row == 2 & grp == s]
    # both lines continue below panel A
    seg(xt, min(a$y0), xt, fan1)
    # t = 100 -> top row of B (top of the intensity labels)
    seg(xt[1], fan1, min(r1$x0), strip_top)
    seg(xt[1], fan1, max(r1$x1), strip_top)
    # t = 500 -> bottom row of B, from the gap between the rows
    fan2 <- min(r1$y0) - 0.45 * (min(r1$y0) - max(r2$y1))
    seg(xt[2], min(r1$y0), xt[2], fan2)
    seg(xt[2], fan2, min(r2$x0), max(r2$y1))
    seg(xt[2], fan2, max(r2$x1), max(r2$y1))
    # effort arrow under each selection strength: effort increases across the
    # three intensity panels, then starts again in the next group
    w <- max(r2$x1) - min(r2$x0)
    grid.segments(min(r2$x0) + 0.04 * w, min(r2$y0) - 0.12,
                  max(r2$x1) - 0.04 * w, min(r2$y0) - 0.12, default.units = "in",
                  arrow = arrow(length = unit(2.5, "mm"), type = "closed"),
                  gp = gpar(col = "black", fill = "black", lwd = 1.5))
  }
  grid.text("Increasing implementation effort",
            x = unit(mean(range(b$x0, b$x1)), "in"), y = unit(min(b$y0) - 0.33, "in"),
            gp = gpar(fontsize = 11, fontface = "bold.italic"))
}

# ---- save 
W <- 10; H <- 8.5
png(file.path(fig_path, "Figure5.png"), width = W, height = H, units = "in", res = 600)
draw_fig5(); invisible(dev.off())
cairo_pdf(file.path(fig_path, "Figure5.pdf"), width = W, height = H)
draw_fig5(); invisible(dev.off())



######## FINAL FIGURE S6 ############

figS6 <- (hybprop_trend_supp / 
            (hybprop_t100_supp  + theme(strip.text.x = element_blank(), strip.text.y = element_blank(), plot.margin = margin(t = 0, b = 5))) /
            (NW_trend_supp  + theme(strip.text.x = element_blank(),plot.margin = margin(b = 0))) /
            (NW_t100_supp + theme(strip.text.x = element_blank(), strip.text.y = element_blank(), plot.margin = margin(t = 0, b = 5)))
)+
  plot_layout(guides = "collect",heights = c(1.3,0.8,1.3,0.8)) +
  plot_annotation(tag_levels = "A") &  
  theme(
    strip.text.y = element_blank(),
    legend.position = "right",
    plot.tag = element_text(size = 14, face = "bold")
  )
figS6

ggsave(
  filename = file.path(fig_path, "FigureS6.png"),
  plot = figS6, 
  width =15,
  height = 10,
  units = "in", 
  dpi = 600
)

ggsave(
  filename = file.path(fig_path, "FigureS6.pdf"),
  plot = figS6, 
  width =15,
  height = 10,
  units = "in", 
  device = cairo_pdf
)

######## FIGURE S7          (spatial patterns of % introduced genotype at t = 100) ###############

dt <- readRDS(file.path(res_path, "Orientalis_genot_patch_summary_replicates.RDS") )
dt$selection_type <- factor(dt$selection_type, levels = c("Neutral","Wint > Wf1 > Wres","Wres > Wf1 > Wint","Wf1 > Wres = Wint"))
dt$selection_strength <- as.character(dt$selection_strength)
dt$selection_strength <- factor(dt$selection_strength,levels = c("low", "mid", "high", " "))
dt[dt$selection_type=="Neutral","selection_strength"] <- " "

######  t = 100

# map the SD per patch for each age_class for year 100  and year 1000
grid <- vect("C:/Users/stefanin/Dropbox/WSL_PhD/Projects/Hybridization2/input/input_files/Grid_4x4m_100x100m.shp")
grid_r <- terra::rast(ext = ext(grid), resolution = 4, crs = "EPSG:3035")
n_rows = dim(grid_r)[1]
n_cols = dim(grid_r)[2]

# rescale p1 value from 0 to 1

## SPATIAL DISTRIBUTION FOR ADULTS
grid_plot <- ggplot(subset(dt, age_class == 3& year==100 & configuration != "No introduction"),
                    aes(x = (pop - 1) %% n_rows + 1,
                        y = n_cols - ((pop - 1) %/% n_cols + 1),
                        fill = (q50_p1 + 1) / 2)) +
  geom_raster() +
  scale_fill_viridis_c(option = "viridis", direction = -1) +
  facet_nested(
    proportion_orientalis + configuration ~ selection_type + selection_strength , 
    labeller = labeller(selection_strength = c("low"="Low\nselection", "mid"="Intermediate \nselection", "high"="High\nselection"),
                        proportion_orientalis = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),
                        selection_type = as_labeller(c(
                          "Neutral" = "Neutral",
                          "Wint > Wf1 > Wres" = "W[Int]~'>'~W[F1]~'>'~W[Res]",
                          "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
                          "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
                        ), label_parsed)
    )
  )+theme_void()+
  theme(
    ggh4x.facet.nestline = element_line(size = 1),
    panel.background = element_rect(fill = "white"),
    panel.spacing.x = unit(0.3, "lines"),
    panel.spacing.y = unit(0.3, "lines"),
    strip.text = element_text(size = 9),
    strip.background = element_rect(fill = "white"),
    #plot.background = element_blank(),
    aspect.ratio = 1,
    legend.position = "bottom",
    axis.title = element_text(size = 11),
    legend.title = element_text(size = 11),
    legend.text  = element_text(size = 10),
    legend.key = element_blank(),
  )+
  labs(x = "", y = "", fill = "Proportion of Introduced ancestry") 
grid_plot

ggsave(
  filename = file.path(fig_path, "FigureS7.png"),
  plot = grid_plot,   
  width =12,
  height = 11,
  units = "in",
  dpi = 600
)

ggsave(
  filename = file.path(fig_path, "FigureS7.pdf"),
  plot = grid_plot,
  width =12,
  height = 11,
  units = "in",
  device = cairo_pdf
)





######## FIGURE S8 ##########

suppressPackageStartupMessages({
  library(grid)
  library(data.table)
  library(ggplot2)
  library(ggh4x)
  library(patchwork)
  library(scales)
})



SEL <- c("Wres > Wf1 > Wint",
         "Wf1 > Wres = Wint")

selection_labs <- c(
  "Wres > Wf1 > Wint" = "W[Res]~'>'~W[F1]~'>'~W[Int]",
  "Wf1 > Wres = Wint" = "W[F1]~'>'~W[Res]~'='~W[Int]"
)

strength_labs <- c(
  low = "Low\nselection",
  mid = "Intermediate\nselection",
  high = "High\nselection"
)

n_groups <- length(SEL) * length(strength_labs)


theme_fig <- theme_bw(base_size = 10) +
  theme(axis.title = element_text(size = 11), axis.text = element_text(size = 8),
        axis.ticks.length = unit(1.5, "mm"), strip.background = element_blank(),
        strip.text = element_text(size = 11), legend.title = element_text(size = 9),
        legend.text = element_text(size = 8), legend.key = element_blank(),
        panel.grid = element_blank(), plot.tag = element_text(size = 14, face = "bold"))

# ---- data, effort, Pareto front 
dt <- as.data.table(readRDS(file.path(res_path, "Final_dataset_replicate_level.RDS")))
stopifnot(SEL %in% dt$selection_type)
dt[, `:=`(configuration = as.character(configuration),
          proportion_orientalis = as.character(proportion_orientalis))]

# relative implementation effort: planted saplings x configuration multiplier
# (former "estimated cost", script 08), scaled so the cheapest strategy = 1
effort <- CJ(proportion_orientalis = c("0.1", "0.25", "0.4"),
             configuration = names(config_palette))
effort[, effort := c("0.1" = 1240, "0.25" = 3120, "0.4" = 5000)[proportion_orientalis] *
         c("Single cluster" = 1, "Transects" = 1.1, "Multiple clusters" = 1.25,
           "Dispersed" = 1.5)[configuration]]
effort[, effort := effort / min(effort)]
dt <- merge(dt, effort, by = c("configuration", "proportion_orientalis"), all.x = TRUE)

smry <- dt[, .(med_NW = median(NW, na.rm = TRUE),
               med_hyb_prop = median(Hyb_proportion, na.rm = TRUE),
               effort = effort[1]),
           by = .(selection_type, selection_strength, configuration,
                  proportion_orientalis, year)]
smry[configuration == "No introduction" & is.na(med_NW), med_NW := 0]
smry[, selection_strength := factor(as.character(selection_strength), names(strength_labs))]

# dominated = another strategy is at least as good on RSP, hybrid proportion and
# effort, and strictly better on one (same rule as script 10). "No introduction"
# has no effort and is left out: in script 10 its NA cost silently dropped
# strategies with 0 hybrids (only years < 75 are affected).
strat <- smry[configuration != "No introduction"]
strat[, dominated := sapply(seq_len(.N), function(i) any(
  med_NW >= med_NW[i] & med_hyb_prop >= med_hyb_prop[i] & effort <= effort[i] &
    (med_NW > med_NW[i] | med_hyb_prop > med_hyb_prop[i] | effort < effort[i]))),
  by = .(selection_type, selection_strength, year)]

best <- strat[dominated == FALSE]
best[, strategy_id := paste(configuration, proportion_orientalis, sep = "_")]
setorder(best, selection_type, selection_strength, strategy_id, year)
best[, segment_id := cumsum(c(TRUE, diff(year) > 20)),
     by = .(selection_type, selection_strength, strategy_id)]

# ---- panel A: RSP over time of Pareto-optimal strategies (as in script 11) 
neutral_area <- best[selection_type == "Neutral" & year < 700,.(ymin = quantile(med_NW, 0.1, na.rm = TRUE),ymax = quantile(med_NW, 0.9, na.rm = TRUE)), by = year]
neutral_area <- neutral_area[, CJ(selection_type = SEL,selection_strength = names(strength_labs),sorted = FALSE),by = .(year, ymin, ymax)]
neutral_area[, selection_type := factor(selection_type, levels = SEL)]
neutral_area[, selection_strength := factor(selection_strength, levels = names(strength_labs))]

ZOOM_YEARS <- c(100, 500)          # years shown in panel B
zoom_gp    <- list(linetype = "dashed", colour = "grey30", linewidth = 0.4)

smry[, selection_type := factor(selection_type,
                                levels = c("Neutral", SEL))]

best[, selection_type := factor(selection_type,
                                levels = c("Neutral", SEL))]

pA <- ggplot() +
  geom_ribbon(data = neutral_area, aes(year, ymin = ymin, ymax = ymax),
              fill = "grey70", alpha = 0.5) +
  geom_vline(xintercept = ZOOM_YEARS, linetype = zoom_gp$linetype,
             colour = zoom_gp$colour, linewidth = zoom_gp$linewidth) +
  geom_line(data = smry[configuration == "No introduction" & selection_type %in% SEL & year < 600],
            aes(year, med_NW), colour = "black", linewidth = 1.3) +
  # from year 40: before that no introduced tree is adult (zero hybrids in every
  # strategy), and the submitted figure also starts there
  geom_line(data = best[selection_type %in% SEL & year >= 40 & year < 700],
            aes(year, med_NW, colour = configuration, linewidth = proportion_orientalis,
                group = interaction(strategy_id, segment_id))) +
  geom_point(data = best[selection_type %in% SEL & year >= 40 & year < 700],
             aes(year, med_NW, colour = configuration), size = 0.7) +
  scale_colour_manual(values = config_palette, name = "Configuration") +
  scale_linewidth_manual(values = c("0.1" = 0.4, "0.25" = 0.8, "0.4" = 1.2),
                         labels = c("0.1" = "10%", "0.25" = "25%", "0.4" = "40%"),
                         name = "Introduction intensity") +
  scale_x_continuous(expand = c(0, 0), limits = c(0, NA)) +
  scale_y_continuous(expand = c(0, 0), limits = c(0, NA)) +
  facet_nested(~ selection_type + selection_strength,
               labeller = labeller(
                 selection_type = as_labeller(selection_labs, label_parsed),
                 selection_strength = strength_labs
               )) +
  labs(x = "Year", y = "RSP") +
  theme_fig + theme(panel.spacing.x = unit(4, "pt"))

# ---- panel B: one column per intensity, t = 100 and t = 500 
b_dat <- strat[selection_type %in% SEL & year %in% c(100, 500)]
b_dat[, `:=`(
  intensity = factor(paste0(as.numeric(proportion_orientalis) * 100, "%"),
                     levels = c("10%", "25%", "40%")),
  status    = factor(ifelse(dominated, "Dominated", "Pareto-optimal"),
                     levels = c("Pareto-optimal", "Dominated")))]

# Generate all 18 facet columns in the correct order
col_grid <- CJ(
  selection_type = SEL,
  selection_strength = names(strength_labs),
  intensity = levels(b_dat$intensity),
  sorted = FALSE
)

col_grid[, col := paste(selection_type,
                        selection_strength,
                        intensity,
                        sep = "_")]

col_levels <- col_grid$col

# Display only introduction intensity in the facet labels
col_labs <- setNames(col_grid$intensity, col_levels)

b_dat[, col := factor(
  paste(selection_type, selection_strength, intensity, sep = "_"),
  levels = col_levels
)]

# No-introduction reference
no_intro <- smry[
  configuration == "No introduction" &
    selection_type %in% SEL &
    year == 100,
  .(intensity = levels(b_dat$intensity)),
  by = .(selection_type, selection_strength, year, med_NW)
]

no_intro[, col := factor(
  paste(selection_type, selection_strength, intensity, sep = "_"),
  levels = col_levels
)]



pB <- ggplot(b_dat, aes(effort, med_NW)) +
  geom_hline(data = no_intro, aes(yintercept = med_NW, linetype = "No introduction"),
             linewidth = 0.4) +
  geom_point(aes(colour = configuration, size = med_hyb_prop, shape = status),
             stroke = 0.7) +
  scale_colour_manual(values = config_palette, guide = "none") +
  scale_shape_manual(values = c("Pareto-optimal" = 16, "Dominated" = 1), name = NULL) +
  scale_size_area(max_size = 6, limits = c(0, 1), breaks = c(0.1, 0.5, 1),
                  labels = percent, name = "Hybrid\nproportion") +
  scale_linetype_manual(values = "dashed", name = NULL) +
  # effort is a theoretical index: no ticks, an arrow per selection strength
  # is drawn under the panels instead (see draw_fig5)
  scale_x_continuous(breaks = NULL, expand = expansion(mult = 0.2)) +
  scale_y_continuous(expand = expansion(mult = 0.12)) +
  facet_nested(year ~ col, scales = "free",
               labeller = labeller(col = col_labs,
                                   year = c("100" = "t = 100", "500" = "t = 500"))) +
  labs(x = NULL, y = "RSP") +
  guides(shape = guide_legend(order = 1, override.aes = list(size = 3)),
         size = guide_legend(order = 2), linetype = guide_legend(order = 3)) +
  theme_fig +
  theme(panel.spacing.x = unit(rep(c(2, 2, 10), length.out = length(col_levels) - 1), "pt"),
        panel.spacing.y = unit(24, "pt"), strip.text.x = element_text(size = 9),
        plot.margin = margin(t = 18, r = 5.5, b = 36, l = 5.5))   # room for the arrows

# ---- combine 
fig5 <- (pA / pB) + plot_layout(heights = c(0.8, 1.2)) +
  plot_annotation(tag_levels = "A")

# ---- zoom lines from panel A to panel B 
# Drawn on the finished layout from the real panel positions, so they follow
# any change in size or spacing. t = 100 fans out to the top row of B,
# t = 500 to the bottom row (from the gap between the rows).
vp_boxes <- function(pattern) {
  v <- grid.ls(grobs = FALSE, viewports = TRUE, print = FALSE)
  k <- v$type == "vpListing" & grepl(pattern, v$name)
  paths <- sub("^ROOT::", "", paste(v$vpPath[k], v$name[k], sep = "::"))
  b <- t(vapply(paths, function(p) {
    downViewport(do.call(vpPath, as.list(strsplit(p, "::")[[1]])))
    l <- deviceLoc(unit(0:1, "npc"), unit(0:1, "npc"))
    upViewport(0)
    as.numeric(c(l$x, l$y))
  }, numeric(4)))
  unique(setNames(as.data.table(round(b, 4)), c("x0", "x1", "y0", "y1")))
}

draw_fig5 <- function() {
  grid.newpage()
  grid.draw(patchworkGrob(fig5))
  grid.force()
  pan <- vp_boxes("^panel-\\d+-\\d+\\.")
  a   <- pan[y0 == max(y0)][order(x0)]                       # panel A (3 panels)
  b   <- pan[y1 < min(a$y0)]                                  # panel B (2 x 9)
  b[, row := frank(-y1, ties.method = "dense")]
  setorder(b, row, x0)
  b[, grp := rep(seq_len(n_groups), each = 3), by = row]
  strip_top <- max(vp_boxes("^strip-t-\\d+\\.")[y1 < min(a$y0), y1])
  xlab_a    <- vp_boxes("^xlab-b\\.")[y0 == max(y0)]          # "Year" in panel A
  fan1      <- xlab_a$y0 - 0.04
  xr        <- ggplot_build(pA)$layout$panel_params[[1]]$x.range
  gp        <- gpar(lty = zoom_gp$linetype, col = zoom_gp$colour,
                    lwd = zoom_gp$linewidth * .pt)
  seg <- function(x0, y0, x1, y1) grid.segments(x0, y0, x1, y1, default.units = "in", gp = gp)
  for (s in seq_len(n_groups)) {
    xt <- a$x0[s] + (ZOOM_YEARS - xr[1]) / diff(xr) * (a$x1[s] - a$x0[s])
    r1 <- b[row == 1 & grp == s]
    r2 <- b[row == 2 & grp == s]
    # both lines continue below panel A
    seg(xt, min(a$y0), xt, fan1)
    # t = 100 -> top row of B (top of the intensity labels)
    seg(xt[1], fan1, min(r1$x0), strip_top)
    seg(xt[1], fan1, max(r1$x1), strip_top)
    # t = 500 -> bottom row of B, from the gap between the rows
    fan2 <- min(r1$y0) - 0.45 * (min(r1$y0) - max(r2$y1))
    seg(xt[2], min(r1$y0), xt[2], fan2)
    seg(xt[2], fan2, min(r2$x0), max(r2$y1))
    seg(xt[2], fan2, max(r2$x1), max(r2$y1))
    # effort arrow under each selection strength: effort increases across the
    # three intensity panels, then starts again in the next group
    w <- max(r2$x1) - min(r2$x0)
    grid.segments(min(r2$x0) + 0.04 * w, min(r2$y0) - 0.12,
                  max(r2$x1) - 0.04 * w, min(r2$y0) - 0.12, default.units = "in",
                  arrow = arrow(length = unit(2.5, "mm"), type = "closed"),
                  gp = gpar(col = "black", fill = "black", lwd = 1.5))
  }
  grid.text("Increasing implementation effort",
            x = unit(mean(range(b$x0, b$x1)), "in"), y = unit(min(b$y0) - 0.33, "in"),
            gp = gpar(fontsize = 11, fontface = "bold.italic"))
}

# ---- save 
W <- 20; H <- 8.5
png(file.path(fig_path, "FigureS8.png"), width = W, height = H, units = "in", res = 600)
draw_fig5(); invisible(dev.off())
cairo_pdf(file.path(fig_path, "FigureS8.pdf"), width = W, height = H)
draw_fig5(); invisible(dev.off())




### 01. FIGURE SETUP ####

#### Publication dimensions ####

figure_width <- 7.2
half_page_height <- 4.5
full_page_height <- 8
figure_dpi <- 600

#### Figure export helper ####

save_figure <- function(plot, filename, size = c("half", "full"),
                        width = figure_width, dir = plots_dir,
                        dpi = figure_dpi, bg = "white") {
  
  size <- match.arg(size)
  height <- if (size == "half") half_page_height else full_page_height
  
  png_path <- file.path(dir, paste0(filename, ".png"))
  pdf_path <- file.path(dir, paste0(filename, ".pdf"))
  
  ggsave(filename = png_path, plot = plot, width = width,
         height = height, units = "in", dpi = dpi, bg = bg)
  ggsave(filename = pdf_path, plot = plot, width = width,
         height = height, units = "in", bg = bg, device = "pdf")
}

#### Figure themes ####

theme_figure <- theme_clean +
  theme(
    axis.title = element_text(size = 10),
    axis.text = element_text(size = 9, colour = "grey20"),
    strip.text = element_text(size = 10),
    legend.text = element_text(size = 9),
    legend.title = element_text(size = 9),
    plot.tag = element_text(size = 11, face = "bold"),
    axis.line = element_line(colour = "grey30", linewidth = 0.3),
    axis.ticks = element_line(colour = "grey30", linewidth = 0.3)
  )

theme_set(theme_figure)

theme_composite <- theme(plot.tag = element_text(face = "bold", size = 11))


### 02. FIGURE 1: FROGFISH ASSOCIATED WITH FLOATING ALDFG ####

# Professional photograph prepared separately.


### 03. FIGURE 2: STUDY AREA ####

# Study area and survey locations prepared separately in QGIS.


### 04. FIGURE 3: REMOVAL PRIORITISATION FRAMEWORK ####

matrix_plot_data <- decision_matrix %>%
  mutate(
    risk_group = case_when(
      risk_scale == 1 ~ "Low (1)",
      risk_scale <= 3 ~ "Medium (2-3)",
      TRUE ~ "High (4-5)"
    ),
    risk_group = factor(
      risk_group,
      levels = c("Low (1)", "Medium (2-3)", "High (4-5)")
    ),
    value_group = case_when(
      ecological_value <= 3 ~ "Low (0–3)",
      ecological_value <= 5 ~ "Medium (4–5)",
      TRUE ~ "High (6–8)"
    ),
    value_group = factor(
      value_group,
      levels = c("High (6–8)", "Medium (4–5)", "Low (0–3)")
    ),
    action = factor(action, levels = action_levels)
  ) %>%
  distinct(risk_group, value_group, action)

stopifnot(nrow(matrix_plot_data) == 9)

theme_matrix <- theme_figure +
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text = element_text(colour = "grey20"),
    axis.title = element_text(face = "bold"),
    legend.position = "none",
    plot.title = element_blank(),
    plot.subtitle = element_blank()
  )

score_cols <- c(
  "0" = "#F5F3EE",
  "1" = "#B9C7B5",
  "2" = "#477F91"
)


#### A. Entanglement risk ####

p3a <- ggplot(risk_matrix, aes(degradation, stability)) +
  geom_tile(aes(fill = risk_scale), colour = "white", linewidth = 0.8) +
  geom_text(aes(label = risk_scale, colour = risk_scale >= 4), size = 4.5) +
  scale_fill_gradientn(colours = heatmap_cols, limits = c(1, 5)) +
  scale_colour_manual(values = c("FALSE" = "grey20", "TRUE" = "white")) +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = "Degradation", y = "Physical stability") +
  theme_matrix


#### B. Ecological value assessment ####

ecological_matrix <- tribble(
  ~metric,                     ~`0`,  ~`1`,    ~`2`,
  "Recruit abundance",         "0",   "1–5",   "≥6",
  "Hard coral cover (%)",      "<10", "10–30", ">30",
  "Combined benthic richness", "0–2", "3–5",   "≥6",
  "Cryptobenthic fauna",        "0",   "1–5",   "≥6"
) %>%
  pivot_longer(-metric, names_to = "score", values_to = "threshold") %>%
  mutate(
    score = factor(score, levels = c("0", "1", "2")),
    metric = factor(metric, levels = rev(c(
      "Recruit abundance",
      "Hard coral cover (%)",
      "Combined benthic richness",
      "Cryptobenthic fauna"
    )))
  )

p3b <- ggplot(ecological_matrix, aes(score, metric)) +
  geom_tile(aes(fill = score), colour = "white", linewidth = 0.8) +
  geom_text(aes(label = threshold, colour = score == "2"), size = 4.2) +
  scale_fill_manual(values = score_cols, drop = FALSE) +
  scale_colour_manual(values = c("FALSE" = "grey20", "TRUE" = "white")) +
  scale_x_discrete(
    position = "top", expand = c(0, 0),
    labels = c("0" = "0\npoints", "1" = "1\npoint", "2" = "2\npoints")
  ) +
  scale_y_discrete(
    labels = function(x) stringr::str_wrap(x, width = 12),
    expand = c(0, 0)
  ) +
  labs(x = "Component score", y = "Ecological metric") +
  theme_matrix


#### C. Prioritisation matrix ####

p3c <- ggplot(matrix_plot_data, aes(risk_group, value_group)) +
  geom_tile(aes(fill = action), colour = "white", linewidth = 0.8) +
  geom_text(
    aes(
      label = recode(
        as.character(action),
        "Prioritise removal" = "Priority",
        "Monitor" = "Monitor",
        "Low removal priority" = "Low"
      ),
      colour = action == "Low removal priority"
    ),
    size = 4.5
  ) +
  scale_fill_manual(values = action_cols, drop = FALSE) +
  scale_colour_manual(values = c("FALSE" = "grey20", "TRUE" = "white")) +
  scale_x_discrete(position = "top", expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = "Entanglement risk", y = "Ecological value") +
  theme_matrix


#### D. Assemble Figure 3 ####

fig3 <- wrap_plots(A = p3a, B = p3b, C = p3c,
                   design = "AB\nCC", heights = c(1, 1.15)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

print(fig3)


### 05. FIGURE 4: BENTHIC INTEGRATION ####

#### A. Benthic category occurrence and cover ####

cover_order <- rev(cover_summary$category)

p_occurrence <- ggplot(cover_summary, aes(occurrence, category, fill = category)) +
  geom_col(width = 0.65) +
  geom_text(aes(label = n_present), hjust = -0.15, size = 3) +
  scale_fill_manual(values = benthic_cols, guide = "none") +
  scale_y_discrete(limits = cover_order) +
  scale_x_continuous(breaks = seq(0, 100, 25),
                     expand = expansion(mult = c(0, 0.10))) +
  labs(x = "Occurrence (%)", y = NULL)

p_conditional_cover <- ggplot(filter(cover_long, cover > 0),
                              aes(cover, category, colour = category)) +
  geom_jitter(width = 0, height = 0.16, size = 1.7, alpha = 0.4) +
  geom_segment(data = cover_summary,
               aes(x = q25_present, xend = q75_present, y = category, yend = category),
               linewidth = 1) +
  geom_point(data = cover_summary, aes(x = median_present),
             shape = 23, size = 1.8, stroke = 0.6, fill = "white", colour = "black") +
  scale_colour_manual(values = benthic_cols, guide = "none") +
  scale_y_discrete(limits = cover_order) +
  labs(x = "Benthic cover (%)", y = NULL)


#### B. Total biotic cover ####

# Match observed cover to the identified-point denominator used in O1A.
cover_emm <- emmeans(m1a, ~ stability, type = "response") %>%
  summary(infer = c(TRUE, FALSE)) %>%
  as.data.frame()

p4b <- ggplot(dfg, aes(stability)) +
  geom_jitter(aes(y = round(total_biotic_cover * n_points / n_identified, 10),
                  colour = stability),
              width = 0.14, height = 0, alpha = 0.6, size = 1.4) +
  geom_linerange(
    data = cover_emm,
    aes(ymin = asymp.LCL * 100, ymax = asymp.UCL * 100),
    colour = "black", linewidth = 0.5
  ) +
  geom_point(
    data = cover_emm, aes(y = prob * 100),
    shape = 23, size = 2.5, fill = "black", colour = "white"
  ) +
  scale_colour_manual(values = stability_cols, guide = "none") +
  scale_y_continuous(breaks = seq(0, 100, 25)) +
  coord_cartesian(ylim = c(0, 100)) +
  labs(x = "Structural stability", y = "Biotic cover (%)")


#### C. Benthic category richness ####

# Predictions at mean photographic effort and the most common physical
# condition: semi-stable gear with high degradation.
richness_predictions <- tibble(
  cover_sediment = seq(min(dfg$cover_sediment),
                       max(dfg$cover_sediment), length.out = 100),
  stability = factor("Semi-stable", levels = levels(dfg$stability)),
  degradation = factor("High", levels = levels(dfg$degradation)),
  log_effort = mean(dfg$log_effort),
  site = dfg$site[1]
)

richness_pred <- predict(m1c, newdata = richness_predictions,
                         type = "link", re.form = NA, se.fit = TRUE)

richness_predictions <- richness_predictions %>%
  mutate(
    predicted = exp(richness_pred$fit),
    lower_CL = exp(richness_pred$fit - qnorm(0.975) * richness_pred$se.fit),
    upper_CL = exp(richness_pred$fit + qnorm(0.975) * richness_pred$se.fit)
  )

p4d <- ggplot(dfg, aes(cover_sediment, benthic_richness)) +
  geom_ribbon(
    data = richness_predictions,
    aes(x = cover_sediment, ymin = lower_CL, ymax = upper_CL),
    inherit.aes = FALSE, fill = "#477F91", alpha = 0.2
  ) +
  geom_point(colour = "#477F91", alpha = 0.4, size = 1.7,
             position = position_jitter(height = 0.08, width = 0)) +
  geom_line(data = richness_predictions,
            aes(y = predicted), colour = "#1F4E6B", linewidth = 0.9) +
  scale_y_continuous(breaks = seq(0, 9, 3)) +
  coord_cartesian(ylim = c(-0.1, 9.1)) +
  labs(x = "Sediment cover (%)", y = "Benthic richness")

rm(richness_pred)


#### D. Assemble Figure 4 ####

fig4 <- wrap_plots(A = p_occurrence, B = p4b, C = p_conditional_cover, D = p4d,
                   design = "AB\nCD", heights = c(1, 1), widths = c(1.6, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")")

print(fig4)


### 06. FIGURE 5: CORAL AND CRYPTOBENTHIC FAUNA ABUNDANCE ####

#### A. Coral abundance and recruitment ####

# Total coral abundance includes recruits.
coral_summary <- dfg %>%
  group_by(stability) %>%
  summarise(
    Recruits = mean(coral_recruits),
    `Other corals` = mean(coral_abundance - coral_recruits),
    .groups = "drop"
  ) %>%
  pivot_longer(-stability, names_to = "coral_group",
               values_to = "mean_abundance") %>%
  mutate(coral_group = factor(coral_group,
                              levels = c("Other corals", "Recruits")))

p5a <- ggplot(coral_summary, aes(stability, mean_abundance, fill = coral_group)) +
  geom_col(width = 0.65, colour = "white", linewidth = 0.3) +
  scale_fill_manual(
    values = coral_cols,
    breaks = c("Recruits", "Other corals"),
    labels = c("Coral recruits <5 cm", "Corals ≥5 cm")
  ) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.08))) +
  labs(x = "Structural stability",
       y = "Mean coral abundance per ALDFG item", fill = NULL)


#### B. Cryptobenthic fauna by stability ####

p5b <- ggplot(dfg, aes(stability, fauna_abundance)) +
  geom_jitter(aes(colour = stability), width = 0.16, height = 0,
              size = 1.8, alpha = 0.5) +
  stat_summary(fun = mean, geom = "point",
               shape = 23, size = 3, fill = "black", colour = "white") +
  scale_colour_manual(values = stability_cols, guide = "none") +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Structural stability", y = "Cryptobenthic fauna")


#### C. Cryptobenthic fauna by degradation ####

p5c <- ggplot(dfg, aes(degradation, fauna_abundance)) +
  geom_jitter(aes(colour = degradation), width = 0.16, height = 0,
              size = 1.8, alpha = 0.5) +
  stat_summary(fun = mean, geom = "point",
               shape = 23, size = 3, fill = "black", colour = "white") +
  scale_colour_manual(values = degradation_cols, guide = "none") +
  scale_y_continuous(limits = c(0, NA)) +
  labs(x = "Degree of degradation", y = "Cryptobenthic fauna")


#### D. Assemble Figure 5 ####

fig5 <- wrap_plots(A = p5a, B = p5b, C = p5c,
                   design = "AB\nAC", widths = c(1.15, 1)) +
  plot_annotation(tag_levels = "a", tag_prefix = "(", tag_suffix = ")") &
  theme_composite

print(fig5)


### 07. FIGURE 6: ILLUSTRATIVE MANAGEMENT CASES ####

#### A. Prepare case data ####

case_data <- tribble(
  ~dfg_id,   ~photo_file,
  "Net 72",  "net72.jpg",
  "Net 17",  "net17.jpg",
  "Net 100", "net100.JPG",
  "Net 90",  "net90.JPG",
  "Net 21",  "net21.3.JPG",
  "Net 20",  "net20.JPG"
) %>%
  left_join(framework, by = "dfg_id") %>%
  mutate(photo_path = file.path(data_raw_dir, "example nets", photo_file))

stopifnot(
  all(file.exists(case_data$photo_path)),
  !anyNA(case_data$action),
  all(table(case_data$action) == 2)
)


#### B. Photographic panels ####

plot_management_case <- function(i) {
  item <- case_data[i, ]
  photo <- magick::image_read(item$photo_path) %>%
    magick::image_orient() %>%
    magick::image_resize("1600x1600^") %>%
    magick::image_crop("1600x1600+0+0", gravity = "center")
  photo_grob <- grid::rasterGrob(as.raster(photo), interpolate = TRUE)
  
  ggplot() +
    annotation_custom(photo_grob, xmin = 0, xmax = 1, ymin = 0.65, ymax = 1.65) +
    annotate("label", x = 0.025, y = 1.625, label = paste0("(", letters[i], ")"),
             hjust = 0, vjust = 1, size = 3.5, fontface = "bold",
             fill = "white", linewidth = 0) +
    annotate("text", x = 0.5, y = 0.59,
             label = item$dfg_id, fontface = "bold", size = 3.3) +
    annotate("text", x = 0.5, y = 0.51,
             label = paste(item$stability, "|", item$degradation), size = 3) +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0.36, ymax = 0.45,
             fill = action_cols[as.character(item$action)], colour = NA) +
    annotate("text", x = 0.5, y = 0.405,
             label = paste0("Risk: ", item$risk_scale, "/5   |   Value: ",
                            item$ecological_value, "/8"),
             fontface = "bold", size = 3.1,
             colour = if_else(item$action == "Low removal priority", "white", "grey20")) +
    annotate("text", x = 0.025, y = seq(0.28, 0.04, length.out = 4),
             label = c("Coral recruits", "Hard coral cover",
                       "Combined richness", "Cryptobenthic fauna"),
             hjust = 0, size = 3, colour = "grey30") +
    annotate("text", x = 0.975, y = seq(0.28, 0.04, length.out = 4),
             label = c(item$coral_recruits, sprintf("%.1f%%", item$cover_hard_coral),
                       item$combined_benthic_richness, item$fauna_abundance),
             hjust = 1, size = 3, fontface = "bold") +
    coord_fixed(xlim = c(0, 1), ylim = c(0, 1.65), expand = FALSE) +
    theme_void() +
    theme(plot.margin = margin(4, 4, 4, 4))
}


#### C. Management headings ####

plot_management_heading <- function(action) {
  ggplot() +
    annotate("rect", xmin = 0, xmax = 1, ymin = 0, ymax = 1,
             fill = action_cols[action]) +
    annotate("text", x = 0.5, y = 0.5, label = action,
             fontface = "bold", size = 3.5,
             colour = if_else(action == "Low removal priority", "white", "grey20")) +
    coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
    theme_void() +
    theme(plot.margin = margin(0, 4, 0, 4))
}


#### D. Assemble Figure 6 ####

fig6 <- wrap_plots(
  A = plot_management_heading("Prioritise removal"),
  B = plot_management_heading("Monitor"),
  C = plot_management_heading("Low removal priority"),
  D = plot_management_case(1), E = plot_management_case(3), F = plot_management_case(5),
  G = plot_management_case(2), H = plot_management_case(4), I = plot_management_case(6),
  design = "ABC\nDEF\nGHI", heights = c(0.12, 1, 1)
)

print(fig6)


### 08. FIGURE S1: INDIVIDUAL BENTHIC COMPOSITION ####

#### A. Prepare composition data ####

# Retain absolute percentage cover to represent both colonisation
# extent and biological composition.
composition_plot_data <- dfg %>%
  arrange(stability, total_biotic_cover) %>%
  mutate(dfg_id = factor(dfg_id, levels = unique(dfg_id))) %>%
  select(dfg_id, stability, all_of(biotic_cols)) %>%
  pivot_longer(all_of(biotic_cols), names_to = "category", values_to = "cover") %>%
  mutate(
    category = recode(category, !!!cover_labels),
    category = factor(category, levels = names(benthic_cols))
  )


#### B. Plot stability groups ####

plot_composition <- function(groups) {
  composition_plot_data %>%
    filter(stability %in% groups) %>%
    ggplot(aes(dfg_id, cover, fill = category)) +
    geom_col(width = 0.9) +
    facet_grid(. ~ stability, scales = "free_x", space = "free_x") +
    scale_fill_manual(values = benthic_cols, drop = FALSE,
                      breaks = names(benthic_cols)[1:9]) +
    scale_x_discrete(labels = function(x) str_remove(x, "^Net "),
                     expand = expansion(add = 0.5)) +
    scale_y_continuous(
      breaks = seq(0, 100, 25),
      labels = scales::label_number(suffix = "%"),
      expand = expansion(mult = c(0, 0.02))
    ) +
    coord_cartesian(ylim = c(0, 100)) +
    guides(fill = guide_legend(nrow = 2, byrow = TRUE)) +
    labs(x = "ALDFG ID", y = "Biological cover", fill = NULL) +
    theme(
      axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1, size = 7),
      axis.ticks.x = element_blank(),
      panel.spacing.x = unit(1, "lines"),
      panel.grid.major.y = element_line(colour = "grey90", linewidth = 0.3),
      strip.text = element_text(face = "bold")
    )
}


#### C. Assemble Figure S1 ####

figS1 <- (
  (plot_composition(c("Mobile", "Stable")) + labs(x = NULL)) /
    plot_composition("Semi-stable")
) +
  plot_layout(guides = "collect", heights = c(1, 1)) &
  theme(legend.position = "bottom")

print(figS1)


### 09. FIGURE S2: BENTHIC CATEGORY COVER HEATMAP ####

#### A. Mean observed percentage cover ####

heatmap_data <- bind_rows(
  dfg %>%
    group_by(stability) %>%
    summarise(across(c(total_biotic_cover, all_of(biotic_cols),
                       cover_sediment), mean), .groups = "drop") %>%
    rename(condition = stability) %>%
    mutate(predictor = "Structural stability"),
  
  dfg %>%
    group_by(degradation) %>%
    summarise(across(c(total_biotic_cover, all_of(biotic_cols),
                       cover_sediment), mean), .groups = "drop") %>%
    rename(condition = degradation) %>%
    mutate(predictor = "Degree of degradation")
) %>%
  pivot_longer(-c(condition, predictor), names_to = "category",
               values_to = "mean_cover") %>%
  mutate(
    category = recode(category, !!!cover_labels,
                      total_biotic_cover = "Total biotic cover",
                      cover_sediment = "Sediment"),
    category = factor(category, levels = rev(c(
      "Total biotic cover", names(benthic_cols)[1:9], "Sediment"
    ))),
    condition = factor(condition, levels = c(
      "Mobile", "Semi-stable", "Stable", "Low", "Moderate", "High", "Severe"
    )),
    predictor = factor(predictor, levels = c(
      "Structural stability", "Degree of degradation"
    )),
    cover_label = case_when(
      mean_cover == 0 ~ "0",
      mean_cover < 0.1 ~ "<0.1",
      TRUE ~ sprintf("%.1f", mean_cover)
    )
  )


#### B. Assemble Figure S2 ####

figS2 <- ggplot(heatmap_data, aes(condition, category, fill = mean_cover)) +
  geom_tile(colour = "white", linewidth = 0.7) +
  geom_text(aes(label = cover_label, colour = mean_cover >= 60), size = 3.3) +
  facet_grid(. ~ predictor, scales = "free_x", space = "free_x") +
  scale_fill_gradientn(
    colours = heatmap_cols, limits = c(0, 100),
    breaks = seq(0, 100, 25), name = "Mean cover (%)"
  ) +
  scale_colour_manual(values = c("FALSE" = "grey15", "TRUE" = "white"),
                      guide = "none") +
  scale_x_discrete(expand = c(0, 0)) +
  scale_y_discrete(expand = c(0, 0)) +
  labs(x = NULL, y = NULL) +
  theme(
    axis.line = element_blank(),
    axis.ticks = element_blank(),
    axis.text.x = element_text(size = 9),
    axis.text.y = element_text(size = 9),
    strip.text = element_text(face = "bold"),
    panel.spacing.x = unit(0.7, "lines"),
    legend.key.width = unit(1.2, "cm")
  )

print(figS2)


### 10. FIGURE S3: NMDS ORDINATION ####

nmds_data <- as.data.frame(vegan::scores(nmds1b, display = "sites")) %>%
  bind_cols(dfg %>% select(dfg_id, stability, degradation))

figS3 <- ggplot(nmds_data, aes(NMDS1, NMDS2, colour = stability)) +
  stat_ellipse(aes(fill = stability), geom = "polygon",
               level = 0.95, alpha = 0.12, colour = NA) +
  stat_ellipse(level = 0.95, linewidth = 0.5) +
  geom_point(aes(shape = stability), size = 1.5, alpha = 0.95) +
  scale_colour_manual(values = stability_cols) +
  scale_fill_manual(values = stability_cols) +
  scale_shape_manual(values = stability_shapes) +
  annotate("text", x = Inf, y = Inf,
           label = paste0("Stress = ", round(nmds1b$stress, 3)),
           hjust = 1.1, vjust = 1.5, size = 3) +
  coord_equal() +
  labs(x = "NMDS1", y = "NMDS2", colour = NULL, fill = NULL, shape = NULL)

print(figS3)


### 11. FIGURE S4: FLOATING ALDFG ASSOCIATIONS ####

frogfish_dir <- file.path(data_raw_dir, "frogfish")
frogfish_files <- file.path(frogfish_dir, paste0("ALDFG-frogfish-", c(1, 7, 2, 4), ".jpeg"))

stopifnot(all(file.exists(frogfish_files)))

figS4 <- wrap_plots(
  map(seq_along(frogfish_files), function(i) {
    photo <- magick::image_read(frogfish_files[i]) %>%
      magick::image_orient()
    
    ggplot() +
      annotation_custom(grid::rasterGrob(as.raster(photo), interpolate = TRUE),
                        xmin = 0, xmax = 4, ymin = 0, ymax = 3) +
      annotate("label", x = 0.08, y = 2.92,
               label = paste0("(", letters[i], ")"),
               hjust = 0, vjust = 1, size = 3.5,
               fontface = "bold", fill = "white", linewidth = 0) +
      coord_fixed(xlim = c(0, 4), ylim = c(0, 3), expand = FALSE) +
      theme_void() +
      theme(plot.margin = margin(2, 2, 2, 2))
  }),
  ncol = 2
)

print(figS4)


### 12. SAVE ALL FIGURES ####

figures_dir <- file.path(plots_dir, "manuscript")
dir.create(figures_dir, recursive = TRUE, showWarnings = FALSE)

save_figure(fig3, "Fig3_removal_framework", "half", dir = figures_dir)
save_figure(fig4, "Fig4_benthic_integration", "half", dir = figures_dir)
save_figure(fig5, "Fig5_ecological_value", "half", dir = figures_dir)
save_figure(fig6, "Fig6_example_management_cases", "full", dir = figures_dir)

save_figure(figS1, "FigS1_benthic_composition", "full", dir = figures_dir)
save_figure(figS2, "FigS2_benthic_heatmap", "half", dir = figures_dir)
save_figure(figS3, "FigS3_NMDS", "half", dir = figures_dir)
save_figure(figS4, "FigS4_floating_ALDFG", "half", dir = figures_dir)

beep()
# Class-level SES and assortativity descriptives by settlement type

library(readxl)
library(dplyr)
library(stringr)
library(tidyr)
library(ggplot2)
library(igraph)
library(gridExtra)

data <- read_excel("olv_kut_vegleges.xlsx")

new_names <- c(
  "outside", "friends", "cool", "organize", "help", "leader",
  "clever", "talent", "readers", "dislike", "like"
)
names(data)[8:18] <- new_names

data <- data %>%
  select(
    id, test_id, study_location, gender, friends,
    q1_1, q1_2, q1_4, q1_5, q1_6, q1_7,
    q2_1, q2_2, q3_1, q3_2, q3_3,
    q1_9, q1_10
  ) %>%
  group_by(test_id) %>%
  filter(mean(is.na(q1_1)) <= 0.10) %>%
  ungroup() %>%
  filter(!is.na(q1_1))

data <- data %>%
  mutate(
    mother_secondary = as.integer(q1_1 >= 4),
    mother_tertiary = as.integer(q1_1 == 5),
    mother_employed = as.integer(q1_4 == 1),
    mother_white_collar = as.integer(q1_6 >= 3),
    father_secondary = as.integer(q1_2 >= 4),
    father_tertiary = as.integer(q1_2 == 5),
    father_employed = as.integer(q1_5 == 1),
    father_white_collar = as.integer(q1_7 >= 3),
    computer = q2_1,
    bathrooms = q2_2,
    own_room = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)1(\\||$)")),
    own_desk = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)2(\\||$)")),
    quiet_place = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)3(\\||$)")),
    novels = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)4(\\||$)")),
    poetry = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)5(\\||$)")),
    nonfiction = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)6(\\||$)")),
    comics = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)7(\\||$)")),
    dictionary = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)8(\\||$)")),
    book_diversity = novels + poetry + nonfiction + comics + dictionary,
    mother_reads = as.integer(q1_9 <= 2),
    father_reads = as.integer(q1_10 <= 2),
    reading_discussion = as.integer(q3_2 <= 2),
    medium_library = as.integer(q3_3 >= 3),
    large_library = as.integer(q3_3 >= 4)
  )

parental_vars <- c(
  "mother_secondary", "mother_tertiary", "mother_employed",
  "mother_white_collar", "father_secondary", "father_tertiary",
  "father_employed", "father_white_collar"
)
material_vars <- c("computer", "bathrooms", "own_room", "own_desk", "quiet_place")
cultural_vars <- c(
  "mother_reads", "father_reads", "book_diversity",
  "reading_discussion", "medium_library", "large_library"
)

orient_pc1 <- function(pca) {
  scores <- pca$x[, 1]
  if (sum(pca$rotation[, 1]) < 0) scores <- -scores
  as.numeric(scale(scores))
}

pca_parental <- prcomp(data[, parental_vars], center = TRUE, scale. = TRUE)
pca_material <- prcomp(data[, material_vars], center = TRUE, scale. = TRUE)
pca_cultural <- prcomp(data[, cultural_vars], center = TRUE, scale. = TRUE)

data$parental_index <- orient_pc1(pca_parental)
data$material_index <- orient_pc1(pca_material)
data$cultural_index <- orient_pc1(pca_cultural)

data <- data %>%
  mutate(
    ses_index = as.numeric(scale(
      (parental_index + material_index + cultural_index) / 3
    ))
  )

# Summarize student SES for each class and check its settlement assignment.
class_ses <- data %>%
  group_by(test_id) %>%
  summarise(
    n_settlement_types = n_distinct(study_location),
    study_location = first(study_location),
    mean_ses = mean(ses_index, na.rm = TRUE),
    variance_ses = var(ses_index, na.rm = TRUE),
    .groups = "drop"
  )

if (any(class_ses$n_settlement_types != 1) || any(is.na(class_ses$study_location))) {
  stop("Each class must have exactly one non-missing settlement type.")
}

settlement_labels <- c(
  "Budapest" = "Budapest",
  "Megyei jogú város" = "City with county rights",
  "Város" = "Town",
  "Község" = "Village"
)

untranslated_settlements <- setdiff(
  unique(as.character(class_ses$study_location)),
  names(settlement_labels)
)
if (length(untranslated_settlements) > 0) {
  stop(
    "Add English labels for these settlement types: ",
    paste(untranslated_settlements, collapse = ", ")
  )
}

nodes <- data %>%
  transmute(
    test_id,
    name = trimws(as.character(id)),
    ses_index
  ) %>%
  filter(!is.na(name), name != "") %>%
  distinct()

nominations <- data %>%
  transmute(
    test_id,
    from = trimws(as.character(id)),
    to = as.character(friends)
  ) %>%
  filter(!is.na(from), from != "", !is.na(to)) %>%
  separate_rows(to, sep = "\\|") %>%
  mutate(to = trimws(to)) %>%
  filter(to != "", from != to) %>%
  distinct()

friend_networks <- lapply(
  split(nodes, nodes$test_id),
  function(class_nodes) {
    class_id <- class_nodes$test_id[1]
    edges <- nominations %>%
      filter(test_id == class_id) %>%
      select(from, to) %>%
      semi_join(class_nodes, by = c("to" = "name"))

    graph_from_data_frame(
      d = edges,
      directed = TRUE,
      vertices = class_nodes %>% select(-test_id)
    )
  }
)

class_assortativity <- bind_rows(
  lapply(friend_networks, function(g) {
    data.frame(
      ses_assortativity = assortativity(
        g,
        as.numeric(V(g)$ses_index),
        directed = TRUE
      )
    )
  }),
  .id = "test_id"
) %>%
  mutate(test_id = as.character(test_id))

class_descriptives <- class_ses %>%
  mutate(test_id = as.character(test_id)) %>%
  left_join(class_assortativity, by = "test_id") %>%
  mutate(
    settlement_type = recode(
      as.character(study_location),
      !!!settlement_labels
    ),
    settlement_type = factor(
      settlement_type,
      levels = unname(settlement_labels)
    )
  )

print(
  class_descriptives %>%
    select(
      test_id,
      settlement_type,
      mean_ses,
      variance_ses,
      ses_assortativity
    )
)

metric_labels <- c(
  mean_ses = "Mean class SES",
  variance_ses = "Class SES variance",
  ses_assortativity = "Observed SES assortativity"
)

settlement_summary <- class_descriptives %>%
  select(settlement_type, all_of(names(metric_labels))) %>%
  pivot_longer(
    cols = -settlement_type,
    names_to = "metric",
    values_to = "value"
  ) %>%
  group_by(settlement_type, metric) %>%
  summarise(
    N_classes = sum(!is.na(value)),
    Mean = if (N_classes > 0) mean(value, na.rm = TRUE) else NA_real_,
    SD = if (N_classes > 1) sd(value, na.rm = TRUE) else NA_real_,
    Median = if (N_classes > 0) median(value, na.rm = TRUE) else NA_real_,
    Min = if (N_classes > 0) min(value, na.rm = TRUE) else NA_real_,
    Max = if (N_classes > 0) max(value, na.rm = TRUE) else NA_real_,
    .groups = "drop"
  ) %>%
  mutate(
    metric = factor(
      recode(metric, !!!metric_labels),
      levels = unname(metric_labels)
    )
  ) %>%
  arrange(settlement_type, metric)

print(settlement_summary, n = Inf)
write.csv(
  settlement_summary,
  "settlement_type_summary.csv",
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

settlement_table_data <- settlement_summary %>%
  mutate(
    settlement_type = as.character(settlement_type),
    metric = as.character(metric),
    across(
      c(Mean, SD, Median, Min, Max),
      ~ ifelse(is.na(.x), "", sprintf("%.3f", .x))
    )
  ) %>%
  rename(
    Settlement = settlement_type,
    Metric = metric,
    N = N_classes
  ) %>%
  select(Settlement, Metric, N, Mean, SD, Median, Min, Max) %>%
  group_by(Settlement) %>%
  mutate(Settlement = if_else(row_number() == 1, Settlement, "")) %>%
  ungroup()

settlement_table_theme <- gridExtra::ttheme_minimal(
  base_size = 14,
  base_family = "serif",
  padding = grid::unit(c(5, 8), "mm"),
  core = list(
    fg_params = list(col = "black"),
    bg_params = list(fill = "white", col = NA)
  ),
  colhead = list(
    fg_params = list(fontface = "bold", col = "black"),
    bg_params = list(fill = "white", col = NA)
  )
)

settlement_table_plot <- gridExtra::tableGrob(
  settlement_table_data,
  rows = NULL,
  theme = settlement_table_theme
)

settlement_table_plot <- gtable::gtable_add_grob(
  settlement_table_plot,
  grobs = grid::segmentsGrob(
    x0 = grid::unit(0, "npc"),
    x1 = grid::unit(1, "npc"),
    y0 = grid::unit(1, "npc"),
    y1 = grid::unit(1, "npc"),
    gp = grid::gpar(lwd = 2)
  ),
  t = 1, l = 1, r = ncol(settlement_table_plot)
)

for (separator_row in c(4, 7, 10)) {
  settlement_table_plot <- gtable::gtable_add_grob(
    settlement_table_plot,
    grobs = grid::segmentsGrob(
      x0 = grid::unit(0, "npc"),
      x1 = grid::unit(1, "npc"),
      y0 = grid::unit(0, "npc"),
      y1 = grid::unit(0, "npc"),
      gp = grid::gpar(lwd = 1)
    ),
    t = separator_row,
    l = 1,
    r = ncol(settlement_table_plot)
  )
}

settlement_table_plot <- gtable::gtable_add_grob(
  settlement_table_plot,
  grobs = grid::segmentsGrob(
    x0 = grid::unit(0, "npc"),
    x1 = grid::unit(1, "npc"),
    y0 = grid::unit(0, "npc"),
    y1 = grid::unit(0, "npc"),
    gp = grid::gpar(lwd = 1)
  ),
  t = 1, l = 1, r = ncol(settlement_table_plot)
)

settlement_table_plot <- gtable::gtable_add_grob(
  settlement_table_plot,
  grobs = grid::segmentsGrob(
    x0 = grid::unit(0, "npc"),
    x1 = grid::unit(1, "npc"),
    y0 = grid::unit(0, "npc"),
    y1 = grid::unit(0, "npc"),
    gp = grid::gpar(lwd = 2)
  ),
  t = nrow(settlement_table_plot),
  l = 1,
  r = ncol(settlement_table_plot)
)

ggplot2::ggsave(
  "settlement_type_summary.png",
  plot = settlement_table_plot,
  width = 17,
  height = 6,
  units = "in",
  dpi = 300,
  bg = "white"
)

theme_set(theme_minimal(base_family = "serif", base_size = 14))

plot_by_settlement <- function(data, measure, y_label, title) {
  ggplot(data, aes(x = settlement_type, y = .data[[measure]])) +
    geom_boxplot(
      fill = "#C6D6E5",
      colour = "#193B65",
      outlier.alpha = 0.5
    ) +
    stat_summary(
      fun = mean,
      geom = "point",
      colour = "#B94A48",
      size = 2
    ) +
    labs(
      title = title,
      x = "Settlement type",
      y = y_label
    ) +
    theme(
      axis.text.x = element_text(colour = "black"),
      panel.grid.minor = element_blank()
    )
}

p_mean_ses <- plot_by_settlement(
  class_descriptives,
  "mean_ses",
  "Mean SES across students in a class",
  "Class-level mean SES by settlement type"
)
p_variance_ses <- plot_by_settlement(
  class_descriptives,
  "variance_ses",
  "Within-class SES variance",
  "Class-level SES variance by settlement type"
)
p_mean_assortativity <- plot_by_settlement(
  class_descriptives,
  "ses_assortativity",
  "Class SES assortativity",
  "Class-level SES assortativity by settlement type"
)

ggsave("settlement_mean_ses.png", p_mean_ses, width = 8, height = 6, dpi = 300)
ggsave("settlement_variance_ses.png", p_variance_ses, width = 8, height = 6, dpi = 300)
ggsave(
  "settlement_ses_assortativity.png",
  p_mean_assortativity,
  width = 8,
  height = 6,
  dpi = 300
)

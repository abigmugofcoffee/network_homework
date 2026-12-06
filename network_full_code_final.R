# Friendship Networks and Socioeconomic Background in Hungarian Classrooms
# Project Work - Applied Network Science, 2026
# by Borbála Farkasvölgyi, Zsófia Erdélyi,  Lili Probojcsevity and Anna Schenk

library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)
library(tidyr)
library(igraph)
library(purrr)
library(readr)
library(tibble)
library(gridExtra)
library(grid)
library(ergm)
library(network)
library(callr)

rm(list = ls())
setwd("C:/Users/Schen/Documents/SDS_26_27/network/group_work")

results_dir <- file.path(getwd(), "results")

if (dir.exists(results_dir)) {
  unlink(results_dir, recursive = TRUE)
}

dir.create(results_dir, showWarnings = FALSE)

################
# Data cleaning 
################

data <- read_excel("olv_kut_vegleges.xlsx")

new_names <- c("outside", "friends", "cool", "organize", "help", "leader",
               "clever", "talent", "readers", "dislike", "like")
names(data)[8:18] <- new_names

# our variables
data <- data %>%
  select(
    id, test_id, study_location, gender, friends,
    q1_1, q1_2, q1_4, q1_5, q1_6, q1_7,
    q2_1, q2_2, q3_1, q3_2, q3_3,
    q1_9, q1_10
  )

# missing values
colSums(is.na(data))

data %>%
  group_by(test_id) %>%
  summarise(
    n_students = n(),
    n_missing = sum(is.na(q1_1)),
    missing_pct = round(mean(is.na(q1_1)) * 100, 2)
  ) %>%
  arrange(desc(missing_pct))

## we decided to drop classes where over 10% of students have missing values and students who did not fill out the questionnaire at all
data <- data %>%
  group_by(test_id) %>%
  filter(mean(is.na(q1_1)) <= 0.10) %>%
  ungroup()
data <- data %>%
  filter(!(is.na(q1_1)))

colSums(is.na(data))

# descriptive statistics - class size
n_distinct(data$test_id)
data %>%
  count(test_id) %>%
  summarise(mean_class_size = mean(n))

##################################
# Making the background variable
##################################

# parents' socio-economic status
data <- data %>% mutate(
  mother_secondary = as.integer(q1_1 >= 4),
  mother_tertiary = as.integer(q1_1 == 5),
  mother_employed = as.integer(q1_4 == 1),
  mother_white_collar = as.integer(q1_6 >= 3),
  
  father_secondary = as.integer(q1_2 >= 4),
  father_tertiary = as.integer(q1_2 == 5),
  father_employed = as.integer(q1_5 == 1),
  father_white_collar = as.integer(q1_7 >= 3)
)

# home possessions and environment
data <- data %>%
  mutate(
    computer    = q2_1,
    bathrooms   = q2_2,
    own_room    = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)1(\\||$)")),
    own_desk    = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)2(\\||$)")),
    quiet_place = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)3(\\||$)"))
  )

# cultural capital
data <- data %>%
  mutate(
    novels     = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)4(\\||$)")),
    poetry     = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)5(\\||$)")),
    nonfiction = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)6(\\||$)")),
    comics     = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)7(\\||$)")),
    dictionary = as.integer(str_detect(coalesce(q3_1, ""), "(^|\\|)8(\\||$)")),
    book_diversity = novels + poetry + nonfiction + comics + dictionary,
    
    mother_reads       = as.integer(q1_9 <= 2),
    father_reads       = as.integer(q1_10 <= 2),
    reading_discussion = as.integer(q3_2 <= 2),
    medium_library     = as.integer(q3_3 >= 3),
    large_library      = as.integer(q3_3 >= 4)
  )

# Principal Component Analysis for each of the three topics
parental_vars <- c("mother_secondary", "mother_tertiary", "mother_employed", "mother_white_collar", 
                   "father_secondary", "father_tertiary", "father_employed", "father_white_collar")

material_vars <- c(
  "computer", "bathrooms", "own_room", "own_desk", "quiet_place")

cultural_vars <- c("mother_reads", "father_reads", "book_diversity", "reading_discussion", "medium_library", "large_library")

ses_vars <- c(parental_vars, material_vars, cultural_vars)

pca_parental <- prcomp(data[, parental_vars], center = TRUE, scale. = TRUE)
pca_material <- prcomp(data[, material_vars], center = TRUE, scale. = TRUE)
pca_cultural <- prcomp(data[, cultural_vars], center = TRUE, scale. = TRUE)

pca_parental$rotation[, 1]
pca_material$rotation[, 1]
pca_cultural$rotation[, 1]

## share of variance on PC1
summary(pca_parental)$importance[2, 1]
summary(pca_material)$importance[2, 1]
summary(pca_cultural)$importance[2, 1]

# orienting each PC so that higher values indicate higher SES
orient_pc1 <- function(pca) {
  s <- pca$x[, 1]
  if (sum(pca$rotation[, 1]) < 0) s <- -s
  as.numeric(scale(s))
}

data$parental_index <- orient_pc1(pca_parental)
data$material_index <- orient_pc1(pca_material)
data$cultural_index <- orient_pc1(pca_cultural)

# correlations between the three indices
data %>%
  select(parental_index, material_index, cultural_index) %>%
  cor() %>%
  round(3)

# constructing the overall standardized SES index
data <- data %>%
  mutate(
    ses_index = as.numeric(scale(
      (parental_index + material_index + cultural_index) / 3
    ))
  )

# plots about PCA
## styling
theme_paper <- theme_minimal(base_family = "serif", base_size = 15) +
  theme(
    plot.title = element_text(face = "bold", size = 17),
    plot.title.position = "plot",
    axis.title = element_text(size = 14),
    axis.text = element_text(size = 12, colour = "black"),
    panel.grid.minor = element_blank(),
    panel.grid.major = element_line(colour = "grey90"),
    legend.position = "bottom",
    plot.background = element_rect(fill = "white", colour = NA),
    plot.margin = margin(12, 15, 12, 15)
  )

# A: Distribution of the SES variable

p1 <- ggplot(data, aes(x = ses_index)) +
  geom_histogram(
    aes(y = after_stat(density)),
    bins = 30,
    fill = "#789AB8",
    colour = "white",
    linewidth = 0.3
  ) +
  geom_density(
    colour = "#193B5A",
    linewidth = 1.1
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey35",
    linewidth = 0.5
  ) +
  labs(
    title = "A: Distribution of the SES variable",
    x = "SES variable",
    y = "Density"
  ) +
  theme_paper

# B: PCA loadings

get_loadings <- function(pca, dimension) {
  loadings <- pca$rotation[, 1]
  
  if (sum(loadings) < 0) loadings <- -loadings
  
  data.frame(
    variable = names(loadings),
    loading = as.numeric(loadings),
    dimension = dimension
  )
}

loadings_data <- bind_rows(
  get_loadings(pca_parental, "Parental status"),
  get_loadings(pca_material, "Material resources"),
  get_loadings(pca_cultural, "Cultural capital")
)

variable_labels <- c(
  mother_secondary = "Mother: at least secondary education",
  mother_tertiary = "Mother: tertiary education",
  mother_employed = "Mother: employed",
  mother_white_collar = "Mother: white-collar job",
  father_secondary = "Father: at least secondary education",
  father_tertiary = "Father: tertiary education",
  father_employed = "Father: employed",
  father_white_collar = "Father: white-collar job",
  computer = "Computers",
  bathrooms = "Bathrooms",
  own_room = "Own room",
  own_desk = "Own desk",
  quiet_place = "Quiet place to study",
  mother_reads = "Mother reads",
  father_reads = "Father reads",
  book_diversity = "Book diversity",
  reading_discussion = "Reading discussions",
  medium_library = "At least medium-sized library",
  large_library = "Large library"
)

loadings_data <- loadings_data %>%
  mutate(
    variable = recode(variable, !!!variable_labels),
    dimension = factor(
      dimension,
      levels = c(
        "Parental status",
        "Material resources",
        "Cultural capital"
      )
    )
  )

dimension_colours <- c(
  "Parental status" = "#264D73",
  "Material resources" = "#5683A5",
  "Cultural capital" = "#91B2C7"
)

p2 <- ggplot(
  loadings_data,
  aes(
    x = loading,
    y = reorder(variable, loading),
    fill = dimension
  )
) +
  geom_col(width = 0.7) +
  geom_vline(
    xintercept = 0,
    colour = "grey40",
    linewidth = 0.4
  ) +
  facet_grid(
    dimension ~ .,
    scales = "free_y",
    space = "free_y"
  ) +
  scale_fill_manual(values = dimension_colours) +
  labs(
    title = "B: First principal component loadings",
    x = "PC1 loading",
    y = NULL
  ) +
  theme_paper +
  theme(
    legend.position = "none",
    strip.text.y = element_text(
      angle = -90,
      face = "bold",
      size = 11
    ),
    axis.text.y = element_text(size = 11),
    panel.grid.major.y = element_blank(),
    panel.spacing = unit(0.6, "lines")
  )

# C: Correlations between SES dimensions

cor_matrix <- data %>%
  select(
    "Parental status" = parental_index,
    "Material resources" = material_index,
    "Cultural capital" = cultural_index
  ) %>%
  cor(use = "complete.obs")

cor_data <- as.data.frame(as.table(cor_matrix))

names(cor_data) <- c(
  "dimension1",
  "dimension2",
  "correlation"
)

p3 <- ggplot(
  cor_data,
  aes(
    x = dimension1,
    y = dimension2,
    fill = correlation
  )
) +
  geom_tile(
    colour = "white",
    linewidth = 1.2
  ) +
  geom_text(
    aes(
      label = sprintf("%.2f", correlation),
      colour = abs(correlation) > 0.65
    ),
    family = "serif",
    size = 5
  ) +
  scale_colour_manual(
    values = c(
      "FALSE" = "black",
      "TRUE" = "white"
    ),
    guide = "none"
  ) +
  scale_fill_gradient2(
    low = "#B65C5C",
    mid = "white",
    high = "#264D73",
    midpoint = 0,
    limits = c(-1, 1),
    name = "Pearson's r"
  ) +
  scale_y_discrete(
    limits = rev(rownames(cor_matrix))
  ) +
  coord_fixed() +
  labs(
    title = "C: Correlations between SES dimensions",
    x = NULL,
    y = NULL
  ) +
  theme_paper +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(
      angle = 20,
      hjust = 1,
      size = 11
    ),
    axis.text.y = element_text(size = 11),
    legend.position = "right",
    legend.key.height = unit(0.8, "cm"),
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 10)
  )

right_panel <- arrangeGrob(
  p2,
  p3,
  ncol = 1,
  heights = c(2.2, 1)
)

panel <- arrangeGrob(
  p1,
  right_panel,
  ncol = 2,
  widths = c(1.5, 1)
)

grid.newpage()
grid.draw(panel)

ggsave(
  filename = file.path(results_dir, "ses_variable_panel.png"),
  plot = panel,
  width = 22,
  height = 10,
  units = "in",
  dpi = 300,
  bg = "white"
)

#####################################
# Creating the network for each class
#####################################

# making the graph based on friendships
nodes <- data %>%
  transmute(
    test_id,
    name = trimws(as.character(id)),
    ses_index,
    gender,
    study_location
  ) %>%
  filter(!is.na(name), name != "") %>%
  distinct()

nominations <- data %>%
  dplyr::transmute(
    test_id = test_id,
    from = trimws(as.character(id)),
    to = as.character(friends)
  ) %>%
  dplyr::filter(!is.na(from), from != "", !is.na(to)) %>%
  tidyr::separate_rows(to, sep = "\\|") %>%
  dplyr::mutate(to = trimws(to)) %>%
  dplyr::filter(to != "", from != to) %>%
  dplyr::distinct()

# create one friendship network per class
friend_networks <- lapply(
  split(nodes, nodes$test_id),
  function(n) {
    
    test <- n$test_id[1]
    
    e <- nominations %>%
      dplyr::filter(test_id == test) %>%
      dplyr::select(from, to) %>%
      dplyr::semi_join(n, by = c("to" = "name"))
    
    graph_from_data_frame(
      d = e,
      directed = TRUE,
      vertices = n %>% dplyr::select(-test_id)
    )
  }
)

# plot a random class
png(
  filename = file.path(results_dir, "example_classroom_friendship_network.png"),
  width = 10,
  height = 10,
  units = "in",
  res = 300,
  bg = "white"
)
plot(
  friend_networks[[1]],
  layout = layout_with_fr,
  vertex.size = 15,
  vertex.label = NA,
  vertex.color = "steelblue",
  vertex.frame.color = NA,
  edge.color = "grey60",
  edge.arrow.size = 0.1,
  main = "Classroom friendship network"
)
dev.off()

###########################
# Class-level descriptives
###########################

network_stats <- bind_rows(
  lapply(friend_networks, function(g) {
    data.frame(
      mean_out_degree = mean(degree(g, mode = "out")),
      density = edge_density(g, loops = FALSE),
      reciprocity = reciprocity(g),
      transitivity = transitivity(g, type = "global")
    )
  }),
  .id = "test_id"
)

network_summary <- network_stats %>%
  pivot_longer(
    cols = -test_id,
    names_to = "measure",
    values_to = "value"
  ) %>%
  group_by(measure) %>%
  summarise(
    Mean = mean(value, na.rm = TRUE),
    Min = min(value, na.rm = TRUE),
    Max = max(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    .groups = "drop"
  ) %>%
  mutate(across(where(is.numeric), ~ round(.x, 3)))

network_summary

# plot the network summary statistics
table_data <- network_summary %>%
  mutate(
    measure = recode(
      measure,
      mean_out_degree = "Mean out-degree",
      density = "Density",
      reciprocity = "Reciprocity",
      transitivity = "Transitivity"
    ),
    measure = factor(
      measure,
      levels = c(
        "Mean out-degree",
        "Density",
        "Reciprocity",
        "Transitivity"
      )
    )
  ) %>%
  arrange(measure) %>%
  select(measure, Mean, Min, Max, SD) %>%
  mutate(across(where(is.numeric), ~ sprintf("%.3f", .x))) %>%
  rename(Measure = measure)

table_theme <- ttheme_minimal(
  base_size = 16,
  base_family = "serif",
  padding = unit(c(7, 12), "mm"),
  core = list(
    fg_params = list(col = "black"),
    bg_params = list(fill = "white", col = NA)
  ),
  colhead = list(
    fg_params = list(fontface = "bold", col = "black"),
    bg_params = list(fill = "white", col = NA)
  )
)

table_plot <- tableGrob(
  table_data,
  rows = NULL,
  theme = table_theme
)

table_plot <- gtable::gtable_add_grob(
  table_plot,
  grobs = segmentsGrob(
    x0 = unit(0, "npc"),
    x1 = unit(1, "npc"),
    y0 = unit(1, "npc"),
    y1 = unit(1, "npc"),
    gp = gpar(lwd = 2)
  ),
  t = 1, l = 1, r = ncol(table_plot)
)

table_plot <- gtable::gtable_add_grob(
  table_plot,
  grobs = segmentsGrob(
    x0 = unit(0, "npc"),
    x1 = unit(1, "npc"),
    y0 = unit(0, "npc"),
    y1 = unit(0, "npc"),
    gp = gpar(lwd = 1)
  ),
  t = 1, l = 1, r = ncol(table_plot)
)

table_plot <- gtable::gtable_add_grob(
  table_plot,
  grobs = segmentsGrob(
    x0 = unit(0, "npc"),
    x1 = unit(1, "npc"),
    y0 = unit(0, "npc"),
    y1 = unit(0, "npc"),
    gp = gpar(lwd = 2)
  ),
  t = nrow(table_plot), l = 1, r = ncol(table_plot)
)

grid.newpage()
grid.draw(table_plot)

ggplot2::ggsave(
  file.path(results_dir, "network_summary.png"),
  plot = table_plot,
  width = 10,
  height = 3.8,
  dpi = 300,
  bg = "white"
)

# plotting the ses characteristics of classrooms
p_ses <- data %>%
  filter(!is.na(ses_index)) %>%
  mutate(
    classroom = reorder(
      factor(test_id),
      ses_index,
      FUN = mean
    )
  ) %>%
  ggplot(aes(x = ses_index, y = classroom)) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_boxplot(
    fill = "#C6D6E5",
    colour = "#193B65",
    linewidth = 0.4,
    width = 0.65,
    outlier.size = 1,
    outlier.alpha = 0.5
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    colour = "#193B65",
    size = 2
  ) +
  labs(
    x = "Socioeconomic status (SES index)",
    y = "Classrooms ordered by mean SES"
  ) +
  theme_minimal(
    base_family = "serif",
    base_size = 16
  ) +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(colour = "black"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(
      fill = "white", colour = NA
    )
  )

p_ses

ggsave(
  file.path(results_dir, "classroom_ses_boxplots.png"),
  plot = p_ses,
  width = 9,
  height = 13,
  dpi = 300,
  bg = "white"
)

#####################################
# SES assortativity with null models
#####################################

#   permutation: shuffle SES among students, keep the network fixed
#      -> "is there more SES-sorting than chance, given this network?"

n_perm <- 1000

set.seed(42)
assortativity_results <- bind_rows(
  lapply(friend_networks, function(g) {
    
    ses <- V(g)$ses_index
    
    observed <- assortativity(
      g, ses, directed = TRUE
    )
    
    null_values <- replicate(n_perm, {
      assortativity(
        g, sample(ses), directed = TRUE
      )
    })
    
    data.frame(
      observed = observed,
      null_mean = mean(null_values),
      null_sd = sd(null_values),
      null_lower = quantile(null_values, 0.05),
      null_upper = quantile(null_values, 0.95),
      effect_size = observed - mean(null_values),
      z_score = (observed - mean(null_values)) /
        sd(null_values),
      p_value = (1 + sum(null_values >= observed)) /
        (n_perm + 1)
    )
  }),
  .id = "test_id"
) %>%
  mutate( 
    significant = p_value < 0.05
  )

table(assortativity_results$significant)

# plot the results
plot_data <- assortativity_results %>%
  arrange(observed) %>%
  mutate(
    classroom = row_number(),
    significance = if_else(
      significant,
      "Significant",
      "Not significant"
    )
  )

p_assortativity <- ggplot(
  plot_data,
  aes(y = classroom)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_segment(
    aes(
      x = null_lower,
      xend = null_upper,
      yend = classroom
    ),
    colour = "grey70",
    linewidth = 1.1
  ) +
  geom_point(
    aes(x = null_mean),
    colour = "grey50",
    size = 1.8
  ) +
  geom_point(
    aes(x = observed, colour = significance),
    size = 2.8
  ) +
  scale_colour_manual(
    values = c(
      "Not significant" = "#193B65",
      "Significant" = "#B94A48"
    )
  ) +
  labs(
    x = "SES assortativity",
    y = "Classrooms ordered by observed assortativity",
    colour = NULL
  ) +
  theme_minimal(
    base_family = "serif",
    base_size = 16
  ) +
  theme(
    legend.position = "top",
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(colour = "black"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    plot.background = element_rect(
      fill = "white", colour = NA
    )
  )

p_assortativity

ggsave(
  file.path(results_dir, "classroom_ses_assortativity.png"),
  plot = p_assortativity,
  width = 9,
  height = 13,
  dpi = 300,
  bg = "white"
)

#######################################
# SES assortativity and settlement type
#######################################

assortativity_results$test_id <- as.character(assortativity_results$test_id)
nodes$test_id <- as.character(nodes$test_id)

assortativity_results %>%
  left_join(
    nodes %>% distinct(test_id, study_location),
    by = "test_id"
  ) %>%
  group_by(study_location) %>%
  summarise(
    n_classes = n(),
    n_significant = sum(significant),
    pct_significant = 100 * mean(significant),
    mean_assortativity = mean(observed),
    .groups = "drop"
  )


#######
# Descriptives
#######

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

#######
# ERGM
#######

# ergm requires network objects
ergm_networks <- lapply(friend_networks, function(g) {
  
  adj <- as.matrix(igraph::as_adjacency_matrix(g))
  
  net <- network::as.network(
    adj,
    directed = TRUE,
    loops = FALSE
  )
  
  net
})

###############################
# Model 1: edges, mutual, gwesp

decays <- c(0.1, 0.2, 0.3)

timeout_seconds <- 90

n_classes <- length(ergm_networks)

model1_grid <- list()
gof_grid <- list()
results <- list()


# Model estimation

fit_model <- function(net, decay, seed) {
  
  library(ergm)
  
  set.seed(seed)
  
  force(net)
  force(decay)
  
  withCallingHandlers(
    ergm(
      net ~ edges +
        mutual +
        gwesp(decay, fixed = TRUE),
      control = control.ergm(MCMLE.maxit = 20),
      eval.loglik = TRUE
    ),
    warning = function(w) {
      if (grepl("did not converge", conditionMessage(w),
                ignore.case = TRUE)) {
        stop(conditionMessage(w))
      }
    },
    message = function(m) {
      if (grepl("estimation did not converge after",
                conditionMessage(m), ignore.case = TRUE)) {
        stop(conditionMessage(m))
      }
    }
  )
}


# Goodness of fit

fit_gof <- function(fit, seed) {
  
  library(ergm)
  
  set.seed(seed)
  
  gof(
    fit,
    GOF = ~ idegree + odegree + espartners + distance,
    control = control.gof.ergm(nsim = 50)
  )
}


# Run a function with a timeout

run_with_timeout <- function(fun, args, timeout) {
  
  tryCatch(
    list(
      result = callr::r(
        func = fun,
        args = args,
        timeout = timeout,
        show = TRUE
      ),
      timed_out = FALSE
    ),
    error = function(e) {
      
      timed_out <- inherits(
        e,
        c("callr_timeout_error",
          "system_command_timeout_error")
      ) || grepl(
        "timed out|timeout",
        conditionMessage(e),
        ignore.case = TRUE
      )
      
      if (timed_out) {
        message("TIMEOUT: moving on.")
      } else {
        message("Failed: ", conditionMessage(e))
      }
      
      list(
        result = NULL,
        timed_out = timed_out
      )
    }
  )
}


# GOF score

gof_score <- function(gof_object, statistic) {
  
  observed <- gof_object[[paste0("pobs.", statistic)]]
  simulated <- gof_object[[paste0("psim.", statistic)]]
  
  if (is.null(observed) || is.null(simulated)) {
    return(NA_real_)
  }
  
  0.5 * sum(abs(observed - colMeans(simulated)))
}


# Run models for all decay values

for (decay in decays) {
  
  key <- as.character(decay)
  
  model1_grid[[key]] <- setNames(
    vector("list", n_classes),
    names(ergm_networks)
  )
  
  gof_grid[[key]] <- model1_grid[[key]]
  
  for (i in seq_along(ergm_networks)) {
    
    class_id <- names(ergm_networks)[i]
    
    cat("\n====================================\n")
    cat("GWESP decay:", decay, "\n")
    cat("Classroom:", i, "/", n_classes,
        "- ID:", class_id, "\n")
    cat("====================================\n")
    
    start_time <- Sys.time()
    
    
    # Estimate model with timeout
    
    fit_result <- run_with_timeout(
      fun = fit_model,
      args = list(
        net = ergm_networks[[i]],
        decay = decay,
        seed = 42 + i
      ),
      timeout = timeout_seconds
    )
    
    fit <- fit_result$result
    fit_timeout <- fit_result$timed_out
    
    model1_grid[[key]][i] <- list(fit)
    
    converged <- !is.null(fit) && !isTRUE(fit$failure)
    
    extreme <- NA
    invalid_se <- NA
    
    aic <- bic <- NA_real_
    
    gof_in <- gof_out <- gof_esp <- gof_dist <- NA_real_
    
    gof_timeout <- FALSE
    
    
    if (converged) {
      
      coefficients <- summary(fit)$coefficients
      
      extreme <- any(
        !is.finite(coef(fit)) | abs(coef(fit)) > 10
      )
      
      invalid_se <- any(
        !is.finite(coefficients[, "Std. Error"]) |
          coefficients[, "Std. Error"] <= 0
      )
      
      aic <- tryCatch(
        AIC(fit),
        error = function(e) NA_real_
      )
      
      bic <- tryCatch(
        BIC(fit),
        error = function(e) NA_real_
      )
      
      
      if (!extreme && !invalid_se) {
        
        # Calculate remaining time for GOF
        
        elapsed <- as.numeric(
          difftime(Sys.time(), start_time, units = "secs")
        )
        
        remaining_time <- timeout_seconds - elapsed
        
        
        if (remaining_time > 0) {
          
          cat(
            "\nCalculating goodness of fit.",
            "\nRemaining time:", round(remaining_time, 1),
            "seconds\n"
          )
          
          gof_output <- run_with_timeout(
            fun = fit_gof,
            args = list(
              fit = fit,
              seed = 1000 + i
            ),
            timeout = remaining_time
          )
          
          gof_result <- gof_output$result
          gof_timeout <- gof_output$timed_out
          
          gof_grid[[key]][i] <- list(gof_result)
          
          
          if (!is.null(gof_result)) {
            
            gof_in <- gof_score(gof_result, "ideg")
            gof_out <- gof_score(gof_result, "odeg")
            gof_esp <- gof_score(gof_result, "espart")
            gof_dist <- gof_score(gof_result, "dist")
            
          }
          
        } else {
          
          gof_timeout <- TRUE
          
          message("No remaining time for GOF.")
          
        }
      }
    }
    
    
    # Store results
    
    results[[length(results) + 1]] <- data.frame(
      test_id = class_id,
      decay = decay,
      converged = converged,
      fit_timeout = fit_timeout,
      gof_timeout = gof_timeout,
      extreme = extreme,
      invalid_se = invalid_se,
      AIC = aic,
      BIC = bic,
      gof_in = gof_in,
      gof_out = gof_out,
      gof_esp = gof_esp,
      gof_dist = gof_dist,
      gof_total = mean(
        c(gof_in, gof_out, gof_esp, gof_dist)
      ),
      time_seconds = as.numeric(
        difftime(Sys.time(), start_time, units = "secs")
      )
    )
    
    
    current_results <- bind_rows(results) %>%
      filter(.data$decay == .env$decay)
    
    
    # Progress report
    
    cat(
      "\nCompleted:", i, "/", n_classes,
      "| Converged:", sum(current_results$converged),
      "| Failed:", sum(!current_results$converged),
      "| Fit timeouts:", sum(current_results$fit_timeout),
      "| GOF timeouts:", sum(current_results$gof_timeout),
      "| Extreme:", sum(current_results$extreme, na.rm = TRUE),
      "| Remaining:", n_classes - i,
      "\n"
    )
    
    
    # Save after each classroom
    
    saveRDS(
      list(
        models = model1_grid[[key]],
        gof = gof_grid[[key]],
        results = current_results
      ),
      paste0("model1_decay_", decay, ".rds")
    )
  }
}


# Combine results

decay_results <- bind_rows(results)

saveRDS(decay_results, "decay_results.rds")

# compare convergence

decay_comparison <- decay_results %>%
  group_by(decay) %>%
  summarise(
    n_classes = n(),
    n_converged = sum(converged),
    n_failed = sum(!converged),
    n_fit_timeout = sum(fit_timeout),
    n_gof_timeout = sum(gof_timeout),
    n_extreme = sum(extreme, na.rm = TRUE),
    n_invalid_se = sum(invalid_se, na.rm = TRUE),
    n_stable = sum(
      converged & !extreme & !invalid_se,
      na.rm = TRUE
    ),
    n_gof = sum(is.finite(gof_total)),
    time_minutes = sum(time_seconds) / 60,
    .groups = "drop"
  )

print(decay_comparison, width = Inf)

# compare goodness of fit, AIC and BIC

decay_matched <- decay_results %>%
  filter(
    converged,
    !extreme,
    !invalid_se,
    is.finite(gof_total),
    is.finite(AIC),
    is.finite(BIC)
  ) %>%
  group_by(test_id) %>%
  filter(n_distinct(decay) == length(decays)) %>%
  mutate(
    delta_AIC = AIC - min(AIC),
    delta_BIC = BIC - min(BIC),
    delta_gof = gof_total - min(gof_total)
  ) %>%
  ungroup()

fit_comparison <- decay_matched %>%
  group_by(decay) %>%
  summarise(
    n_classes = n(),
    mean_delta_AIC = mean(delta_AIC),
    mean_delta_BIC = mean(delta_BIC),
    mean_gof_in = mean(gof_in),
    mean_gof_out = mean(gof_out),
    mean_gof_esp = mean(gof_esp),
    mean_gof_dist = mean(gof_dist),
    mean_gof_total = mean(gof_total),
    .groups = "drop"
  )

print(fit_comparison, width = Inf)

decay_table <- decay_comparison %>%
  select(decay, n_converged, n_failed) %>%
  left_join(
    fit_comparison %>%
      select(decay, mean_gof_total),
    by = "decay"
  ) %>%
  mutate(
    mean_gof_total = round(mean_gof_total, 3)
  ) %>%
  rename(
    "GWESP decay" = decay,
    "Converged" = n_converged,
    "Failed" = n_failed,
    "Overall GOF" = mean_gof_total
  )

decay_table

table_plot <- tableGrob(
  decay_table,
  rows = NULL,
  theme = ttheme_minimal(
    base_family = "serif",
    base_size = 16,
    padding = unit(c(5, 10), "mm")
  )
)

ggsave(
  filename = file.path(results_dir, "gwesp_decay_comparison.png"),
  plot = table_plot,
  width = 8,
  height = 3,
  dpi = 300,
  bg = "white"
)

# coefficients

model1_all <- model1_grid[["0.1"]]
model1_results <- bind_rows(
  lapply(model1_all, function(m) {
    
    if (is.null(m)) return(NULL)
    
    results <- as.data.frame(summary(m)$coefficients)
    results$term <- rownames(results)
    
    results
  }),
  .id = "test_id"
)

model1_results

model1_results %>%
  filter(abs(Estimate) > 10)

stable_classes <- decay_results %>%
  filter(
    decay == 0.1,
    converged,
    !extreme,
    !invalid_se
  ) %>%
  pull(test_id)

model1_results_clean <- model1_results %>%
  filter(test_id %in% stable_classes)

model1_summary <- model1_results_clean %>%
  group_by(term) %>%
  summarise(
    n_classes = n(),
    mean_estimate = mean(Estimate),
    median_estimate = median(Estimate),
    min_estimate = min(Estimate),
    max_estimate = max(Estimate),
    sd_estimate = sd(Estimate),
    n_positive = sum(Estimate > 0),
    n_negative = sum(Estimate < 0),
    n_significant = sum(`Pr(>|z|)` < 0.05, na.rm = TRUE),
    .groups = "drop"
  )

print(model1_summary, width = Inf)

plot_data <- model1_results_clean %>%
  mutate(
    term = factor(
      term,
      levels = c(
        "edges",
        "mutual",
        "gwesp.OTP.fixed.0.1"
      ),
      labels = c(
        "A. Edges",
        "B. Reciprocity",
        "C. Triadic closure"
      )
    ),
    lower = Estimate - 1.96 * `Std. Error`,
    upper = Estimate + 1.96 * `Std. Error`,
    significance = if_else(
      `Pr(>|z|)` < 0.05,
      "Significant",
      "Not significant"
    )
  ) %>%
  group_by(term) %>%
  arrange(Estimate, .by_group = TRUE) %>%
  mutate(classroom = row_number()) %>%
  ungroup()

p_model1 <- ggplot(
  plot_data,
  aes(y = classroom, x = Estimate, colour = significance)
) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_segment(
    aes(x = lower, xend = upper, yend = classroom),
    linewidth = 0.6,
    alpha = 0.7
  ) +
  geom_point(size = 2) +
  facet_wrap(
    ~ term,
    scales = "free_x",
    nrow = 1
  ) +
  scale_colour_manual(
    values = c(
      "Significant" = "#193B65",
      "Not significant" = "#B94A48"
    )
  ) +
  labs(
    x = "Estimated ERGM coefficient",
    y = "Classrooms ordered by coefficient size",
    colour = NULL
  ) +
  theme_minimal(base_family = "serif", base_size = 16) +
  theme(
    legend.position = "top",
    strip.text = element_text(face = "bold", size = 17),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.x = element_text(colour = "black"),
    panel.grid.major.y = element_blank(),
    panel.grid.minor = element_blank(),
    panel.spacing = unit(1.5, "cm"),
    plot.background = element_rect(fill = "white", colour = NA)
  )

p_model1

ggsave(
  filename = file.path(results_dir, "model1_coefficients.png"),
  plot = p_model1,
  width = 15,
  height = 10,
  dpi = 300,
  bg = "white"
)

##########################################################
# ERGM Model 2 adding SES and gender to the baseline model

ergm_networks_attr <- lapply(friend_networks, function(g) {
  
  # adjacency matrix (1 = student i nominated student j)
  adj <- as.matrix(igraph::as_adjacency_matrix(g))
  
  
  net <- network::as.network(adj, directed = TRUE, loops = FALSE)
  
  # attach the node attributes.
  
  net %v% "ses_index" <- V(g)$ses_index
  net %v% "gender"    <- V(g)$gender
  
  net
})

#Helper functions
#---------------------------------------------------------------



fit_ergm_model <- function(net, model, seed) {
  
  set.seed(seed)
  
  # Model 3 only: stop this attempt after 90 seconds
  if (model == 3) setTimeLimit(elapsed = 90, transient = TRUE)
  
  res <- tryCatch({
    
    if (model == 2) {
      
      ergm(
        net ~ edges +                         # baseline tie probability (density)
          mutual +                            # reciprocity: mutual nominations
          gwesp(0.1, fixed = TRUE) +          # triadic closure (decay fixed at 0.1)
          nodeocov("ses_index") +             # sender effect of SES (nominates more?)
          nodeicov("ses_index") +             # receiver effect of SES (nominated more?)
          nodeofactor("gender") +             # sender effect of gender
          nodeifactor("gender") +             # receiver effect of gender
          nodematch("gender")                 # gender homophily (same-gender ties)
      )
      
    } else {
      
      # Model 3: Model 2 plus the absolute SES difference
      ergm(
        net ~ edges +
          mutual +
          gwesp(0.1, fixed = TRUE) +
          nodeocov("ses_index") +
          nodeicov("ses_index") +
          nodeofactor("gender") +
          nodeifactor("gender") +
          nodematch("gender") +
          absdiff("ses_index"),               # absolute SES difference (SES homophily)
        # maximum number of iterations: 20 instead of 60
        control = control.ergm(MCMLE.maxit = 20)
      )
    }
    
  }, error = function(e) NULL)
  
  # remove the time limit again
  setTimeLimit(elapsed = Inf, transient = TRUE)
  
  res
}

fit_all <- function(nets, model) {
  
  # first attempt for every classroom
  models <- lapply(nets, fit_ergm_model, model = model, seed = 42)
  
  # retry the failed ones with other seeds
  for (s in c(123, 2024)) {
    
    failed <- names(models)[sapply(models, is.null)]
    
    for (i in failed) {
      
      models[i] <- list(fit_ergm_model(nets[[i]], model = model, seed = s))
    }
  }
  
  models
}

# (c) Collect the coefficient tables of all fitted models into one table

extract_coefs <- function(models) {
  
  bind_rows(
    lapply(models, function(m) {
      
      # skip classrooms where no model could be fitted
      if (is.null(m)) return(NULL)
      
      res <- as.data.frame(summary(m)$coefficients)
      res$term <- rownames(res)
      
      # skip models where a standard error could not be computed
      
      if (any(is.na(res$`Std. Error`))) return(NULL)
      
      res
    }),
    .id = "test_id"      # classroom identifier
  )
}

summarise_ergm <- function(results) {
  
  results %>%
    group_by(term) %>%
    summarise(
      n_classes       = n(),
      median_estimate = median(Estimate),
      mean_estimate   = mean(Estimate),
      sd_estimate     = sd(Estimate),
      n_positive      = sum(Estimate > 0),
      n_negative      = sum(Estimate < 0),
      n_sig_positive  = sum(`Pr(>|z|)` < 0.05 & Estimate > 0),
      n_sig_negative  = sum(`Pr(>|z|)` < 0.05 & Estimate < 0),
      .groups = "drop"
    )
}


#---------------------------------------------------------------
#Model 2 (GWESP decay 0.1)
#---------------------------------------------------------------

model2_all <- fit_all(ergm_networks_attr, model = 2)
saveRDS(model2_all, "model2_all_decay01.rds")

sum(!sapply(model2_all, is.null))

model2_results <- extract_coefs(model2_all)
n_distinct(model2_results$test_id)

model2_summary <- summarise_ergm(model2_results)
print(model2_summary, width = Inf)

#---------------------------------------------------------------
# Figure: distribution of the Model 2 coefficients across classrooms
# (GWESP decay 0.1)
#---------------------------------------------------------------

# order and readable names of the terms
term_labels <- c(
  "edges"                   = "Edges",
  "mutual"                  = "Reciprocity",
  "gwesp.OTP.fixed.0.1"     = "Triadic closure",
  "nodematch.gender"        = "Gender homophily",
  "nodeocov.ses_index"      = "SES: sender",
  "nodeicov.ses_index"      = "SES: receiver",
  "nodeofactor.gender.male" = "Gender (male): sender",
  "nodeifactor.gender.male" = "Gender (male): receiver"
)

model2_plot_data <- model2_results %>%
  mutate(
    # significant at the 5% level or not (shown by the shape of the points)
    significant = ifelse(`Pr(>|z|)` < 0.05,
                         "Significant (p < 0.05)", "Not significant"),
    # readable panel titles
    term = factor(term, levels = names(term_labels),
                  labels = unname(term_labels))
  )

# check: should print 0 (otherwise a term name above does not match the output)
sum(is.na(model2_plot_data$term))

p_m2 <- ggplot(model2_plot_data, aes(x = term, y = Estimate)) +
  # dashed line at 0 = no effect
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  # box = middle 50% of the classrooms, line inside = median
  geom_boxplot(
    fill = "#C6D6E5",
    colour = "#193B65",
    outlier.shape = NA
  ) +
  # every classroom as a point (filled = significant, open = not significant)
  geom_jitter(
    aes(shape = significant),
    width = 0.12,
    height = 0,
    alpha = 0.6,
    colour = "#193B65"
  ) +
  scale_shape_manual(
    values = c("Significant (p < 0.05)" = 16, "Not significant" = 1)
  ) +
  # one panel per term, each with its own vertical axis
  facet_wrap(~ term, scales = "free", ncol = 4) +
  labs(
    x = NULL,
    y = "Estimated ERGM coefficient",
    shape = NULL
  ) +
  theme_minimal(base_family = "serif", base_size = 16) +
  theme(
    legend.position = "top",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

p_m2

ggsave("ergm_model2_coefficients.png", plot = p_m2,
       width = 14, height = 8, dpi = 300, bg = "white")

#---------------------------------------------------------------
#Model 3 (GWESP decay 0.1, 90-second limit per attempt)
#---------------------------------------------------------------

model3_all <- fit_all(ergm_networks_attr, model = 3)
saveRDS(model3_all, "model3_all.rds")

sum(!sapply(model3_all, is.null))

model3_results <- extract_coefs(model3_all)
n_distinct(model3_results$test_id)

model3_summary <- summarise_ergm(model3_results)
print(model3_summary, width = Inf)

#---------------------------------------------------------------
# Figure: distribution of the Model 3 coefficients across classrooms
#---------------------------------------------------------------

# order and readable names of the terms
term_labels3 <- c(
  "edges"                   = "Edges",
  "mutual"                  = "Reciprocity",
  "gwesp.OTP.fixed.0.1"     = "Triadic closure",
  "nodematch.gender"        = "Gender homophily",
  "nodeocov.ses_index"      = "SES: sender",
  "nodeicov.ses_index"      = "SES: receiver",
  "nodeofactor.gender.male" = "Gender (male): sender",
  "nodeifactor.gender.male" = "Gender (male): receiver",
  "absdiff.ses_index"       = "SES difference (homophily)"
)

model3_plot_data <- model3_results %>%
  mutate(
    # significant at the 5% level or not (shown by the shape of the points)
    significant = ifelse(`Pr(>|z|)` < 0.05,
                         "Significant (p < 0.05)", "Not significant"),
    # readable panel titles
    term = factor(term, levels = names(term_labels3),
                  labels = unname(term_labels3))
  )

# check: should print 0 (otherwise a term name above does not match the output)
sum(is.na(model3_plot_data$term))

p_m3 <- ggplot(model3_plot_data, aes(x = term, y = Estimate)) +
  # dashed line at 0 = no effect
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  # box = middle 50% of the classrooms, line inside = median
  geom_boxplot(
    fill = "#C6D6E5",
    colour = "#193B65",
    outlier.shape = NA
  ) +
  # every classroom as a point (filled = significant, open = not significant)
  geom_jitter(
    aes(shape = significant),
    width = 0.12,
    height = 0,
    alpha = 0.6,
    colour = "#193B65"
  ) +
  scale_shape_manual(
    values = c("Significant (p < 0.05)" = 16, "Not significant" = 1)
  ) +
  # one panel per term, each with its own vertical axis
  facet_wrap(~ term, scales = "free", ncol = 3) +
  labs(
    x = NULL,
    y = "Estimated ERGM coefficient",
    shape = NULL
  ) +
  theme_minimal(base_family = "serif", base_size = 16) +
  theme(
    legend.position = "top",
    axis.text.x = element_blank(),
    axis.ticks.x = element_blank()
  )

p_m3

ggsave("ergm_model3_coefficients.png", plot = p_m3,
       width = 12, height = 10, dpi = 300, bg = "white")

#extra plots


plot_ergm_caterpillar <- function(results_df, term_map, ncol_grid = 3) {
  
  plot_df <- results_df %>%
    filter(term %in% names(term_map)) %>%
    mutate(
      
      ci_lower = Estimate - 1.96 * `Std. Error`,
      ci_upper = Estimate + 1.96 * `Std. Error`,
      
      sig_cat = case_when(
        `Pr(>|z|)` < 0.05 & Estimate > 0 ~ "Significantly positive",
        `Pr(>|z|)` < 0.05 & Estimate < 0 ~ "Significantly negative",
        TRUE ~ "Not significant"
      ),
      sig_cat = factor(
        sig_cat,
        levels = c("Not significant", "Significantly negative", "Significantly positive")
      ),
      term_label = factor(term, levels = names(term_map), labels = unname(term_map))
    ) %>%
    
    group_by(term_label) %>%
    arrange(Estimate, .by_group = TRUE) %>%
    mutate(rank = row_number()) %>%
    ungroup()
  
  ggplot(plot_df, aes(x = Estimate, y = rank)) +
    
    geom_vline(
      xintercept = 0,
      linetype = "dashed",
      colour = "grey45",
      linewidth = 0.5
    ) +
    
    geom_segment(
      aes(x = ci_lower, xend = ci_upper, yend = rank),
      colour = "grey75",
      linewidth = 0.45
    ) +
    
    geom_point(
      aes(colour = sig_cat),
      size = 1.6
    ) +
    scale_colour_manual(
      values = c(
        "Not significant"        = "grey45",
        "Significantly negative" = "#B94A48",
        "Significantly positive" = "#193B65"
      ),
      drop = FALSE
    ) +
    facet_wrap(~ term_label, scales = "free_x", ncol = ncol_grid) +
    labs(
      x = "ERGM coefficient (log-odds)",
      y = "Classrooms ordered by estimate",
      colour = NULL
    ) +
    theme_minimal(base_family = "serif", base_size = 15) +
    theme(
      legend.position = "top",
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      panel.grid.major.y = element_blank(),
      panel.grid.minor = element_blank(),
      strip.text = element_text(face = "bold", size = 13),
      plot.background = element_rect(fill = "white", colour = NA)
    )
}

new_terms_m2 <- c(
  "nodematch.gender"        = "Gender homophily",
  "nodeocov.ses_index"      = "SES: sender effect",
  "nodeicov.ses_index"      = "SES: receiver effect",
  "nodeofactor.gender.male" = "Gender (male): sender effect",
  "nodeifactor.gender.male" = "Gender (male): receiver effect"
)

p_fz_model2 <- plot_ergm_caterpillar(model2_results, new_terms_m2, ncol_grid = 3)
p_fz_model2

ggsave("figure_FZ_model2_new_vars.png", plot = p_fz_model2,
       width = 13, height = 7.5, dpi = 300, bg = "white")

#
new_term_m3_only <- c(
  "absdiff.ses_index" = "SES difference (homophily)"
)

p_fz_model3_only <- plot_ergm_caterpillar(model3_results, new_term_m3_only, ncol_grid = 1)
p_fz_model3_only

ggsave("figure_FZ_model3_absdiff_only.png", plot = p_fz_model3_only,
       width = 7, height = 6.5, dpi = 300, bg = "white")


new_terms_m3_all6 <- c(
  "absdiff.ses_index"       = "SES difference (homophily)",
  "nodematch.gender"        = "Gender homophily",
  "nodeocov.ses_index"      = "SES: sender effect",
  "nodeicov.ses_index"      = "SES: receiver effect",
  "nodeofactor.gender.male" = "Gender (male): sender effect",
  "nodeifactor.gender.male" = "Gender (male): receiver effect"
)

p_fz_model3_6panel <- plot_ergm_caterpillar(model3_results, new_terms_m3_all6, ncol_grid = 3)
p_fz_model3_6panel

ggsave("figure_FZ_model3_6panels.png", plot = p_fz_model3_6panel,
       width = 13, height = 7.5, dpi = 300, bg = "white")

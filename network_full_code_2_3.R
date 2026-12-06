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

rm(list = ls())
#setwd("C:/Users/Schen/Documents/SDS_26_27/network/group_work")
#setwd("C:/Users/erdelyi.zsofia/OneDrive - Corvinus University of Budapest/Network Science/group project/network_homework")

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
  filename = "ses_variable_panel.png",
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
  "network_summary.png",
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
  "classroom_ses_boxplots.png",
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
  "classroom_ses_assortativity.png",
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

# Model 1: edges, mutual, gwesp

set.seed(42)

model1_all <- lapply(ergm_networks, function(net) {
  
  tryCatch(
    ergm(
      net ~ edges +
        mutual +
        gwesp(0.25, fixed = TRUE)
    ),
    error = function(e) NULL
  )
  
})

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

# only 42 classes converge we have to do something with this

failed_classes <- names(model1_all)[
  sapply(model1_all, is.null)
]

set.seed(123)

for (i in failed_classes) {
  
  model1_all[i] <- list(
    tryCatch(
      ergm(
        ergm_networks[[i]] ~
          edges +
          mutual +
          gwesp(0.25, fixed = TRUE)
      ),
      error = function(e) {
        message(i, ": ", conditionMessage(e))
        NULL
      }
    )
  )
}

model1_results <- bind_rows(
  lapply(model1_all, function(m) {
    
    if (is.null(m)) return(NULL)
    
    results <- as.data.frame(summary(m)$coefficients)
    results$term <- rownames(results)
    
    results
  }),
  .id = "test_id"
)

model1_summary <- model1_results %>%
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
    n_significant = sum(`Pr(>|z|)` < 0.05),
    .groups = "drop"
  )

print(model1_summary, width = Inf)

## plot showing the coefficient distributions

ggplot(model1_results, aes(x = term, y = Estimate)) +
  geom_hline(
    yintercept = 0,
    linetype = "dashed",
    colour = "grey50"
  ) +
  geom_boxplot(
    fill = "#C6D6E5",
    colour = "#193B65",
    outlier.shape = NA
  ) +
  geom_jitter(
    width = 0.12,
    alpha = 0.6,
    colour = "#193B65"
  ) +
  scale_x_discrete(
    labels = c(
      "edges" = "Edges",
      "mutual" = "Reciprocity",
      "gwesp.OTP.fixed.0.25" = "Triadic closure"
    )
  ) +
  labs(
    x = NULL,
    y = "Estimated ERGM coefficient"
  ) +
  theme_minimal(base_family = "serif", base_size = 16)

saveRDS(model1_all, "model1_all.rds")

# something is off w one class

model1_outliers <- model1_results %>%
  group_by(term) %>%
  mutate(
    lower = quantile(Estimate, 0.25) - 1.5 * IQR(Estimate),
    upper = quantile(Estimate, 0.75) + 1.5 * IQR(Estimate),
    outlier = Estimate < lower | Estimate > upper
  ) %>%
  ungroup() %>%
  filter(outlier)

model1_outliers

outlier_classes <- unique(model1_outliers$test_id)

model1_results %>%
  filter(test_id %in% outlier_classes) %>%
  arrange(test_id, term)

g <- friend_networks[["16243"]]

set.seed(42)

plot(
  g,
  layout = igraph::layout_with_fr(g),
  vertex.size = 12,
  vertex.label = NA,
  vertex.color = "steelblue",
  vertex.frame.color = NA,
  edge.color = "grey60",
  edge.arrow.size = 0.3,
  main = "Classroom 16243"
)

################################################################
# ERGM Model 2 adding SES and gender to the baseline model


# Model 2 = Model 1 (edges, mutual, gwesp)
#           + sender and receiver effects of SES and gender
#           + gender homophily


#Check the variables
#---------------------------------------------------------------

# How is gender coded, and are there missing values
# (ERGM needs a complete attribute for every student)
table(data$gender, useNA = "ifany")

# SES index should be centered around 0 (standardized) and have no NAs
summary(data$ses_index)


#Build network objects that carry the node attributes
#---------------------------------------------------------------

# Our earlier 'ergm_networks' contain only the ties, not the students'
# SES or gender. Here we create a new list in which every network also
# stores these attributes

ergm_networks_attr <- lapply(friend_networks, function(g) {
  
  # adjacency matrix (1 = student i nominated student j)
  adj <- as.matrix(igraph::as_adjacency_matrix(g))
  
 
  net <- network::as.network(adj, directed = TRUE, loops = FALSE)
  
  # attach the node attributes.
  
  net %v% "ses_index" <- V(g)$ses_index
  net %v% "gender"    <- V(g)$gender
  
  net
})

# check 1: same number of ties in the igraph and network objects

all(sapply(names(friend_networks), function(i) {
  network::network.edgecount(ergm_networks_attr[[i]]) ==
    igraph::ecount(friend_networks[[i]])
}))

# check 2: each student has the same number of outgoing ties

all(sapply(names(friend_networks), function(i) {
  out_net <- rowSums(as.matrix(ergm_networks_attr[[i]]))
  out_ig  <- igraph::degree(friend_networks[[i]], mode = "out")
  all(unname(out_net) == unname(out_ig))
}))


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

# (b) Fit the chosen model for all classrooms.
#     First try with seed 42; classrooms that fail are re-estimated with
#     seed 123, and if they still fail, with seed 2024.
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

# (d) Summarise each term across classrooms: how many classrooms,
#     typical size of the coefficient, and how many are positive /
#     negative / significant at the 5% level.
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
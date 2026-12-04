library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)
library(tidyr)
library(igraph)
library(purrr)
library(readr)
library(tibble)

rm(list = ls())
#setwd("C:/Users/Schen/Documents/SDS_26_27/network/group_work")
setwd("C:/Users/erdelyi.zsofia/OneDrive - Corvinus University of Budapest/Network Science/group project/network_homework")

data <- read_excel("olv_kut_vegleges.xlsx")

new_names <- c("outside", "friends", "cool", "organize", "help", "leader",
               "clever", "talent", "readers", "dislike", "like")
print(names(data)[8:18])          # <- verify before renaming
names(data)[8:18] <- new_names

##################################
# Making the background variable
##################################

# parents' social-economic status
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
data <- data %>% mutate(
    computer = q2_1,
    bathrooms = q2_2,
    own_room    = as.integer(str_detect(q3_1, "(^|\\|)1(\\||$)")),
    own_desk    = as.integer(str_detect(q3_1, "(^|\\|)2(\\||$)")),
    quiet_place = as.integer(str_detect(q3_1, "(^|\\|)3(\\||$)"))
  )

# cultural capital
data <- data %>%
  mutate(
    novels     = as.integer(str_detect(q3_1, "(^|\\|)4(\\||$)")),
    poetry     = as.integer(str_detect(q3_1, "(^|\\|)5(\\||$)")),
    nonfiction = as.integer(str_detect(q3_1, "(^|\\|)6(\\||$)")),
    comics     = as.integer(str_detect(q3_1, "(^|\\|)7(\\||$)")),
    dictionary = as.integer(str_detect(q3_1, "(^|\\|)8(\\||$)")),
    book_diversity = novels + poetry + nonfiction + comics + dictionary,

    mother_reads       = as.integer(q1_9 <= 2),
    father_reads       = as.integer(q1_10 <= 2),
    reading_discussion = as.integer(q3_2 <= 2),
    medium_library     = as.integer(q3_3 >= 3),
    large_library      = as.integer(q3_3 >= 4)
  )

#three Principal Component Analysis
parental_vars <- c("mother_secondary", "mother_tertiary", "mother_employed", "mother_white_collar", 
                    "father_secondary", "father_tertiary", "father_employed", "father_white_collar")

material_vars <- c(
"computer", "bathrooms", "own_room", "own_desk", "quiet_place")

cultural_vars <- c("mother_reads", "father_reads", "book_diversity", "reading_discussion", "medium_library", "large_library")

ses_vars <- c(parental_vars, material_vars, cultural_vars)
max_missing <- 4

data <- data %>%
  mutate(n_ses_missing = rowSums(is.na(across(all_of(ses_vars)))))
print(table(data$n_ses_missing))

data <- data %>%
  mutate(
    ses_imputed = n_ses_missing > 0 & n_ses_missing <= max_missing,
    across(all_of(ses_vars),
           ~ ifelse(is.na(.x) & n_ses_missing <= max_missing,
                    median(.x, na.rm = TRUE), .x))
  )

ses_ok <- data$n_ses_missing <= max_missing
cat("Students with SES index:", sum(ses_ok), "of", nrow(data), "\n")

pca_input    <- data[ses_ok, ]
pca_parental <- prcomp(pca_input[, parental_vars], center = TRUE, scale. = TRUE)
pca_material <- prcomp(pca_input[, material_vars], center = TRUE, scale. = TRUE)
pca_cultural <- prcomp(pca_input[, cultural_vars], center = TRUE, scale. = TRUE)

pca_parental$rotation[, 1]
pca_material$rotation[, 1]
pca_cultural$rotation[, 1]
summary(pca_parental)$importance[2, 1]   # share of variance on PC1
summary(pca_material)$importance[2, 1]
summary(pca_cultural)$importance[2, 1]

# CHANGE: orient each PC automatically so that higher = higher SES
# (all input items are coded so that larger = more advantaged).
# Hand-placed minus signs break silently if the data or sample changes.
orient_pc1 <- function(pca) {
  s <- pca$x[, 1]
  if (sum(pca$rotation[, 1]) < 0) s <- -s
  as.numeric(scale(s))
}

data$parental_index <- NA_real_
data$material_index <- NA_real_
data$cultural_index <- NA_real_
data$parental_index[ses_ok] <- orient_pc1(pca_parental)
data$material_index[ses_ok] <- orient_pc1(pca_material)
data$cultural_index[ses_ok] <- orient_pc1(pca_cultural)

data %>%
  select(parental_index, material_index, cultural_index) %>%
  cor(use = "complete.obs") %>%
  round(3)

data <- data %>%
  mutate(ses_index = as.numeric(scale(
    (parental_index + material_index + cultural_index) / 3)))

ggplot(filter(data, !is.na(ses_index)), aes(x = ses_index)) +
  geom_histogram(bins = 30, fill = "steelblue", color = "white") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(title = "Distribution of the family background index",
       x = "Standardized SES index", y = "Number of students") +
  theme_minimal()

ggplot(filter(data, !is.na(ses_index)),
       aes(x = reorder(factor(test_id), ses_index, FUN = median), y = ses_index)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(title = "Socioeconomic composition of classrooms",
       x = "Classroom", y = "SES index") +
  theme_minimal()

#####################################
# Creating the network for each class
#####################################

# making the graph based on friendships
nodes <- data %>%
  dplyr::transmute(
    test_id = test_id,
    name = trimws(as.character(id)),
    q1_2 = q1_2
  ) %>%
  dplyr::filter(!is.na(name), name != "") %>%
  dplyr::distinct()

nodes <- data %>%
  dplyr::transmute(
    test_id = test_id,
    name = trimws(as.character(id)),
    q1_2 = q1_2,
    ses_index = ses_index
  ) %>%
  dplyr::filter(!is.na(name), name != "") %>%
  dplyr::distinct()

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

#####################################
# Class-level descriptives
#####################################

class_desc <- imap_dfr(friend_networks, function(g, id) {
  tibble(
    test_id      = id,
    n_nodes      = vcount(g),
    n_edges      = ecount(g),
    density      = edge_density(g),
    reciprocity  = reciprocity(g),
    mean_outdeg  = mean(degree(g, mode = "out")),
    n_isolates   = sum(degree(g, mode = "all") == 0),
    transitivity = transitivity(as.undirected(g, mode = "collapse")),
    n_ses_na     = sum(is.na(V(g)$ses_index)),
    ses_mean     = mean(V(g)$ses_index, na.rm = TRUE),
    ses_sd       = sd(V(g)$ses_index, na.rm = TRUE)    # heterogeneity = opportunity structure
  )
})

print(class_desc, n = Inf)

#####################################
# Inclusion criteria for the analysis
#####################################
# Decide these as a group and report them. Suggested starting values:
min_nodes    <- 10
min_response <- 0.75
min_edges    <- 10

class_desc <- class_desc %>%
  mutate(included = n_nodes >= min_nodes &
                    n_edges >= min_edges)
table(class_desc$included)

#####################################
# SES assortativity with null models
#####################################
# Observed r alone is hard to interpret in small classes: its expected value
# under "no homophily" is not exactly 0 and its spread depends on class size.
# So each class gets two reference distributions:
#   1) permutation: shuffle SES among students, keep the network fixed
#      -> "is there more SES-sorting than chance, given this network?"
#   2) degree-preserving rewiring: keep SES and every student's in/out degree,
#      randomise who is tied to whom (the "random network" from the consultation)

ses_assort_test <- function(g, n_perm = 1000, n_rewire = 500, mutual_only = FALSE) {
  # students without SES are left out of this measure only
  g <- induced_subgraph(g, which(!is.na(V(g)$ses_index)))
  directed <- !mutual_only
  if (mutual_only) g <- as.undirected(g, mode = "mutual")
  x <- V(g)$ses_index

  empty <- tibble(r_obs = NA_real_, perm_mean = NA_real_, perm_sd = NA_real_,
                  z_perm = NA_real_, p_perm = NA_real_,
                  rew_mean = NA_real_, z_rewire = NA_real_, p_rewire = NA_real_,
                  n_used = vcount(g), e_used = ecount(g))
  if (ecount(g) < 5 || sd(x) == 0) return(empty)

  r_obs <- assortativity(g, x, directed = directed)

  r_perm <- replicate(n_perm, assortativity(g, sample(x), directed = directed))

  r_rew <- replicate(n_rewire, {
    g_r <- rewire(g, keeping_degseq(niter = ecount(g) * 10))
    assortativity(g_r, x, directed = directed)
  })

  tibble(
    r_obs     = r_obs,
    perm_mean = mean(r_perm, na.rm = TRUE),
    perm_sd   = sd(r_perm, na.rm = TRUE),
    perm_lo   = quantile(r_perm, 0.025, na.rm = TRUE),
    perm_hi   = quantile(r_perm, 0.975, na.rm = TRUE),
    z_perm    = (r_obs - mean(r_perm, na.rm = TRUE)) / sd(r_perm, na.rm = TRUE),
    # one-sided: homophily hypothesis = more similar than chance
    p_perm    = (sum(r_perm >= r_obs, na.rm = TRUE) + 1) / (sum(!is.na(r_perm)) + 1),
    rew_mean  = mean(r_rew, na.rm = TRUE),
    z_rewire  = (r_obs - mean(r_rew, na.rm = TRUE)) / sd(r_rew, na.rm = TRUE),
    p_rewire  = (sum(r_rew >= r_obs, na.rm = TRUE) + 1) / (sum(!is.na(r_rew)) + 1),
    n_used    = vcount(g),
    e_used    = ecount(g)
  )
}

included_ids <- class_desc$test_id[class_desc$included]

# main measure: directed nominations
assort_results <- imap_dfr(friend_networks[included_ids],
                           ~ ses_assort_test(.x) %>% mutate(test_id = .y))

# robustness: mutual (reciprocated) friendships only
assort_mutual <- imap_dfr(friend_networks[included_ids],
                          ~ ses_assort_test(.x, n_rewire = 200, mutual_only = TRUE) %>%
                            mutate(test_id = .y)) %>%
  select(test_id, r_mutual = r_obs, z_mutual = z_perm, p_mutual = p_perm)

# optional: gender assortativity as a benchmark (gender homophily is usually strong)
# gender_assort <- imap_dfr(friend_networks[included_ids], ~ tibble(
#   test_id = .y,
#   r_gender = assortativity_nominal(.x, as.integer(factor(V(.x)$gender)), directed = TRUE)))

assort_results <- assort_results %>%
  left_join(assort_mutual, by = "test_id") %>%
  mutate(
    sig_perm = p_perm < 0.05,
    # multiple testing across classes: false discovery rate correction
    p_perm_fdr = p.adjust(p_perm, method = "BH")
  )

# summary across classes
assort_results %>%
  summarise(
    n_classes        = n(),
    mean_r           = mean(r_obs, na.rm = TRUE),
    median_r         = median(r_obs, na.rm = TRUE),
    mean_z           = mean(z_perm, na.rm = TRUE),
    share_sig        = mean(sig_perm, na.rm = TRUE),
    share_sig_fdr    = mean(p_perm_fdr < 0.05, na.rm = TRUE),
    cor_directed_mutual = cor(r_obs, r_mutual, use = "complete.obs")
  )

# overall test: is the average class more SES-assortative than chance?
# (z-scores combined across classes, Stouffer's method)
z_all <- na.omit(assort_results$z_perm)
stouffer_z <- sum(z_all) / sqrt(length(z_all))
c(stouffer_z = stouffer_z, p = pnorm(stouffer_z, lower.tail = FALSE))

# plot: observed r with the 95% range expected by chance
ggplot(assort_results,
       aes(x = reorder(test_id, r_obs), y = r_obs)) +
  geom_linerange(aes(ymin = perm_lo, ymax = perm_hi), color = "grey70", linewidth = 2) +
  geom_point(aes(color = sig_perm), size = 2) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_color_manual(values = c(`FALSE` = "grey40", `TRUE` = "steelblue"),
                     labels = c("Not significant", "p < .05"), name = NULL) +
  coord_flip() +
  labs(title = "SES assortativity in classroom friendship networks",
       subtitle = "Grey bar: 95% range under random reshuffling of SES",
       x = "Classroom", y = "SES assortativity (directed)") +
  theme_minimal()

library(readxl)
library(dplyr)
library(stringr)
library(ggplot2)
library(tidyr)
library(igraph)
library(purrr)
library(readr)

rm(list = ls())
setwd("C:/Users/Schen/Documents/SDS_26_27/network/group_work")

data <- read_excel("olv_kut_vegleges.xlsx")

##################################
# Making the background variable
##################################

# parents' social-economic status
data <- data %>%
  mutate(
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
    computer = q2_1,
    bathrooms = q2_2,
    
    own_room = as.integer(
      str_detect(q3_1, "(^|\\|)1(\\||$)")
    ),
    
    own_desk = as.integer(
      str_detect(q3_1, "(^|\\|)2(\\||$)")
    ),
    
    quiet_place = as.integer(
      str_detect(q3_1, "(^|\\|)3(\\||$)")
    )
  )

# cultural capital
data <- data %>%
  mutate(
    novels = as.integer(
      str_detect(q3_1, "(^|\\|)4(\\||$)")
    ),
    
    poetry = as.integer(
      str_detect(q3_1, "(^|\\|)5(\\||$)")
    ),
    
    nonfiction = as.integer(
      str_detect(q3_1, "(^|\\|)6(\\||$)")
    ),
    
    comics = as.integer(
      str_detect(q3_1, "(^|\\|)7(\\||$)")
    ),
    
    dictionary = as.integer(
      str_detect(q3_1, "(^|\\|)8(\\||$)")
    ),
    
    book_diversity = novels + poetry +
      nonfiction + comics + dictionary
  )
data <- data %>%
  mutate(
    mother_reads = as.integer(q1_9 <= 2),
    father_reads = as.integer(q1_10 <= 2),
    
    reading_discussion = as.integer(q3_2 <= 2),
    
    medium_library = as.integer(q3_3 >= 3),
    large_library = as.integer(q3_3 >= 4)
  )

#three Principal Component Analysis
parental_vars <- c(
  "mother_secondary",
  "mother_tertiary",
  "mother_employed",
  "mother_white_collar",
  "father_secondary",
  "father_tertiary",
  "father_employed",
  "father_white_collar"
)

material_vars <- c(
  "computer",
  "bathrooms",
  "own_room",
  "own_desk",
  "quiet_place"
)

cultural_vars <- c(
  "mother_reads",
  "father_reads",
  "book_diversity",
  "reading_discussion",
  "medium_library",
  "large_library"
)

ses_vars <- c(parental_vars, material_vars, cultural_vars)
data <- data %>%
  filter(if_all(all_of(ses_vars), ~ !is.na(.)))

parental_data <- data %>%
  select(all_of(parental_vars))

material_data <- data %>%
  select(all_of(material_vars))

cultural_data <- data %>%
  select(all_of(cultural_vars))

pca_parental <- prcomp(
  parental_data,
  center = TRUE,
  scale. = TRUE
)

pca_material <- prcomp(
  material_data,
  center = TRUE,
  scale. = TRUE
)

pca_cultural <- prcomp(
  cultural_data,
  center = TRUE,
  scale. = TRUE
)

pca_parental$rotation[, 1]
pca_material$rotation[, 1]
pca_cultural$rotation[, 1]

data$parental_index <- as.numeric(
  scale(-pca_parental$x[, 1])
)

data$material_index <- as.numeric(
  scale(pca_material$x[, 1])
)

data$cultural_index <- as.numeric(
  scale(-pca_cultural$x[, 1])
)

# final background score
data %>%
  select(
    parental_index,
    material_index,
    cultural_index
  ) %>%
  cor() %>%
  round(3)

data <- data %>%
  mutate(
    ses_index = as.numeric(
      scale(
        (parental_index +
           material_index +
           cultural_index) / 3)))
    
ggplot(data, aes(x = ses_index)) +
  geom_histogram(
    bins = 30,
    fill = "steelblue",
    color = "white"
  ) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "black"
  ) +
  labs(
    title = "Distribution of the family background index",
    x = "Standardized SES index",
    y = "Number of students"
  ) +
  theme_minimal()

ggplot(data, aes(
  x = reorder(factor(test_id), ses_index, FUN = median),
  y = ses_index
)) +
  geom_boxplot(fill = "steelblue", alpha = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  coord_flip() +
  labs(
    title = "Socioeconomic composition of classrooms",
    x = "Classroom",
    y = "SES index"
  ) +
  theme_minimal()

#####################################
# Creating the network for each class
#####################################

new_names <- c(
  "outside",
  "friends",
  "cool",
  "organize",
  "help",
  "leader",
  "clever",
  "talent",
  "readers",
  "dislike",
  "like"
)

names(data)[8:18] <- new_names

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

#####################
# Checking homophily
#####################

homophily_results <- data.frame(
  test_id = names(friend_networks),
  ses_assortativity = sapply(
    friend_networks,
    function(g) {
      assortativity(g, V(g)$ses_index, directed = TRUE)
    }
  )
)

ggplot(homophily_results, aes(
  x = reorder(factor(test_id), ses_assortativity),
  y = ses_assortativity,
  fill = ses_assortativity > 0
)) +
  geom_col(width = 0.75) +
  geom_hline(yintercept = 0, linetype = "dashed") +
  scale_fill_manual(
    values = c("indianred", "steelblue"),
    labels = c("Negative", "Positive"),
    name = "Assortativity"
  ) +
  coord_flip() +
  labs(
    title = "Socioeconomic homophily in classroom friendship networks",
    x = "Classroom",
    y = "SES assortativity coefficient"
  ) +
  theme_minimal()

library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(igraph)
library(purrr)
library(readr)

rm(list = ls())
gc()

#setwd("C:/Users/oibol/Documents/Social Data Science/Semester 1/Network/project")
setwd("C:/Users/erdelyi.zsofia/OneDrive - Corvinus University of Budapest/Network Science/group project/network_homework")

df <- read_delim(
  "soc_table.csv",
  delim = ";",
  locale = locale(encoding = "UTF-8"),
  show_col_types = FALSE,
  col_names = TRUE
)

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

# Replace with the actual column positions
names(df)[8:18] <- new_names

# making the graph based on friendships
nodes <- df %>%
  dplyr::transmute(
    test_id = test_id,
    name = trimws(as.character(id)),
    q1_2 = q1_2
  ) %>%
  dplyr::filter(!is.na(name), name != "") %>%
  dplyr::distinct()

nominations <- df %>%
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

# Create one friendship network per class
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

# Store results
friend_layouts <- list()
louvain_results <- list()

# Consistent education colors across classes
education_levels <- sort(unique(
  na.omit(as.character(nodes$q1_2))
))

education_colors <- setNames(
  hcl.colors(length(education_levels), palette = "Dark 3"),
  education_levels
)

# Plot each class
for (test in names(friend_networks)) {
  
  g <- friend_networks[[test]]
  
  # Layout
  set.seed(123)
  friend_layout <- layout_with_fr(g)
  
  friend_layouts[[test]] <- friend_layout
  
  # Father's education
  education <- as.character(V(g)$q1_2)
  
  plot(
    g,
    layout = friend_layout,
    vertex.color = unname(education_colors[education]),
    vertex.size = 6,
    vertex.label = NA,
    vertex.frame.color = NA,
    edge.arrow.size = 0.25,
    edge.color = adjustcolor("grey40", alpha.f = 0.25),
    main = paste("Class", test, "- Father's education")
  )
  
  legend(
    "topleft",
    legend = names(education_colors),
    col = education_colors,
    pch = 19,
    title = "Father's education",
    bty = "n",
    cex = 0.7
  )
  
  # Louvain communities
  friend_undirected <- as_undirected(g, mode = "collapse")
  
  set.seed(123)
  louvain <- cluster_louvain(friend_undirected, weights = NA)
  
  community_id <- membership(louvain)
  
  V(g)$community <- unname(community_id[V(g)$name])
  
  louvain_results[[test]] <- louvain
  
  community_colors <- hcl.colors(length(louvain), palette = "Dark 3")
  
  plot(
    g,
    layout = friend_layout,
    vertex.color = community_colors[V(g)$community],
    vertex.size = 6,
    vertex.label = NA,
    vertex.frame.color = NA,
    edge.arrow.size = 0.25,
    edge.color = adjustcolor("grey40", alpha.f = 0.25),
    main = paste("Class", test, "- Louvain communities")
  )
  
  # Save community membership in the network list
  friend_networks[[test]] <- g
}


community_summary <- data.frame(
  test_id = names(friend_networks),
  
  nodes = sapply(friend_networks, vcount),
  
  edges = sapply(friend_networks, ecount),
  
  communities = sapply(louvain_results, length),
  
  modularity = sapply(louvain_results, modularity)
)

print(community_summary)


###When you want to plot one specific class###

test <- names(friend_networks)[1]

g <- friend_networks[[test]]

plot(
  g,
  layout = friend_layouts[[test]],
  vertex.color = education_colors[as.character(V(g)$q1_2)],
  vertex.size = 6,
  vertex.label = NA,
  vertex.frame.color = NA,
  edge.arrow.size = 0.25,
  edge.color = adjustcolor("grey40", alpha.f = 0.25),
  main = paste("Class", test, "- Father's education")
)
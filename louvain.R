library(readxl)
library(dplyr)
library(tidyr)
library(stringr)
library(igraph)
library(purrr)

rm(list = ls())
gc()

setwd("C:/Users/Schen/Documents/SDS_26_27/network/group_work")
df <- read_excel("soc_table.xlsx")

# making the graph based on friendships
nodes <- df %>%
  transmute(
    name = trimws(as.character(id)),
    q1_2 = q1_2
  ) %>%
  filter(!is.na(name), name != "") %>%
  distinct()

nominations <- df %>%
  transmute(
    from = trimws(as.character(id)),
    to = as.character(friends)
  ) %>%
  filter(!is.na(from), from != "", !is.na(to)) %>%
  separate_rows(to, sep = "\\|") %>%
  mutate(to = trimws(to)) %>%
  filter(to != "", from != to) %>%
  distinct()

edges <- nominations %>%
  semi_join(nodes, by = c("to" = "name"))

friend_network <- graph_from_data_frame(
  d = edges,
  directed = TRUE,
  vertices = nodes
)

# plot
education <- as.character(V(friend_network)$q1_2)
education <- factor(education)

education_colors <- setNames(
  hcl.colors(nlevels(education), palette = "Dark 3"),
  levels(education)
)

set.seed(123)
friend_layout <- layout_with_fr(friend_network)

plot(
  friend_network,
  layout = friend_layout,
  vertex.color = unname(education_colors[as.character(education)]),
  vertex.size = 6,
  vertex.label = NA,
  vertex.frame.color = NA,
  edge.arrow.size = 0.25,
  edge.color = adjustcolor("grey40", alpha.f = 0.25),
  main = "Friendship nominations by father's education"
)

legend(
  "topleft",
  legend = names(education_colors),
  col = education_colors,
  pch = 19,
  title = "Father's education",
  bty = "n"
)

# louvain communities
friend_undirected <- as_undirected(friend_network, mode = "collapse")

set.seed(123)
louvain <- cluster_louvain(friend_undirected, weights = NA)

community_id <- membership(louvain)

V(friend_network)$community <- unname(community_id[V(friend_network)$name])

sizes(louvain)
modularity(louvain)

community_colors <- hcl.colors(length(louvain), palette = "Dark 3")

plot(
  friend_network,
  layout = friend_layout,
  vertex.color = community_colors[V(friend_network)$community],
  vertex.size = 6,
  vertex.label = NA,
  vertex.frame.color = NA,
  edge.arrow.size = 0.25,
  edge.color = adjustcolor("grey40", alpha.f = 0.25),
  main = "Louvain communities in the friendship network"
)
install.packages(c(
  "tidyverse",   # Data wrangling and ggplot2
  "igraph",      # Core network analysis engine
  "tidygraph",   # Tidyverse-friendly wrapper for igraph
  "ggraph",      # ggplot2-style static network visualization
  "visNetwork",  # Interactive HTML/JavaScript network graphs
  "lmtest",      # Granger causality testing (grangertest)
  "network",     # Network object class required by statnet/ergm
  "ergm",        # Exponential Random Graph Models
  "snowboot"     # Vertex and patchwork bootstrap for network inference
))

library(dplyr)
library(readr)
library(igraph)
library(tidygraph)
library(ggraph)
library(visNetwork)

# Chesapeake Bay food web data.
# `group.type` codes the trophic category of each node (1-5); `stock` is the biomass.
nodes <- read_csv("Ches_Bay_nodes.csv", show_col_types = FALSE) |>
  mutate(
    group.type = factor(group.type,
                        levels = 1:5,
                        labels = c("Primary Producers & Detritus", "Primary Consumers",
                                   "Secondary Consumers", "Tertiary Consumers", "Apex Predator"))
  )

edges <- read_csv("Ches_Bay_edges.csv", show_col_types = FALSE) |>
  distinct(from, to, .keep_all = TRUE)

fw_graph <- tbl_graph(nodes = nodes, edges = edges, directed = TRUE)

#1
fw_graph |> activate(nodes) |> as_tibble() |> arrange(desc(stock))

#2
row_layout = fw_graph |>
  activate(nodes) |> 
  as_tibble() |> 
  mutate(y = as.integer(group.type)) |> #Row number = the numeric code behind group type
  group_by(y) |> 
  mutate(x = row_number() - (n() + 1) / 2) |> 
  ungroup() |> 
  transmute(x, y)
summary(row_layout)

#3 Graph
ggraph(fw_graph, layout = "manual", x = row_layout$x, y = row_layout$y) +
  geom_node_point(aes(color = group.type, size = log10(stock + 10))) +
  ggraph::geom_edge_diagonal()

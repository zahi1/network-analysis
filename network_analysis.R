library(igraph)
library(ggraph)
library(tidygraph)
library(ggplot2)




nodes <- data.frame(
  id = 1:35,
  name = c("ZE", "IR", "SH", "WH", "ZH", "CN", "MC", "ML", "DD",
           "DN", "MS", "TK", "CV", "NE", "MN", "MO", "VH", "GH", "ST",
           "EZ", "MH", "MK", "IP", "JH", "HE", "MT", "JS",
           "MAH", "IB", "SB", "GH2", "VH2", "KF", "EH", "TN")
)

edges <- data.frame(
  from = c(1,1,1,1,2,2,2,3,3,3,4,4,5,5,6,6,6,7,7,8,8,9,9,10,
           10,11,11,12,12,13,13,14,14,15,15,16,17,17,18,19,20,21,22,23,
           24,25,26,27,28,29,30,31,32,33,34,35),
  to = c(2,3,4,5,3,6,7,4,8,9,5,10,11,12,7,13,14,8,15,9,16,17,18,11,
         19,20,21,13,22,23,24,25,26,27,28,16,18,29,30,31,32,33,34,35,
         1,2,3,4,5,6,7,8,9,10,11,12)
)


g <- graph_from_data_frame(d = edges, vertices = nodes, directed = FALSE)
g <- simplify(g, remove.multiple = TRUE, remove.loops = TRUE)

cat("\n")
cat("========================================\n")
cat("NETWORK BASIC STATISTICS\n")
cat("========================================\n")
cat("Number of nodes:", vcount(g), "\n")
cat("Number of edges:", ecount(g), "\n")
cat("Network density:", round(edge_density(g), 4), "\n")
cat("Network diameter:", diameter(g), "\n")
cat("Average path length:", round(mean_distance(g), 4), "\n")
cat("Is connected:", is.connected(g), "\n")
cat("========================================\n\n")

cat("\n")
cat("========================================\n")
cat("ANALYTICAL METHODS\n")
cat("========================================\n\n")

cat("2.1 CENTRALITY MEASURES\n")
cat("------------------------\n\n")

cat("Degree Centrality:\n")
cat("  C_D(v) = deg(v)\n")
cat("  Normalized: C_D'(v) = deg(v) / (n-1)\n")
cat("  where deg(v) is the number of edges incident to node v\n\n")

cat("Betweenness Centrality:\n")
cat("  C_B(v) = sum_{s≠v≠t} (σ_st(v) / σ_st)\n")
cat("  where σ_st is the number of shortest paths from s to t\n")
cat("  and σ_st(v) is the number of those paths passing through v\n\n")

cat("Closeness Centrality:\n")
cat("  C_C(v) = (n-1) / sum_{u≠v} d(v,u)\n")
cat("  where d(v,u) is the shortest path distance from v to u\n\n")

cat("Eigenvector Centrality:\n")
cat("  Ax = λx\n")
cat("  C_E(v) = (1/λ) sum_{u∈N(v)} x_u\n")
cat("  where A is adjacency matrix, λ is largest eigenvalue\n\n")

cat("2.2 CLIQUE DETECTION\n")
cat("--------------------\n")
cat("  A clique is a maximal complete subgraph\n")
cat("  K_n: complete graph where all n nodes are connected\n")
cat("  Clique number ω(G) = size of largest clique\n\n")

cat("2.3 COMMUNITY DETECTION\n")
cat("-----------------------\n")
cat("  Modularity Q:\n")
cat("  Q = (1/2m) sum_{ij} [A_ij - (k_i*k_j)/(2m)] δ(c_i, c_j)\n")
cat("  where m = number of edges\n")
cat("        A_ij = adjacency matrix element\n")
cat("        k_i = degree of node i\n")
cat("        δ(c_i, c_j) = 1 if i and j in same community, 0 otherwise\n\n")

cat("========================================\n\n")



cat("\n")
cat("========================================\n")
cat("3a. DATA VISUALIZATION\n")
cat("========================================\n\n")


png("network_visualization_fr.png", width = 1200, height = 1000, res = 150)
set.seed(123)
layout_fr <- layout_with_fr(g)
plot(g, 
     layout = layout_fr,
     vertex.size = 15,
     vertex.color = "lightblue",
     vertex.frame.color = "darkblue",
     vertex.label = V(g)$name,
     vertex.label.cex = 0.7,
     vertex.label.color = "black",
     edge.color = "gray70",
     edge.width = 1.5,
     main = "Social Network - Fruchterman-Reingold Layout")
dev.off()
cat("Saved: network_visualization_fr.png\n")


png("network_visualization_circular.png", width = 1200, height = 1000, res = 150)
layout_circle <- layout_in_circle(g)
plot(g, 
     layout = layout_circle,
     vertex.size = 15,
     vertex.color = "lightgreen",
     vertex.frame.color = "darkgreen",
     vertex.label = V(g)$name,
     vertex.label.cex = 0.7,
     vertex.label.color = "black",
     edge.color = "gray70",
     edge.width = 1.5,
     main = "Social Network - Circular Layout")
dev.off()
cat("Saved: network_visualization_circular.png\n")


png("network_visualization_ggraph.png", width = 1200, height = 1000, res = 150)
set.seed(123)
g_tidy <- as_tbl_graph(g)
ggraph(g_tidy, layout = 'fr') +
  geom_edge_link(color = "gray70", alpha = 0.8) +
  geom_node_point(size = 8, color = "steelblue") +
  geom_node_text(aes(label = name), repel = TRUE, size = 3.5) +
  theme_graph() +
  labs(title = "Social Network - Modern Visualization")
dev.off()
cat("Saved: network_visualization_ggraph.png\n\n")


cat("\n")
cat("========================================\n")
cat("3b. CENTRALITY CALCULATIONS\n")
cat("========================================\n\n")


degree_cent <- degree(g, normalized = TRUE)
betweenness_cent <- betweenness(g, normalized = TRUE)
closeness_cent <- closeness(g, normalized = TRUE)
eigen_cent <- eigen_centrality(g)$vector






centrality_df <- data.frame(
  Node = V(g)$name,
  Degree = round(degree_cent, 4),
  Betweenness = round(betweenness_cent, 4),
  Closeness = round(closeness_cent, 4),
  Eigenvector = round(eigen_cent, 4)
)


centrality_df <- centrality_df[order(-centrality_df$Degree), ]


cat("Top 10 Most Central Nodes (by Degree):\n")
cat("--------------------------------------\n")
print(head(centrality_df, 10))

write.csv(centrality_df, "centrality_measures.csv", row.names = FALSE)
cat("\nSaved: centrality_measures.csv\n")

cat("\n\nCentrality Statistics:\n")
cat("----------------------\n")
cat("Degree Centrality:\n")
cat("  Mean:", round(mean(degree_cent), 4), "\n")
cat("  SD:", round(sd(degree_cent), 4), "\n")
cat("  Max:", round(max(degree_cent), 4), "(", centrality_df$Node[1], ")\n")
cat("\n")
cat("Betweenness Centrality:\n")
cat("  Mean:", round(mean(betweenness_cent), 4), "\n")
cat("  SD:", round(sd(betweenness_cent), 4), "\n")
cat("  Max:", round(max(betweenness_cent), 4), "\n")
cat("\n")
cat("Closeness Centrality:\n")
cat("  Mean:", round(mean(closeness_cent), 4), "\n")
cat("  SD:", round(sd(closeness_cent), 4), "\n")
cat("  Max:", round(max(closeness_cent), 4), "\n")
cat("\n")
cat("Eigenvector Centrality:\n")
cat("  Mean:", round(mean(eigen_cent), 4), "\n")
cat("  SD:", round(sd(eigen_cent), 4), "\n")
cat("  Max:", round(max(eigen_cent), 4), "\n\n")

png("centrality_comparison.png", width = 1400, height = 800, res = 150)
par(mfrow = c(2, 2), mar = c(5, 4, 4, 2))

barplot(sort(degree_cent, decreasing = TRUE)[1:15], 
        las = 2, col = "steelblue", 
        main = "Top 15 - Degree Centrality",
        ylab = "Normalized Degree",
        cex.names = 0.7)

barplot(sort(betweenness_cent, decreasing = TRUE)[1:15], 
        las = 2, col = "coral", 
        main = "Top 15 - Betweenness Centrality",
        ylab = "Normalized Betweenness",
        cex.names = 0.7)




barplot(sort(closeness_cent, decreasing = TRUE)[1:15], 
        las = 2, col = "lightgreen", 
        main = "Top 15 - Closeness Centrality",
        ylab = "Normalized Closeness",
        cex.names = 0.7)

barplot(sort(eigen_cent, decreasing = TRUE)[1:15], 
        las = 2, col = "plum", 
        main = "Top 15 - Eigenvector Centrality",
        ylab = "Eigenvector Score",
        cex.names = 0.7)

dev.off()
cat("Saved: centrality_comparison.png\n\n")


cat("\n")
cat("========================================\n")
cat("3c. CLIQUE DETECTION\n")
cat("========================================\n\n")




cliques_all <- maximal.cliques(g)
clique_sizes <- sapply(cliques_all, length)

largest_size <- max(clique_sizes)
largest_cliques <- cliques_all[clique_sizes == largest_size]

cat("Clique Analysis Results:\n")
cat("------------------------\n")
cat("Total number of maximal cliques:", length(cliques_all), "\n")
cat("Size of largest clique:", largest_size, "\n")
cat("Number of largest cliques:", length(largest_cliques), "\n\n")

cat("Clique Size Distribution:\n")
clique_table <- table(clique_sizes)
print(clique_table)
cat("\n")

cat("Largest Clique(s):\n")
for (i in 1:min(5, length(largest_cliques))) {
  members <- V(g)$name[largest_cliques[[i]]]
  cat("  Clique", i, ":", paste(members, collapse = ", "), "\n")
}
cat("\n")

cliques_3plus <- cliques_all[clique_sizes >= 3]
cat("Number of cliques with size >= 3:", length(cliques_3plus), "\n\n")


clique_df <- data.frame(
  Clique_ID = 1:length(cliques_all),
  Size = clique_sizes,
  Members = sapply(cliques_all, function(x) paste(V(g)$name[x], collapse = ", "))
)
clique_df <- clique_df[order(-clique_df$Size), ]
write.csv(clique_df, "cliques_list.csv", row.names = FALSE)
cat("Saved: cliques_list.csv\n\n")


png("largest_clique_visualization.png", width = 1000, height = 1000, res = 150)
clique_nodes <- largest_cliques[[1]]
g_clique <- induced_subgraph(g, clique_nodes)
plot(g_clique,
     layout = layout_in_circle(g_clique),
     vertex.size = 25,
     vertex.color = "gold",
     vertex.frame.color = "orange",
     vertex.label = V(g_clique)$name,
     vertex.label.cex = 1.2,
     vertex.label.color = "black",
     edge.color = "red",
     edge.width = 3,
     main = paste("Largest Clique (Size =", largest_size, ")"))
dev.off()
cat("Saved: largest_clique_visualization.png\n\n")


cat("\n")
cat("========================================\n")
cat("3d. COMMUNITY DETECTION\n")
cat("========================================\n\n")


communities_louvain <- cluster_louvain(g)
cat("Louvain Method:\n")
cat("  Number of communities:", length(communities_louvain), "\n")
cat("  Modularity:", round(modularity(communities_louvain), 4), "\n\n")



communities_fastgreedy <- cluster_fast_greedy(g)
cat("Fast Greedy Method:\n")
cat("  Number of communities:", length(communities_fastgreedy), "\n")
cat("  Modularity:", round(modularity(communities_fastgreedy), 4), "\n\n")


communities_walktrap <- cluster_walktrap(g)
cat("Walktrap Method:\n")
cat("  Number of communities:", length(communities_walktrap), "\n")
cat("  Modularity:", round(modularity(communities_walktrap), 4), "\n\n")

communities_edge <- cluster_edge_betweenness(g)
cat("Edge Betweenness Method:\n")
cat("  Number of communities:", length(communities_edge), "\n")
cat("  Modularity:", round(modularity(communities_edge), 4), "\n\n")


communities <- communities_louvain
membership_vec <- membership(communities)


cat("Community Sizes (Louvain):\n")
community_sizes <- table(membership_vec)
print(community_sizes)
cat("\n")


community_df <- data.frame(
  Node = V(g)$name,
  Community = membership_vec
)
community_df <- community_df[order(community_df$Community), ]
write.csv(community_df, "community_assignments.csv", row.names = FALSE)
cat("Saved: community_assignments.csv\n\n")


png("communities_visualization_1.png", width = 1200, height = 1000, res = 150)
set.seed(123)
colors <- rainbow(length(communities))
plot(communities, g,
     layout = layout_with_fr(g),
     vertex.size = 15,
     vertex.label = V(g)$name,
     vertex.label.cex = 0.7,
     edge.color = "gray70",
     main = "Community Detection - Louvain Method")
dev.off()
cat("Saved: communities_visualization_1.png\n")


png("communities_visualization_2.png", width = 1200, height = 1000, res = 150)
set.seed(123)
V(g)$community <- membership_vec
plot(g,
     layout = layout_with_fr(g),
     vertex.size = 15,
     vertex.color = colors[V(g)$community],
     vertex.frame.color = "black",
     vertex.label = V(g)$name,
     vertex.label.cex = 0.7,
     vertex.label.color = "black",
     edge.color = "gray70",
     edge.width = 1.5,
     main = "Communities - Colored by Group")
legend("topright", 
       legend = paste("Community", 1:length(communities)), 
       fill = colors, 
       cex = 0.8,
       title = "Communities")
dev.off()
cat("Saved: communities_visualization_2.png\n\n")


cat("Comparison of Community Detection Methods:\n")
cat("-------------------------------------------\n")
comparison_df <- data.frame(
  Method = c("Louvain", "Fast Greedy", "Walktrap", "Edge Betweenness"),
  Communities = c(length(communities_louvain), 
                  length(communities_fastgreedy),
                  length(communities_walktrap),
                  length(communities_edge)),
  Modularity = c(round(modularity(communities_louvain), 4),
                 round(modularity(communities_fastgreedy), 4),
                 round(modularity(communities_walktrap), 4),
                 round(modularity(communities_edge), 4))
)
print(comparison_df)
cat("\n")



cat("\n")
cat("========================================\n")
cat("FINAL SUMMARY REPORT\n")
cat("========================================\n\n")

cat("Network Characteristics:\n")
cat("  Nodes:", vcount(g), "\n")
cat("  Edges:", ecount(g), "\n")
cat("  Density:", round(edge_density(g), 4), "\n")
cat("  Diameter:", diameter(g), "\n")
cat("  Average path length:", round(mean_distance(g), 4), "\n\n")

cat("Most Central Node (Degree):", centrality_df$Node[1], 
    "(", round(centrality_df$Degree[1], 4), ")\n")
cat("Largest Clique Size:", largest_size, "\n")
cat("Number of Communities (Louvain):", length(communities), "\n")
cat("Modularity Score:", round(modularity(communities), 4), "\n\n")

cat("Files Generated:\n")
cat("  1. network_visualization_fr.png\n")
cat("  2. network_visualization_circular.png\n")
cat("  3. network_visualization_ggraph.png\n")
cat("  4. centrality_measures.csv\n")
cat("  5. centrality_comparison.png\n")
cat("  6. cliques_list.csv\n")
cat("  7. largest_clique_visualization.png\n")
cat("  8. community_assignments.csv\n")
cat("  9. communities_visualization_1.png\n")
cat(" 10. communities_visualization_2.png\n\n")

cat("========================================\n")
cat("ANALYSIS COMPLETE\n")
cat("========================================\n")

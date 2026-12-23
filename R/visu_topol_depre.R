#' Allow the visualization of intransitivity loops of recruitment depression
#'
#' @description This function allows the visualization of intransitivity loops of recruitment depression differentiated from the rest of nodes (in grey).
#' Nodes in different SCC are identified by different colors, and the rest of nodes, not belonging to any SCC are presented in grey
#' The direction of the arrows indicate the depressing effect of the canopy species (origin of the arrow)
#' on the recruitment of the recruit species (head of the arrow).
#' It may be frequent that in recruitment enhancement (i.e. facilitation) or
#' depression (i.e.competition) networks, there is not any SCC as they tend to
#' have smaller dimensions that general recruitment networks.
#'It also allows the possibility of obtaining the results correcting from multiple testing.
#'
#' @inheritParams check_interactions
#' @inheritParams check_cover
#' @param layout_fun type of igraph layout (see [igraph::layout_()])
#' @param vertex_size numeric
#' @param edge_arrow_size numeric
#' @param p.adj Indicates whether the p-value correction after multiple testing (fdr) is applied ("TRUE") or not ("FALSE")
#'
#' @returns a plot
#' @export
#'
#' @examples
#' visu_topol_depre(test_data$com,test_data$cov,p.adj="FALSE")
#'
visu_topol_depre <- function(int_data,
                             cover_data,
                             layout_fun = igraph::layout_with_fr,
                             vertex_size = 20,
                             edge_arrow_size = 0.4,
                             p.adj = c("TRUE", "FALSE")
                             ) {
  p.adj <- match.arg(p.adj)
  # 1. Rebuild graph (same logic as inside depre_topol)
  M <- RN_to_matrix(int_data, cover_data, int_type = "comp", weight = "Pcr",p.adj = p.adj)

  species <- union(rownames(M), colnames(M))

  A <- matrix(0,
              nrow = length(species),
              ncol = length(species),
              dimnames = list(species, species))

  A[rownames(M), colnames(M)] <- M
  M <- t(A)

  g <- igraph::graph_from_adjacency_matrix(M,
                                   mode = "directed",
                                   diag = FALSE)

  # 2. Detect SCCs
  scc <- igraph::components(g, mode = "strong")
  scc_groups <- split(igraph::V(g)$name, scc$membership)

  # Keep only real loops (>1 node)
  scc_groups <- scc_groups[sapply(scc_groups, length) > 1]

  # 3. Assign colors
  vertex_colors <- rep("grey80", igraph::vcount(g))
  names(vertex_colors) <- igraph::V(g)$name

  if (length(scc_groups) > 0) {

    palette_colors <- grDevices::rainbow(length(scc_groups))

    for (i in seq_along(scc_groups)) {
      vertex_colors[scc_groups[[i]]] <- palette_colors[i]
    }
  }

  # 4. Plot
  plot(g,
       layout = layout_fun(g),
       vertex.color = vertex_colors,
       vertex.size = vertex_size,
       vertex.label.cex = 0.8,
       vertex.frame.color = "black",
       edge.arrow.size = edge_arrow_size,
       main = paste0("Depression recruitment loops (Canopy -> Recruit)")
       )

  # Return invisibly for further manipulation if needed
  invisible(list(graph = g,
                 scc = scc_groups))
}

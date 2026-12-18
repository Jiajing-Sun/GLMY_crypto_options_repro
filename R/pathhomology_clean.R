
# ============================================================
# Pathhomology R code
# ============================================================

# How to use:
#   source("pathhomology.R")
#   PH <- PathHomology()
#   betti_list <- PH$persistent_path_homology(cloudpoints, points_weight, max_path = 2)
#
# NOTE:
# - Angle-based filtration assumes 3D coordinates (n x 3).
# - This is a direct/faithful port; it is not performance-optimized.

PathHomology <- function(initial_axes = NULL) {
  self <- new.env(parent = emptyenv())

  # ----------------------------
  # Fields
  # ----------------------------
  self$initial_axes <- initial_axes
  self$initial_vector_x <- c(1, 0, 0)
  self$initial_vector_y <- c(0, 1, 0)
  self$initial_vector_z <- c(0, 0, 1)
  self$save_temp_result <- FALSE
  self$total_edges_num <- NA_integer_
  self$max_distance <- NA_real_

  # ----------------------------
  # Helpers
  # ----------------------------
  cross3 <- function(a, b) {
    # 3D cross product
    c(
      a[2] * b[3] - a[3] * b[2],
      a[3] * b[1] - a[1] * b[3],
      a[1] * b[2] - a[2] * b[1]
    )
  }

  matrix_rank <- function(A, tol = NULL) {
    # A: numeric matrix
    if (is.null(A) || length(A) == 0) return(0L)
    A <- as.matrix(A)
    if (is.null(tol)) {
      qrA <- qr(A)
    } else {
      qrA <- qr(A, tol = tol)
    }
    as.integer(qrA$rank)
  }

  # ----------------------------
  # Methods
  # ----------------------------

  self$vector_angle <- function(v0, v1) {
    # Calculate angle (degrees) between vectors v0 and v1
    v0 <- as.numeric(v0)
    v1 <- as.numeric(v1)
    v0_u <- v0 / sqrt(sum(v0^2))
    v1_u <- v1 / sqrt(sum(v1^2))
    cosang <- sum(v0_u * v1_u)
    cosang <- max(-1.0, min(1.0, cosang))
    acos(cosang) * 180 / pi
  }

  self$remove_loops <- function(edges) {
    # Remove self-loops (u == v) from a digraph edge list (n x 2)
    edges <- as.matrix(edges)
    if (nrow(edges) == 0) return(edges)
    loop_idx <- which(edges[, 1] == edges[, 2])
    if (length(loop_idx) > 0) {
      loop_nodes <- unique(edges[loop_idx, 1])
      message(sprintf("Warning, loops on node %s were removed.",
                      paste(loop_nodes, collapse = ", ")))
      edges <- edges[-loop_idx, , drop = FALSE]
    }
    edges
  }

  self$split_independent_component <- function(edges, nodes) {
    # Split an (undirected) graph into connected components using DFS.
    # edges: n x 2 (directed edges are treated as undirected for connectivity)
    # nodes: vector of all nodes in the whole graph

    # Work on character keys for mapping, but keep membership robust
    nodes_key <- as.character(nodes)
    node_map_idx <- setNames(seq_along(nodes_key), nodes_key)

    # adjacency list
    graph <- vector("list", length(nodes_key))
    edges <- as.matrix(edges)

    if (nrow(edges) > 0) {
      for (i in seq_len(nrow(edges))) {
        u <- as.character(edges[i, 1])
        v <- as.character(edges[i, 2])
        graph[[node_map_idx[[u]]]] <- c(graph[[node_map_idx[[u]]]], v)
        graph[[node_map_idx[[v]]]] <- c(graph[[node_map_idx[[v]]]], u)
      }
    }

    visited <- rep(FALSE, length(nodes_key))
    all_components <- list()

    dfs <- function(node_key, component_key) {
      visited[node_map_idx[[node_key]]] <<- TRUE
      component_key <- c(component_key, node_key)
      for (nbr in graph[[node_map_idx[[node_key]]]]) {
        if (!visited[node_map_idx[[nbr]]]) {
          component_key <- dfs(nbr, component_key)
        }
      }
      component_key
    }

    for (i in seq_along(nodes_key)) {
      if (!visited[i]) {
        comp_key <- dfs(nodes_key[i], character())
        all_components[[length(all_components) + 1]] <- comp_key
      }
    }

    all_components
  }

  self$split_independent_digraph <- function(all_components, edges) {
    # Given node components, split the directed edge list into sub-digraphs.
    edges <- as.matrix(edges)
    all_digraphs <- vector("list", length(all_components))
    edges_visited <- rep(FALSE, nrow(edges))

    for (i_c in seq_along(all_components)) {
      comp_key <- all_components[[i_c]]
      dig_edges_list <- list()

      if (nrow(edges) > 0) {
        for (i_e in seq_len(nrow(edges))) {
          if (!edges_visited[i_e]) {
            e <- edges[i_e, ]
            if (as.character(e[1]) %in% comp_key || as.character(e[2]) %in% comp_key) {
              dig_edges_list[[length(dig_edges_list) + 1]] <- e
              edges_visited[i_e] <- TRUE
            }
          }
        }
      }

      if (length(comp_key) == 1 && length(dig_edges_list) < 1) {
        # isolated node component: store as a length-1 vector
        all_digraphs[[i_c]] <- comp_key
      } else if (length(dig_edges_list) > 0) {
        all_digraphs[[i_c]] <- do.call(rbind, dig_edges_list)
      } else {
        # Fallback (rare): component has >1 node but no edges
        all_digraphs[[i_c]] <- comp_key
      }
    }

    all_digraphs
  }

  self$generate_allowed_paths <- function(edges, max_path) {
    # Generate all allowed directed paths up to length (max_path + 1)
    # Return: list where [[k+1]] holds character vector of k-path strings.
    edges <- as.matrix(edges)
    nodes <- sort(unique(as.vector(edges)))
    nodes_num <- length(nodes)
    nodes_idx_map <- setNames(seq_len(nodes_num), as.character(nodes))

    # adjacency matrix (row: start, col: end)
    edge_matrix <- matrix(0L, nrow = nodes_num, ncol = nodes_num)
    if (nrow(edges) > 0) {
      for (i in seq_len(nrow(edges))) {
        s <- as.character(edges[i, 1])
        t <- as.character(edges[i, 2])
        edge_matrix[nodes_idx_map[[s]], nodes_idx_map[[t]]] <- 1L
      }
    }

    allowed_node <- vector("list", max_path + 2)
    allowed_str <- vector("list", max_path + 2)

    # 0-paths: vertices
    allowed_node[[1]] <- lapply(nodes, function(n) c(n))
    allowed_str[[1]] <- as.character(nodes)

    # (1 to max_path+1)-paths
    for (i in 0:max_path) {
      prev_paths <- allowed_node[[i + 1]]
      new_paths <- list()
      new_str <- character()

      for (p in prev_paths) {
        last_node <- as.character(tail(p, 1))
        last_idx <- nodes_idx_map[[last_node]]

        # candidate next nodes
        next_nodes <- nodes[which(edge_matrix[last_idx, ] == 1L)]
        if (length(next_nodes) == 0) next

        for (nd in next_nodes) {
          np <- c(p, nd)
          new_paths[[length(new_paths) + 1]] <- np
          new_str <- c(new_str, paste(as.character(np), collapse = "->"))
        }
      }

      allowed_node[[i + 2]] <- new_paths
      allowed_str[[i + 2]] <- new_str
    }

    allowed_str
  }

  self$unlimited_boundary_operator <- function(allowed_path, max_path) {
    # Build boundary matrices D_n mapping (n)-paths -> (n-1)-paths (unrestricted columns).
    # allowed_path: list from generate_allowed_paths(), using strings.

    boundary_map_matrix <- vector("list", max_path + 2)
    boundary_mat_rank <- integer(max_path + 2)
    allowed_path_idx_argument <- vector("list", max_path + 2)

    # D_0: special (unused) placeholder
    boundary_map_matrix[[1]] <- rep(0, length(allowed_path[[1]]))
    boundary_mat_rank[1] <- 0L
    allowed_path_idx_argument[[1]] <- rep(1L, length(allowed_path[[1]]))

    for (n in 1:(max_path + 1)) {
      path_n <- allowed_path[[n + 1]]
      path_n_types <- length(path_n)

      if (path_n_types == 0) {
        boundary_map_matrix[[n + 1]] <- matrix(0, nrow = 1, ncol = length(allowed_path[[n]]))
        boundary_mat_rank[n + 1] <- 0L
        allowed_path_idx_argument[[n + 1]] <- rep(1L, length(allowed_path[[n]]))
        break
      }

      boundary_operated_names <- character()

      # First pass: collect all operated names (faces) and build per-row operations
      operated_list <- vector("list", path_n_types)  # each element: list(str=..., coeff=...)
      for (i_path in seq_along(path_n)) {
        pstr <- path_n[i_path]
        node_vec <- strsplit(pstr, "->", fixed = TRUE)[[1]]

        face_strs <- character(n + 1)
        face_coeff <- numeric(n + 1)

        for (k in 0:n) {
          temp_vec <- node_vec[-(k + 1)]
          temp_str <- paste(temp_vec, collapse = "->")
          face_strs[k + 1] <- temp_str
          face_coeff[k + 1] <- (-1)^k
          boundary_operated_names <- c(boundary_operated_names, temp_str)
        }

        operated_list[[i_path]] <- list(face_strs = face_strs, face_coeff = face_coeff)
      }

      considered <- sort(unique(c(boundary_operated_names, allowed_path[[n]])))
      Dn <- matrix(0, nrow = path_n_types, ncol = length(considered))

      # Fill matrix
      for (i_path in seq_along(operated_list)) {
        faces <- operated_list[[i_path]]$face_strs
        coeff <- operated_list[[i_path]]$face_coeff
        cols <- match(faces, considered)
        for (j in seq_along(cols)) {
          if (!is.na(cols[j])) {
            Dn[i_path, cols[j]] <- coeff[j]
          }
        }
      }

      boundary_map_matrix[[n + 1]] <- Dn
      boundary_mat_rank[n + 1] <- matrix_rank(Dn)
      allowed_path_idx_argument[[n + 1]] <- as.integer(considered %in% allowed_path[[n]])
    }

    list(
      boundary_map_matrix = boundary_map_matrix,
      boundary_mat_rank = boundary_mat_rank,
      allowed_path_idx_argument = allowed_path_idx_argument
    )
  }

  self$path_homology_for_connected_digraph <- function(allowed_path, max_path) {
    # Compute Betti numbers (0..max_path) for a connected digraph
    betti_numbers <- rep(0L, max_path + 1)

    tmp <- self$unlimited_boundary_operator(allowed_path, max_path)
    D <- tmp$boundary_map_matrix
    D_rank <- tmp$boundary_mat_rank
    arg <- tmp$allowed_path_idx_argument

    # betti_0 = |A_0| - rank(D_1)
    betti_numbers[1] <- length(allowed_path[[1]]) - D_rank[2]

    # for n >= 1:
    for (n in 1:max_path) {
      if (length(allowed_path[[n + 1]]) == 0) break

      # dim(A_n ∩ ker ∂) = |A_n| - rank(D_n)
      dim_0 <- length(allowed_path[[n + 1]]) - D_rank[n + 1]

      # dim(A_n ∩ im ∂) computed via rank stacking trick (ported)
      # dim(A_n + W) = rank([diag(arg_{n+1}); D_{n+1}])
      diagA <- diag(arg[[n + 2]])
      stacked <- rbind(diagA, D[[n + 2]])
      dim_An_Bn <- matrix_rank(stacked)

      dim_1 <- length(allowed_path[[n + 1]]) + D_rank[n + 2] - dim_An_Bn

      betti_numbers[n + 1] <- dim_0 - dim_1
    }

    betti_numbers
  }

  self$path_homology <- function(edges, nodes, max_path) {
    # Main entry: compute Betti numbers for a (possibly disconnected) digraph.
    # edges: n x 2 matrix (node labels can be 0-based integers or strings)
    # nodes: vector of all nodes in the whole graph
    edges <- as.matrix(edges)

    # type harmonization
    if (is.factor(nodes)) nodes <- as.character(nodes)
    if (is.factor(edges)) edges <- matrix(as.character(edges), ncol = 2)

    if (typeof(edges) != typeof(nodes)) {
      edges <- matrix(as.character(edges), ncol = 2)
      nodes <- as.character(nodes)
    }

    comps <- self$split_independent_component(edges, nodes)
    digraphs <- self$split_independent_digraph(comps, edges)

    betti_list <- list()
    for (i in seq_along(digraphs)) {
      e <- digraphs[[i]]

      # isolated node (stored as vector) or malformed edges
      if (!is.matrix(e) || ncol(e) <= 1) {
        betti_list[[i]] <- c(1L, rep(0L, max_path))
        next
      }

      e2 <- self$remove_loops(e)
      if (nrow(e2) == 0) {
        betti_list[[i]] <- c(1L, rep(0L, max_path))
        next
      }

      allowed <- self$generate_allowed_paths(e2, max_path)
      betti_list[[i]] <- self$path_homology_for_connected_digraph(allowed, max_path)
    }

    Reduce("+", betti_list)
  }

  self$persistent_path_homology <- function(cloudpoints, points_weight, max_path, filtration = NULL) {
    # Distance-based filtration for point clouds, using weights to orient edges.
    cloudpoints <- as.matrix(cloudpoints)
    points_weight <- as.numeric(points_weight)

    points_num <- nrow(cloudpoints)
    points_idx <- 0:(points_num - 1)

    distance_matrix <- matrix(0, nrow = points_num, ncol = points_num)
    fully_connected_map <- matrix(0L, nrow = points_num, ncol = points_num)

    for (i in seq_len(points_num)) {
      for (j in seq_len(points_num)) {
        if (i == j) next
        diff <- cloudpoints[i, ] - cloudpoints[j, ]
        d <- sqrt(sum(diff^2))
        distance_matrix[i, j] <- d
        if (points_weight[i] <= points_weight[j]) {
          fully_connected_map[i, j] <- 1L
        }
      }
    }

    self$max_distance <- max(distance_matrix)
    self$total_edges_num <- sum(abs(fully_connected_map))

    if (is.null(filtration)) {
      filtration <- seq(0, round(self$max_distance, 2), by = 0.1)
    }

    all_betti_num <- list()
    save_time_flag <- FALSE
    snapshot_map_temp <- matrix(1L, nrow = points_num, ncol = points_num)

    for (n in seq_along(filtration)) {
      snapshot_dis <- filtration[n]
      snapshot_map <- (distance_matrix <= snapshot_dis) * fully_connected_map
      snapshot_map <- matrix(as.integer(snapshot_map), nrow = points_num, ncol = points_num)

      if (length(all_betti_num) > 0 && all(snapshot_map == snapshot_map_temp)) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      } else {
        snapshot_map_temp <- snapshot_map
      }

      idx <- which(snapshot_map == 1L, arr.ind = TRUE)
      if (nrow(idx) == 0) {
        edges <- matrix(integer(0), ncol = 2)
      } else {
        edges <- cbind(idx[, 1] - 1L, idx[, 2] - 1L)  # keep 0-based labels
      }

      if (length(all_betti_num) > 0 && save_time_flag) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      }

      if (nrow(edges) == self$total_edges_num) {
        save_time_flag <- TRUE
      }

      betti_numbers <- self$path_homology(edges, points_idx, max_path)
      all_betti_num[[length(all_betti_num) + 1]] <- betti_numbers
    }

    all_betti_num
  }

  self$persistent_path_homology_from_digraph <- function(cloudpoints, all_edges, max_path, filtration = NULL) {
    # Distance-based filtration for a given digraph (edge set fixed; keep edges whose endpoints are close enough).
    cloudpoints <- as.matrix(cloudpoints)
    all_edges <- as.matrix(all_edges)

    points_num <- nrow(cloudpoints)
    points_idx <- 0:(points_num - 1)

    # distance matrix (symmetric)
    distance_matrix <- matrix(0, nrow = points_num, ncol = points_num)
    if (points_num >= 2) {
      for (i in 1:(points_num - 1)) {
        for (j in (i + 1):points_num) {
          diff <- cloudpoints[i, ] - cloudpoints[j, ]
          d <- sqrt(sum(diff^2))
          distance_matrix[i, j] <- d
          distance_matrix[j, i] <- d
        }
      }
    }

    self$max_distance <- max(distance_matrix)

    fully_connected_map <- matrix(0L, nrow = points_num, ncol = points_num)
    if (nrow(all_edges) > 0) {
      for (i in seq_len(nrow(all_edges))) {
        s <- as.integer(all_edges[i, 1]) + 1L
        t <- as.integer(all_edges[i, 2]) + 1L
        fully_connected_map[s, t] <- 1L
      }
    }
    self$total_edges_num <- sum(abs(fully_connected_map))

    if (is.null(filtration)) {
      filtration <- seq(0, 10, by = 0.1)
    }

    all_betti_num <- list()
    save_time_flag <- FALSE
    snapshot_map_temp <- matrix(1L, nrow = points_num, ncol = points_num)

    for (n in seq_along(filtration)) {
      snapshot_dis <- filtration[n]
      snapshot_map <- (distance_matrix <= snapshot_dis) * fully_connected_map
      snapshot_map <- matrix(as.integer(snapshot_map), nrow = points_num, ncol = points_num)

      if (length(all_betti_num) > 0 && all(snapshot_map == snapshot_map_temp)) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      } else {
        snapshot_map_temp <- snapshot_map
      }

      idx <- which(snapshot_map == 1L, arr.ind = TRUE)
      if (nrow(idx) == 0) {
        edges <- matrix(integer(0), ncol = 2)
      } else {
        edges <- cbind(idx[, 1] - 1L, idx[, 2] - 1L)
      }

      if (length(all_betti_num) > 0 && save_time_flag) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      }

      if (nrow(edges) == self$total_edges_num) {
        save_time_flag <- TRUE
      }

      betti_numbers <- self$path_homology(edges, points_idx, max_path)
      all_betti_num[[length(all_betti_num) + 1]] <- betti_numbers
    }

    all_betti_num
  }

  self$persistent_angle_path_homology <- function(cloudpoints, points_weight, max_path, filtration_angle_step = 30) {
    # Angle-based filtration for 3D point clouds (directed edges from weights).
    cloudpoints <- as.matrix(cloudpoints)
    points_weight <- as.numeric(points_weight)

    if (ncol(cloudpoints) != 3) {
      stop("Angle-based filtration expects 3D cloudpoints (n x 3).")
    }

    points_num <- nrow(cloudpoints)
    points_idx <- 0:(points_num - 1)

    # filtration grid
    filtration <- list()
    for (vz in seq(filtration_angle_step, 180, by = filtration_angle_step)) {
      for (vy in c(0, 180)) {
        for (cr in seq(filtration_angle_step, 180, by = filtration_angle_step)) {
          filtration[[length(filtration) + 1]] <- c(vz, cr + vy)
        }
      }
    }

    # build edge vectors and initial axes
    initial_vector_x <- c(0, 0, 0)
    max_distance <- 0
    initial_vector_y_idx0 <- c(0L, 0L)  # 0-based
    all_edge_vectors <- list()
    all_edge_idx <- matrix(integer(0), ncol = 2)

    for (i in seq_len(points_num)) {
      for (j in seq_len(points_num)) {
        if (i == j) next

        diff <- cloudpoints[i, ] - cloudpoints[j, ]
        d <- sqrt(sum(diff^2))
        edge_vector <- cloudpoints[j, ] - cloudpoints[i, ]

        if (d > max_distance) {
          max_distance <- d
          initial_vector_y_idx0 <- c(i - 1L, j - 1L)
        }

        if (points_weight[i] <= points_weight[j]) {
          initial_vector_x <- initial_vector_x + edge_vector
          all_edge_vectors[[length(all_edge_vectors) + 1]] <- edge_vector
          all_edge_idx <- rbind(all_edge_idx, c(i - 1L, j - 1L))
        }
      }
    }

    self$total_edges_num <- length(all_edge_vectors)

    # y axis: use farthest pair
    iy <- initial_vector_y_idx0[1] + 1L
    jy <- initial_vector_y_idx0[2] + 1L
    initial_vector_y <- cloudpoints[iy, ] - cloudpoints[jy, ]

    # make sure angle between x and y is acute
    if (self$vector_angle(initial_vector_x, initial_vector_y) >= 90) {
      initial_vector_y <- -initial_vector_y
    }

    initial_vector_z <- cross3(initial_vector_x, initial_vector_y)
    initial_vector_y <- cross3(initial_vector_x, initial_vector_z)

    if (is.null(self$initial_axes)) {
      self$initial_vector_x <- initial_vector_x
      self$initial_vector_y <- initial_vector_y
      self$initial_vector_z <- initial_vector_z
    }

    # compute angles for each edge
    m <- length(all_edge_vectors)
    two_related_angles <- matrix(0, nrow = m, ncol = 2)

    for (e_i in seq_len(m)) {
      edge_v <- all_edge_vectors[[e_i]]
      edge_z <- self$vector_angle(edge_v, self$initial_vector_z)
      edge_cross_vz_x <- self$vector_angle(cross3(edge_v, self$initial_vector_z), self$initial_vector_x)
      edge_y_flag <- self$vector_angle(edge_v, self$initial_vector_y) %/% 90
      two_related_angles[e_i, ] <- c(edge_z, edge_cross_vz_x + 180 * edge_y_flag)
    }

    # persistent betti numbers
    all_betti_num <- list()
    edges <- matrix(integer(0), ncol = 2)

    for (n in seq_along(filtration)) {
      snapshot_angle <- filtration[[n]]
      vz_thr <- snapshot_angle[1]
      phi_thr <- snapshot_angle[2]

      idx1 <- which(two_related_angles[, 1] < vz_thr)
      idx2 <- which(
        (two_related_angles[, 1] <= vz_thr) &
          (two_related_angles[, 1] > vz_thr - filtration_angle_step) &
          (two_related_angles[, 2] <= phi_thr)
      )
      snapshot_idx <- c(idx1, idx2)

      edges_temp <- all_edge_idx[snapshot_idx, , drop = FALSE]

      # delete from candidate pools (negative indexing; duplicates are fine)
      if (length(snapshot_idx) > 0) {
        two_related_angles <- two_related_angles[-snapshot_idx, , drop = FALSE]
        all_edge_idx <- all_edge_idx[-snapshot_idx, , drop = FALSE]
      }

      edges <- rbind(edges, edges_temp)

      if (nrow(edges) > 0 && nrow(edges_temp) == 0) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      }

      betti_numbers <- self$path_homology(edges, points_idx, max_path)
      all_betti_num[[length(all_betti_num) + 1]] <- betti_numbers
    }

    all_betti_num
  }

  self$persistent_angle_path_homology_from_digraph <- function(cloudpoints, all_edges, max_path, filtration_angle_step = 30) {
    # Angle-based filtration for a given digraph (edge set fixed).
    cloudpoints <- as.matrix(cloudpoints)
    all_edges <- as.matrix(all_edges)

    if (ncol(cloudpoints) != 3) {
      stop("Angle-based filtration expects 3D cloudpoints (n x 3).")
    }

    points_num <- nrow(cloudpoints)
    points_idx <- 0:(points_num - 1)

    # filtration grid
    filtration <- list()
    for (vz in seq(filtration_angle_step, 180, by = filtration_angle_step)) {
      for (vy in c(0, 180)) {
        for (cr in seq(filtration_angle_step, 180, by = filtration_angle_step)) {
          filtration[[length(filtration) + 1]] <- c(vz, cr + vy)
        }
      }
    }

    # initial_vector_x from all edges
    initial_vector_x <- c(0, 0, 0)
    all_edge_vectors <- list()
    all_edge_idx <- all_edges

    if (nrow(all_edges) > 0) {
      for (i_v in seq_len(nrow(all_edges))) {
        s0 <- as.integer(all_edges[i_v, 1])
        t0 <- as.integer(all_edges[i_v, 2])
        edge_vector <- cloudpoints[t0 + 1L, ] - cloudpoints[s0 + 1L, ]
        initial_vector_x <- initial_vector_x + edge_vector
        all_edge_vectors[[length(all_edge_vectors) + 1]] <- edge_vector
      }
    }
    self$total_edges_num <- length(all_edge_vectors)

    # find farthest pair (upper triangular)
    max_distance <- 0
    initial_vector_y_idx0 <- c(0L, 0L)
    if (points_num >= 2) {
      for (i in 1:(points_num - 1)) {
        for (j in (i + 1):points_num) {
          diff <- cloudpoints[i, ] - cloudpoints[j, ]
          d <- sqrt(sum(diff^2))
          if (d > max_distance) {
            max_distance <- d
            initial_vector_y_idx0 <- c(i - 1L, j - 1L)
          }
        }
      }
    }

    iy <- initial_vector_y_idx0[1] + 1L
    jy <- initial_vector_y_idx0[2] + 1L
    initial_vector_y <- cloudpoints[iy, ] - cloudpoints[jy, ]

    if (self$vector_angle(initial_vector_x, initial_vector_y) >= 90) {
      initial_vector_y <- -initial_vector_y
    }

    initial_vector_z <- cross3(initial_vector_x, initial_vector_y)
    initial_vector_y <- cross3(initial_vector_x, initial_vector_z)

    if (is.null(self$initial_axes)) {
      self$initial_vector_x <- initial_vector_x
      self$initial_vector_y <- initial_vector_y
      self$initial_vector_z <- initial_vector_z
    }

    # compute edge angles
    m <- length(all_edge_vectors)
    two_related_angles <- matrix(0, nrow = m, ncol = 2)
    for (e_i in seq_len(m)) {
      edge_v <- all_edge_vectors[[e_i]]
      edge_z <- self$vector_angle(edge_v, self$initial_vector_z)
      edge_cross_vz_x <- self$vector_angle(cross3(edge_v, self$initial_vector_z), self$initial_vector_x)
      edge_y_flag <- self$vector_angle(edge_v, self$initial_vector_y) %/% 90
      two_related_angles[e_i, ] <- c(edge_z, edge_cross_vz_x + 180 * edge_y_flag)
    }

    # persistent betti numbers
    all_betti_num <- list()
    edges <- matrix(integer(0), ncol = 2)

    for (n in seq_along(filtration)) {
      snapshot_angle <- filtration[[n]]
      vz_thr <- snapshot_angle[1]
      phi_thr <- snapshot_angle[2]

      idx1 <- which(two_related_angles[, 1] < vz_thr)
      idx2 <- which(
        (two_related_angles[, 1] <= vz_thr) &
          (two_related_angles[, 1] > vz_thr - filtration_angle_step) &
          (two_related_angles[, 2] <= phi_thr)
      )
      snapshot_idx <- c(idx1, idx2)

      edges_temp <- all_edge_idx[snapshot_idx, , drop = FALSE]

      if (length(snapshot_idx) > 0) {
        two_related_angles <- two_related_angles[-snapshot_idx, , drop = FALSE]
        all_edge_idx <- all_edge_idx[-snapshot_idx, , drop = FALSE]
      }

      edges <- rbind(edges, edges_temp)

      if (nrow(edges) > 0 && nrow(edges_temp) == 0) {
        all_betti_num[[length(all_betti_num) + 1]] <- all_betti_num[[length(all_betti_num)]]
        next
      }

      betti_numbers <- self$path_homology(edges, points_idx, max_path)
      all_betti_num[[length(all_betti_num) + 1]] <- betti_numbers
    }

    all_betti_num
  }

  self
}


# ------------------------------------------------------------
# Optional: file-based wrappers
# ------------------------------------------------------------

input_cloudpoints <- function(data_file, save_path, args) {
  # data_file: CSV with an index column, coordinates columns, and last column as weight
  dat <- read.csv(data_file, header = TRUE, row.names = 1, check.names = FALSE)
  dat <- as.matrix(dat)
  cloudpoints <- dat[, 1:(ncol(dat) - 1), drop = FALSE]
  points_weight <- dat[, ncol(dat)]

  PH <- PathHomology()
  max_path <- as.integer(args$max_path)

  if (args$filtration_type == "distance") {
    define_filtration <- seq(0, as.numeric(args$max_distance) - 1e-9, by = 0.1)
    betti_num_all <- PH$persistent_path_homology(cloudpoints, points_weight, max_path, filtration = define_filtration)
    result <- list(
      max_distance = PH$max_distance,
      betti_num = betti_num_all,
      edges_num = PH$total_edges_num
    )
    saveRDS(result, file = save_path)
    return(invisible(result))
  }

  if (args$filtration_type == "angle") {
    betti_num_all <- PH$persistent_angle_path_homology(cloudpoints, points_weight, max_path,
                                                       filtration_angle_step = as.integer(args$angle_step))
    result <- list(
      betti_num = betti_num_all,
      initial_vector_x = PH$initial_vector_x,
      initial_vector_y = PH$initial_vector_y,
      initial_vector_z = PH$initial_vector_z,
      edges_num = PH$total_edges_num
    )
    saveRDS(result, file = save_path)
    return(invisible(result))
  }

  stop("Unknown filtration_type. Use 'distance' or 'angle'.")
}


input_digraph <- function(data_file, save_path, args) {
  # data_file: CSV with an index column; columns: coords..., start_idx, end_idx
  # Rows may contain NA; coords rows and edges rows can be mixed.
  df <- read.csv(data_file, header = TRUE, row.names = 1, check.names = FALSE, stringsAsFactors = FALSE)

  col_name <- colnames(df)
  d <- ncol(df)

  coords_df <- df[, 1:(d - 2), drop = FALSE]
  cloudpoints <- as.matrix(coords_df[complete.cases(coords_df), , drop = FALSE])

  start_col <- df[[d - 1]]
  end_col <- df[[d]]

  keep_edges <- which(!is.na(start_col) & !is.na(end_col))
  all_edges <- cbind(as.integer(start_col[keep_edges]), as.integer(end_col[keep_edges]))

  PH <- PathHomology()
  max_path <- as.integer(args$max_path)

  if (args$filtration_type == "distance") {
    betti_num_all <- PH$persistent_path_homology_from_digraph(cloudpoints, all_edges, max_path)
    result <- list(
      max_distance = PH$max_distance,
      betti_num = betti_num_all,
      edges_num = PH$total_edges_num
    )
    saveRDS(result, file = save_path)
    return(invisible(result))
  }

  if (args$filtration_type == "angle") {
    betti_num_all <- PH$persistent_angle_path_homology_from_digraph(
      cloudpoints, all_edges, max_path, filtration_angle_step = as.integer(args$angle_step)
    )
    result <- list(
      betti_num = betti_num_all,
      initial_vector_x = PH$initial_vector_x,
      initial_vector_y = PH$initial_vector_y,
      initial_vector_z = PH$initial_vector_z,
      edges_num = PH$total_edges_num
    )
    saveRDS(result, file = save_path)
    return(invisible(result))
  }

  stop("Unknown filtration_type. Use 'distance' or 'angle'.")
}


parse_args <- function(argv) {
  # Minimal parser for --key=value style args (no external packages).
  args <- list(
    input_type = "No",
    input_data = "cloudpoints.csv",
    filtration_type = "angle",
    max_distance = 5,
    angle_step = 30,
    save_name = "./result.rds",
    max_path = 2
  )

  if (length(argv) == 0) return(args)

  for (a in argv) {
    if (!startsWith(a, "--")) next
    kv <- strsplit(sub("^--", "", a), "=", fixed = TRUE)[[1]]
    key <- kv[1]
    val <- if (length(kv) >= 2) kv[2] else TRUE
    args[[key]] <- val
  }

  # type casting
  args$max_distance <- as.numeric(args$max_distance)
  args$angle_step <- as.integer(args$angle_step)
  args$max_path <- as.integer(args$max_path)

  args
}


main <- function(args) {
  if (args$input_type == "cloudpoints") {
    input_cloudpoints(args$input_data, args$save_name, args)
  } else if (args$input_type == "digraph") {
    input_digraph(args$input_data, args$save_name, args)
  } else {
    message("Internal usage: set --input_type=cloudpoints or --input_type=digraph")
  }
  invisible(NULL)
}


cli_main <- function() {
  argv <- gsub("~+~", " ", commandArgs(trailingOnly = TRUE), fixed = TRUE)
  args <- parse_args(argv)
  print(args)
  main(args)
}


# If you run this file via Rscript, uncomment:
# if (sys.nframe() == 0) {
#   cli_main()
#   message("End!")
# }

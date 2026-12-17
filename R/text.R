## ---- Tiles as containers for text: habitat notes (chapter 4) ---------------------------------

#' Code free text with a word list
#'
#' Old records carry their information in free text: a specimen label's
#' habitat note, an observer's remarks. This marks each text for each code
#' of a vocabulary, a list of facets, each a list of codes with a regular
#' expression. The vocabulary is plain to read and easy to audit: print the
#' texts that match a code and see whether they belong.
#'
#' @param text A character vector (case is ignored).
#' @param vocabulary A named list of facets, each a named list of patterns
#'   (Perl regular expressions), e.g. [seagrass_vocabulary].
#' @return A data frame of logical columns, one per code, plus `n_codes` and
#'   `n_facets` (how many codes and facets each text touches); the facet of
#'   each code is in `attr(, "facet")`.
#' @examples
#' code_text(c("Rocky tidepool, attached", "washed up on sandy beach"), seagrass_vocabulary)[, 1:4]
#' @export
code_text <- function(text, vocabulary) {
  text <- tolower(ifelse(is.na(text), "", text))
  codes <- unlist(lapply(vocabulary, names))
  facet <- rep(names(vocabulary), vapply(vocabulary, length, integer(1)))
  pats <- unlist(vocabulary, recursive = FALSE)
  m <- vapply(pats, function(p) grepl(p, text, perl = TRUE), logical(length(text)))
  if (is.null(dim(m))) m <- matrix(m, nrow = length(text))
  out <- as.data.frame(m)
  names(out) <- codes
  out$n_codes <- rowSums(m)
  out$n_facets <- rowSums(vapply(unique(facet), function(f) rowSums(m[, facet == f, drop = FALSE]) > 0, logical(length(text))))
  attr(out, "facet") <- stats::setNames(facet, codes)
  out
}

#' Profiles of coded text, tile by tile
#'
#' Pools the coded texts that fall in each tile and gives, for each code,
#' the share of the tile's texts that mention it. A single note rarely
#' describes more than a facet or two; pooled, the notes of a stretch of
#' shore describe the place. Repeated texts within a tile (the same note on
#' a run of numbered specimens) count once: numbers are ignored when
#' comparing.
#'
#' @param coded The result of [code_text()], one row per record.
#' @param tile A vector giving each record's tile.
#' @param text The texts that were coded (used to find repeats).
#' @return A list: `profiles` (data frame: `tile`, `n` texts, one share
#'   column per code, `facets` described by the pooled texts), `texts` (the
#'   distinct coded texts, with their tile), and `codes`, `facet`.
#' @export
tile_profiles <- function(coded, tile, text) {
  facet <- attr(coded, "facet")
  codes <- names(facet)
  keep <- coded$n_codes > 0
  H <- data.frame(tile = tile[keep], text = text[keep], coded[keep, c(codes, "n_codes", "n_facets")], check.names = FALSE)
  H <- H[!duplicated(paste(H$tile, gsub("[0-9.]+", "#", tolower(H$text)))), ]
  prof <- stats::aggregate(H[, codes], list(tile = H$tile), mean)
  prof$n <- as.numeric(table(H$tile)[as.character(prof$tile)])
  any_t <- stats::aggregate(H[, codes], list(tile = H$tile), any)
  prof$facets <- rowSums(vapply(unique(facet), function(f) apply(any_t[, codes[facet == f], drop = FALSE], 1, any), logical(nrow(any_t))))
  list(profiles = prof, texts = H, codes = codes, facet = facet)
}

#' How reproducible is a pooled profile?
#'
#' For each tile with at least `min_n` texts: split the texts at random into
#' halves many times and correlate the two halves' profiles (split-half
#' agreement); and correlate each single text with the profile of the rest of
#' its tile. High split-half and low single-text agreement mean the pooled
#' profile is stable while any one note is a poor guide.
#'
#' @param tp The result of [tile_profiles()].
#' @param min_n Smallest number of texts in a tile to be tested.
#' @param reps Number of random splits.
#' @param seed Random seed.
#' @return A data frame: `tile`, `n`, `split_half`, `single`.
#' @export
profile_reliability <- function(tp, min_n = 10, reps = 200, seed = 9) {
  old <- if (exists(".Random.seed", envir = globalenv())) get(".Random.seed", envir = globalenv()) else NULL
  on.exit(if (!is.null(old)) assign(".Random.seed", old, envir = globalenv()))
  set.seed(seed)
  H <- tp$texts; codes <- tp$codes
  big <- tp$profiles$tile[tp$profiles$n >= min_n]
  r <- function(a, b) suppressWarnings(stats::cor(a, b))
  sh <- vapply(big, function(t) {
    h <- as.matrix(H[H$tile == t, codes])
    mean(replicate(reps, { i <- sample(nrow(h), floor(nrow(h) / 2)); r(colMeans(h[i, , drop = FALSE]), colMeans(h[-i, , drop = FALSE])) }), na.rm = TRUE)
  }, numeric(1))
  one <- vapply(big, function(t) {
    h <- as.matrix(H[H$tile == t, codes])
    mean(vapply(seq_len(nrow(h)), function(i) r(h[i, ], colMeans(h[-i, , drop = FALSE])), numeric(1)), na.rm = TRUE)
  }, numeric(1))
  data.frame(tile = big, n = tp$profiles$n[match(big, tp$profiles$tile)], split_half = sh, single = one)
}

#' Figure: profiles of coded text as a grid of tiles by codes
#'
#' One row per tile, one column per code (grouped by facet), shaded by the
#' share of the tile's texts that mention the code.
#'
#' @param tp The result of [tile_profiles()].
#' @param order Optional vector of tile names, bottom to top (e.g. south to north).
#' @param labels Optional row labels, in the same order as `order`.
#' @param min_n Smallest number of texts for a tile to be shown.
#' @param high Color for 100%.
#' @param title Panel title.
#' @return A ggplot object.
#' @export
fig_profile_grid <- function(tp, order = NULL, labels = NULL, min_n = 8, high = "#08519c", title = NULL) {
  p <- tp$profiles[tp$profiles$n >= min_n, ]
  if (is.null(order)) order <- p$tile
  order <- order[order %in% p$tile]
  if (is.null(labels)) labels <- sprintf("%s (%d)", order, p$n[match(order, p$tile)])
  lab <- factor(labels[match(p$tile, order)], levels = labels)
  L <- do.call(rbind, lapply(seq_along(tp$codes), function(j) {
    data.frame(lab = lab, code = tp$codes[j], facet = tp$facet[j], share = 100 * p[[tp$codes[j]]])
  }))
  L$code <- factor(L$code, levels = tp$codes)
  L$facet <- factor(L$facet, levels = unique(tp$facet))
  ggplot(L, aes(.data$code, .data$lab, fill = .data$share)) + geom_tile(colour = "white", linewidth = 0.4) +
    geom_text(data = L[L$share >= 30, ], aes(label = round(.data$share)), size = 1.9, colour = "white") +
    scale_fill_gradient(low = "grey95", high = high, limits = c(0, 100), name = "% of the tile's texts") +
    facet_grid(. ~ facet, scales = "free_x", space = "free_x") + labs(x = NULL, y = NULL, title = title) +
    theme_minimal(base_size = 8) +
    theme(axis.text.x = element_text(angle = 40, hjust = 1, size = 6.5), axis.text.y = element_text(size = 6.5),
          panel.grid = element_blank(), strip.text = element_text(face = "bold", size = 7), legend.position = "bottom",
          legend.key.height = grid::unit(2.5, "mm"), legend.key.width = grid::unit(8, "mm"),
          legend.title = element_text(size = 6.5), legend.text = element_text(size = 6.5),
          plot.title = element_text(size = 8), plot.tag = element_text(face = "bold", size = 9))
}

#' Distance along a line network to the nearest of a set of nodes
#'
#' For every node of a line network, the distance along the line to the
#' nearest node of a set (where a plant was recorded growing, the nearest
#' boat ramp). Used in the document to ask whether drift washed ashore lies
#' near where the plant grows.
#'
#' @param network A network from [line_network()] (or `tiles$network`).
#' @param from Node ids of the set.
#' @return A numeric vector of distances in km, one per node (`Inf` where no
#'   node of the set is reachable).
#' @export
along_line_distance <- function(network, from) {
  nd <- network$nodes
  vid <- max(nd$id) + 1
  e2 <- rbind(network$edges[, c("a", "b", "w")], data.frame(a = vid, b = unique(from), w = 0))
  g2 <- igraph::graph_from_data_frame(e2, directed = FALSE, vertices = data.frame(name = c(nd$id, vid)))
  as.numeric(igraph::distances(g2, v = as.character(vid), to = as.character(nd$id), weights = e2$w)) / 1000
}

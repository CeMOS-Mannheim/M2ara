# Data for the clustering -------------------------------------------------------
#
# The fitted curves are sampled and normalised here (fast, in the app), the
# clustering itself runs in a background process (clusterAsync.R).

# A curve that rises no further than its own noise carries no shape. Such curves
# are not clustered: normalising them would divide by their range and turn noise
# into a pattern. They form a group of their own in the result instead.
#
# Everything else is clustered - including curves whose fit is uncertain. A poor
# fit still has a shape, and the shapes of the uncertain ones end up in a cluster
# of their own, which is a result and not a reason to hide them.
flatNoiseFactor <- 2

# above this the distance matrix (n^2 doubles) becomes too large for the app;
# a MALDI dataset has a few hundred real signals, the rest is noise
maxClusterFeatures <- 2000L

curveClusterData <- function(res) {
  fits <- getCurveFits(res)
  if (length(fits) == 0) {
    return(NULL)
  }

  # the shape of every fitted curve, for both fit engines
  curves <- MALDIcellassay::getFittedCurve(res)
  if (nrow(curves) == 0L) {
    return(NULL)
  }

  perFeature <- curves %>%
    group_by(.data$mzIdx) %>%
    summarise(range = diff(range(.data$intensity, na.rm = TRUE)),
              .groups = "drop")

  # the noise of the fit: a curve that does not rise above it has no shape
  sigma <- tryCatch({
    values <- MALDIcellassay:::.getSigmaFit(res)
    values[match(perFeature$mzIdx, seq_along(fits))]
  }, error = function(cond) rep(NA_real_, nrow(perFeature)))

  flat <- !is.finite(perFeature$range) |
    (is.finite(sigma) & perFeature$range <= flatNoiseFactor * sigma)
  # without a noise estimate (a curve that did not converge) the rise has to be
  # above what the plotting resolution can tell apart
  flat[!is.finite(sigma)] <- !is.finite(perFeature$range[!is.finite(sigma)]) |
    perFeature$range[!is.finite(sigma)] < 1e-6

  keep <- !flat

  if (sum(keep) < 2L) {
    return(NULL)
  }

  # subsample smooth fitted curve values (200 pts) to ~50 pts
  l <- lapply(which(keep), function(k) {
    i <- perFeature$mzIdx[k]
    d <- curves[curves$mzIdx == i, ]
    # every 4th point gives ~50 pts for a smooth sigmoid
    sel <- seq(1, nrow(d), by = 4)
    tibble(y = d$intensity[sel], x = d$conc[sel])
  })

  names(l) <- perFeature$mzIdx[keep]

  curves <- l %>%
    bind_rows(.id = "mzIdx") %>%
    group_by(mzIdx) %>%
    mutate(y = (y - min(y, na.rm = TRUE)) /
             (max(y, na.rm = TRUE) - min(y, na.rm = TRUE))) %>%
    ungroup()

  attr(curves, "features") <- sum(keep)
  # the flat ones are not clustered, but they belong in the result: the app shows
  # them as a group of their own
  attr(curves, "flat") <- as.numeric(perFeature$mzIdx[flat])

  curves
}

# the clustering itself (runs in the background process)
#
# distance = "sbd": shape only, curves may be shifted along the concentration
# axis (potency does not matter). distance = "euclidean": the curves have to run
# alike at the same concentration, so the potency counts.
clusterCurvesFromData <- function(curves, nClusters = 10,
                                  centroidMethod = "mean",
                                  distance = c("sbd", "euclidean"),
                                  progress = function(step) NULL) {
  distance <- match.arg(distance)

  progress("curves")

  # one distance matrix for all k values
  wide_mat <- curves %>%
    tidyr::pivot_wider(id_cols = mzIdx,
                       names_from = x,
                       values_from = y) %>%
    dplyr::arrange(as.numeric(mzIdx)) %>%
    dplyr::select(-mzIdx) %>%
    as.matrix()

  progress("distances")
  # the SBD distance is registered when dtwclust is loaded - in a fresh
  # background process it has not been loaded yet
  requireNamespace("dtwclust", quietly = TRUE)
  dm <- proxy::dist(wide_mat,
                    method = if (identical(distance, "sbd")) "SBD" else "euclidean")
  logInfo(distance, " distance matrix computed (", attr(dm, "Size"), " series)")

  method <- latrend::lcMethodDtwclust(response = "y",
                             time = "x",
                             id = "mzIdx",
                             distance = if (identical(distance, "sbd")) "sbd" else "L2",
                             centroid = centroidMethod,
                             seed = 42,
                             control = dtwclust::partitional_control(distmat = dm))

  methods <- latrend::lcMethods(method, nClusters = 2:nClusters)

  # one call per k, so the app can show how many of them are done
  ks <- 2:nClusters
  models <- tryCatch({
    fits <- lapply(seq_along(ks), function(i) {
      progress(sprintf("clustering %d/%d (k = %d)", i, length(ks), ks[i]))
      latrend::latrend(methods[[i]], data = curves, verbose = FALSE)
    })
    latrend::as.lcModels(fits)
  }, error = function(e) {
    logError("clustering failed: ", conditionMessage(e))
    logTrace()
    return(NULL)
  })

  progress("done")
  if (!is.null(models)) {
    logInfo("clustering done (", length(models), " models)")
  }
  models
}

# convenience: both steps in the current process (used by the tests)
clusterCurves <- function(res, nClusters = 10, centroidMethod = "mean") {
  logSetStage("cluster")
  logInfo("running clustering...")

  curves <- curveClusterData(res)
  if (is.null(curves)) {
    warning("No curve fits found. Cannot run clustering.")
    return(NULL)
  }

  models <- clusterCurvesFromData(curves, nClusters = nClusters,
                                  centroidMethod = centroidMethod)
  if (is.null(models)) {
    warning("Clustering failed.")
    return(NULL)
  }

  models
}


extractLaClusters <- function(models, k = 2) {
  model <- models[[k-1]]

  df <- tibble(mzIdx = as.numeric(latrend::ids(model)),
               cluster = latrend::trajectoryAssignments(model))
  return(df)
}

# The cluster of every feature, including the ones that were not clustered.
#
# latrend returns the assignments as a factor; the flat curves are added as the
# label "0", so the column is text for all rows and nothing of it disappears from
# the table.
clustersWithFlat <- function(clusters, flat) {
  clusters$cluster <- as.character(clusters$cluster)
  if (length(flat) == 0L) {
    return(clusters)
  }

  bind_rows(
    clusters,
    tibble(mzIdx = as.numeric(flat), cluster = rep("0", length(flat)))
  )
}

# Fitted curves per cluster, the way latrend plots them (one facet per cluster).
#
# plotly does not clip traces to the facet panel and the default strip band lies
# at the top of the panel, so curves would be drawn over it. The strip is drawn
# without a background and inside the panel, so nothing can be hidden by it.
plotClusters <- function(models, k) {
  model <- models[[k - 1]]

  p <- latrend::plot(model) +
    labs(y = "rel. Intensity [arb. u.]",
         x = "Log10 Concentration",
         title = "Curves per cluster") +
    m2araTheme() +
    theme(strip.background = element_blank(),
          strip.text = element_text(hjust = 0, colour = "grey40"))

  ggplotly(normaliseCentroids(applyClusterColours(p))) %>% plotly::layout(margin = m2araPlotMargin())
}


plotTraj <- function(models, k) {
  model <- models[[k-1]]

  p <- latrend::plotClusterTrajectories(model) +
    labs(y = "rel. Intensity [arb. u.]",
         x = "Log10 Concentration",
         title = "Average Trajectories") +
    m2araTheme()

  ggplotly(normaliseCentroids(applyClusterColours(p))) %>% plotly::layout(margin = m2araPlotMargin())
}

plotClusterMetrics <- function(models) {
  nClust <- length(models) + 1  # models go from k=2..n
  p <- latrend::plotMetric(models, c("ASW", "Dunn", "DaviesBouldin", "WRSS")) +
    m2araTheme() +
    facet_wrap(~Metric,
               scales = "free_y",
               nrow = 1) +
    scale_x_continuous(breaks = seq(2, nClust, by = 2))

    ggplotly(p) %>% plotly::layout(margin = m2araPlotMargin())
}
# Which k do the metrics suggest?
#
# Three indices point to a k: the silhouette (ASW, larger is better), Dunn
# (larger is better) and Davies-Bouldin (smaller is better). All three work with
# the SBD distances. The suggestion is the k the most of them agree on, with the
# silhouette breaking a tie - it is the most reliable of the three. WRSS is not
# used, it decreases with every cluster and would always vote for the maximum k.
suggestClusters <- function(models) {
  ks <- seq_len(length(models)) + 1L  # models are k = 2..n

  metricOf <- function(name) {
    tryCatch(as.numeric(latrend::metric(models, name)),
             error = function(e) rep(NA_real_, length(ks)))
  }

  asw <- metricOf("ASW")
  dunn <- metricOf("Dunn")
  db <- metricOf("DaviesBouldin")

  if (length(asw) != length(ks) || all(is.na(asw))) {
    return(NULL)
  }

  bestOf <- function(values, better = c("max", "min")) {
    if (length(values) != length(ks) || all(is.na(values))) {
      return(NA_integer_)
    }
    if (match.arg(better) == "max") ks[which.max(values)] else ks[which.min(values)]
  }

  votes <- c(asw = bestOf(asw, "max"),
             dunn = bestOf(dunn, "max"),
             db = bestOf(db, "min"))
  votes <- votes[!is.na(votes)]

  counts <- table(votes)
  top <- names(counts)[counts == max(counts)]

  k <- if (length(top) == 1L) {
    as.integer(top)
  } else if (as.character(votes[["asw"]]) %in% top) {
    votes[["asw"]]
  } else {
    as.integer(top[1L])
  }

  agreeing <- names(votes)[votes == k]
  list(k = k,
       asw = asw[ks == k],
       agree = agreeing,
       best = votes)
}

# text for the app
suggestClustersText <- function(models) {
  suggestion <- suggestClusters(models)
  if (is.null(suggestion)) {
    return("")
  }

  agree <- suggestion$agree
  if (length(agree) == 0L) {
    agree <- "silhouette"
  }

  label <- c(asw = "Silhouette", dunn = "Dunn", db = "Davies-Bouldin")[agree]
  if (any(is.na(label))) {
    label <- label[!is.na(label)]
  }

  sprintf("Suggested k: %d (%s %s, silhouette %.2f)",
          suggestion$k,
          paste(label, collapse = " and "),
          if (length(agree) == 1L) "suggests" else "agree",
          suggestion$asw)
}
# The centroid of the SBD/DBA clustering is a shape prototype, not the mean of
# its members, so its values can lie outside the 0..1 range of the curves. It is
# scaled to the same range as the individual curves, which puts it in the middle
# of its cluster again.
normaliseCentroids <- function(p) {
  for (i in seq_along(p$layers)) {
    d <- p$layers[[i]]$data
    if (is.null(d) || !all(c("x", "y", "Cluster") %in% names(d)) ||
        "mzIdx" %in% names(d)) {
      next
    }

    p$layers[[i]]$data <- d %>%
      dplyr::group_by(.data$Cluster) %>%
      dplyr::mutate(
        y = (y - min(y, na.rm = TRUE)) /
          (max(y, na.rm = TRUE) - min(y, na.rm = TRUE))
      ) %>%
      dplyr::ungroup()
  }

  p
}
# Cluster colours from the Okabe-Ito palette.
#
# The feature comparison uses the first four Okabe-Ito colours (#D55E00, #009E73,
# #CC79A7, #0072B2), so the clusters take the remaining ones: a feature and a
# cluster never share a colour, which would suggest a relation that does not
# exist. The colours follow the cluster labels (A first), so a cluster keeps its
# colour when k changes.
clusterPalette <- function(n) {
  palette <- c(
    "#E69F00", "#56B4E9", "#F0E442", "#8C564B", "#999999",
    "#000000", "#0072B2", "#D55E00", "#009E73", "#CC79A7"
  )
  rep(palette, length.out = n)
}

# colours named by cluster label, ordered as the labels appear
clusterColourScale <- function(labels) {
  labels <- sort(unique(labels))
  stats::setNames(clusterPalette(length(labels)), labels)
}
# cluster labels used by a latrend plot (the data sits in p$data or a layer)
plotClusterLabels <- function(p) {
  d <- p$data
  if (is.null(d) || !"Cluster" %in% names(d)) {
    for (layer in p$layers) {
      if (!is.null(layer$data) && "Cluster" %in% names(layer$data)) {
        d <- layer$data
        break
      }
    }
  }
  if (is.null(d) || !"Cluster" %in% names(d)) {
    return(NULL)
  }
  as.character(d$Cluster)
}

# give a plot the cluster colours of the app palette
applyClusterColours <- function(p) {
  labels <- plotClusterLabels(p)
  if (is.null(labels) || length(labels) == 0L) {
    return(p)
  }
  p + ggplot2::scale_colour_manual(values = clusterColourScale(labels))
}
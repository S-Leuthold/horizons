# tests/testthat/test-select-neighbours.R
# Tests for nearest_neighbours(), the twin rule, draw_neighbours() and
# cluster_targets(): the rule of select_training().


## =============================================================================
## Helpers
## =============================================================================

#' Pool and target scores in the default space, the pool on the targets' columns
#' @noRd
fixture_scores <- function(n_pool = 60, ncomp = 4L, seed = 1) {

  fx <- select_fixture(n_pool = n_pool, seed = seed)
  rc <- pool_on_targets(fx)
  tm <- axis_matrix(fx$targets)
  sp <- space_on(rc$matrix, rc$wavenumbers, ncomp = ncomp)
  st <- project_similarity(sp, tm$matrix, tm$wavenumbers)

  list(fx = fx, space = sp, Sp = sp$scores, St = st)

}

#' Brute-force distance matrix, targets by pool
#' @noRd
brute_distance <- function(St, Sp, metric = "euclidean", sdev = NULL) {

  if (metric == "mahalanobis") {
    St <- sweep(St, 2, sdev, "/")
    Sp <- sweep(Sp, 2, sdev, "/")
    metric <- "euclidean"
  }

  if (metric == "euclidean") {
    D <- as.matrix(stats::dist(rbind(St, Sp)))[seq_len(nrow(St)), nrow(St) + seq_len(nrow(Sp))]
  } else {
    num <- St %*% t(Sp)
    den <- outer(sqrt(rowSums(St^2)), sqrt(rowSums(Sp^2)))
    D   <- 1 - num / den
  }

  dimnames(D) <- list(rownames(St), rownames(Sp))
  D

}


## =============================================================================
## nearest_neighbours()
## =============================================================================

test_that("nearest_neighbours() matches brute force for euclidean", {

  s  <- fixture_scores()
  nn <- nearest_neighbours(s$St, s$Sp, k = 5L, metric = "euclidean")
  D  <- brute_distance(s$St, s$Sp)

  expect_identical(dim(nn$ids),  c(nrow(s$St), 5L))
  expect_identical(dim(nn$dist), c(nrow(s$St), 5L))
  expect_identical(rownames(nn$ids), rownames(s$St))

  for (i in seq_len(nrow(s$St))) {

    o <- order(D[i, ])[1:5]
    expect_identical(nn$ids[i, ], colnames(D)[o])
    expect_equal(nn$dist[i, ], unname(D[i, o]), tolerance = 1e-10)

  }

})


test_that("nearest_neighbours() mahalanobis is euclidean on sdev-scaled scores", {

  s  <- fixture_scores()
  nn <- nearest_neighbours(s$St, s$Sp, k = 5L, metric = "mahalanobis", sdev = s$space$sdev)
  D  <- brute_distance(s$St, s$Sp, metric = "mahalanobis", sdev = s$space$sdev)

  for (i in seq_len(nrow(s$St))) {

    o <- order(D[i, ])[1:5]
    expect_identical(nn$ids[i, ], colnames(D)[o])
    expect_equal(nn$dist[i, ], unname(D[i, o]), tolerance = 1e-10)

  }

})


test_that("nearest_neighbours() cosine matches brute force", {

  s  <- fixture_scores()
  nn <- nearest_neighbours(s$St, s$Sp, k = 5L, metric = "cosine")
  D  <- brute_distance(s$St, s$Sp, metric = "cosine")

  for (i in seq_len(nrow(s$St))) {

    o <- order(D[i, ])[1:5]
    expect_identical(nn$ids[i, ], colnames(D)[o])
    expect_equal(nn$dist[i, ], unname(D[i, o]), tolerance = 1e-10)

  }

})


test_that("nearest_neighbours() cosine gives a pool row on the centroid an NA distance, last", {

  ## p3 sits on the centroid and p4 a rounding error off it: neither has a
  ## defined angle, so both get NA (not NaN, and not the angle p4's direction
  ## would give, which ties it with p1) and sort after the rows that have one
  Sp <- rbind(p1 = c(1, 0), p2 = c(0, 1), p3 = c(0, 0), p4 = c(1e-20, 0))
  St <- rbind(t1 = c(1, 0.1))

  nn <- nearest_neighbours(St, Sp, k = 4L, metric = "cosine")

  expect_identical(unname(nn$ids[1, ]), c("p1", "p2", "p3", "p4"))
  expect_equal(unname(nn$dist[1, 1:2]), 1 - c(1, 0.1) / sqrt(1.01), tolerance = 1e-12)
  expect_identical(unname(nn$dist[1, 3:4]), c(NA_real_, NA_real_))

})


test_that("nearest_neighbours() chunked equals unchunked", {

  s  <- fixture_scores()
  a  <- nearest_neighbours(s$St, s$Sp, k = 7L, metric = "euclidean")
  b  <- nearest_neighbours(s$St, s$Sp, k = 7L, metric = "euclidean", chunk_size = 3L)

  expect_identical(a$ids, b$ids)
  expect_equal(a$dist, b$dist, tolerance = 1e-12)

  ## Each chunk's distances are released once they are read: its targets'
  ## distances to every pool row, 8 bytes each
  released <- numeric(0)
  local_mocked_bindings(collect_released = function(bytes, at = SELECT_COLLECT_BYTES) {
    released <<- c(released, bytes)
    invisible(FALSE)
  })

  nearest_neighbours(s$St, s$Sp, k = 7L, metric = "euclidean", chunk_size = 3L)

  sizes <- lengths(split(seq_len(nrow(s$St)), ceiling(seq_len(nrow(s$St)) / 3L)))
  expect_identical(released, 8 * nrow(s$Sp) * as.numeric(sizes))

})


test_that("collect_released() collects from its threshold and not below it", {

  expect_false(collect_released(1, at = 2))
  expect_true(collect_released(2, at = 2))

  ## and collects silently
  expect_identical(utils::capture.output(collect_released(2, at = 2), type = "message"), character(0))

  ## A small call's chunks are left to R
  expect_false(collect_released(SELECT_COLLECT_BYTES - 1))
  expect_true(collect_released(SELECT_COLLECT_BYTES))

})


test_that("nearest_neighbours() returns the same when every chunk is collected", {

  ## A smoke test of the collection branch, not a proof of equality: gc()
  ## changes no value, so the identity holds whatever the branch does. It
  ## catches a release that frees something the next chunk still reads.
  s <- fixture_scores()
  a <- nearest_neighbours(s$St, s$Sp, k = 7L, metric = "euclidean", chunk_size = 3L)

  local_mocked_bindings(SELECT_COLLECT_BYTES = 0)
  b <- nearest_neighbours(s$St, s$Sp, k = 7L, metric = "euclidean", chunk_size = 3L)

  expect_identical(a, b)

})


test_that("nearest_neighbours() returns accurate small distances, not the identity's", {

  ## Arrange: score vectors far from the origin but a hair apart. The
  ## |a|^2 + |b|^2 - 2ab identity cancels to about sqrt(eps) * |a| here,
  ## which is the regime the twin rule makes its decisions in.
  set.seed(11)
  base <- matrix(stats::rnorm(6, mean = 1e4, sd = 10), nrow = 1)

  Sp <- rbind(p1 = base[1, ], p2 = base[1, ] + 1e-6, p3 = base[1, ] + 50)
  St <- rbind(t1 = base[1, ] + 5e-7)

  nn    <- nearest_neighbours(St, Sp, k = 2L, metric = "euclidean")
  truth <- sqrt(colSums((t(Sp[nn$ids[1, ], , drop = FALSE]) - St[1, ])^2))

  ## Relative agreement, not absolute: the identity's answer here is wrong
  ## by orders of magnitude, so a loose absolute tolerance would not see it.
  expect_equal(unname(nn$dist[1, ]) / unname(truth), c(1, 1), tolerance = 1e-6)
  expect_gt(nn$dist[1, 1], 0)

})


test_that("nearest_neighbours() returns the k in the recomputed order, not the screen's", {

  ## Arrange: a five-member near-duplicate cluster a few times 1e-7 apart,
  ## far from the origin. The screening identity's ranking of these is noise,
  ## and the recomputed distances used to be written back in its order, so
  ## `dist` came out unsorted and column one was not the nearest row.

  set.seed(13)
  base <- matrix(stats::rnorm(6, mean = 1e4, sd = 10), nrow = 1)
  off  <- c(p1 = 0, p2 = 3e-7, p3 = 1e-7, p4 = 2e-7, p5 = 4e-7)

  Sp <- do.call(rbind, lapply(off, function(o) base[1, ] + o))
  Sp <- rbind(Sp, far = base[1, ] + 10)
  St <- rbind(t1 = base[1, ] + 1.5e-7)

  nn <- nearest_neighbours(St, Sp, k = 5L, metric = "euclidean")

  truth <- sort(sqrt(colSums((t(Sp) - St[1, ])^2)))

  expect_false(is.unsorted(nn$dist[1, ]))
  expect_identical(nn$ids[1, ], names(truth)[1:5])
  expect_equal(nn$dist[1, ] / unname(truth[1:5]), rep(1, 5), tolerance = 1e-6)

  ## The rank-one row is the true minimum, which is what the twin rule and
  ## the target_distances `nearest` column both read.
  expect_identical(unname(nn$ids[1, 1]), "p3")

})


## =============================================================================
## The twin rule: twin_reference(), twin_flags() and twin_tibble()
## =============================================================================
## As draw_neighbours() composes them: the reference over the draw's width
## (twin_reference_width() of the measured rows), the flags against it.

test_that("the twin rule flags the exact twin and nothing else", {

  s     <- fixture_scores()
  n_ref <- twin_reference_width(nrow(s$Sp))
  nn    <- nearest_neighbours(s$St, s$Sp, k = n_ref, metric = "euclidean")

  ## nearest_neighbours() puts the exact twin first, at distance zero
  expect_identical(unname(nn$ids[s$fx$twin_id, 1]), s$fx$twin_pool_id)
  expect_lt(unname(nn$dist[s$fx$twin_id, 1]), 1e-8)

  ref  <- twin_reference(nn$dist, k_ref = n_ref)
  flag <- twin_flags(nn$dist, ref, ratio = 0.05)

  expect_identical(sum(flag), 1L)
  expect_true(flag[s$fx$twin_id, 1])

  tw <- twin_tibble(target_id = s$fx$twin_id, pool_id = nn$ids[flag], distance = nn$dist[flag],
                    rank = 1L, reference = unname(ref[s$fx$twin_id]))

  expect_s3_class(tw, "tbl_df")
  expect_named(tw, c("target_id", "pool_id", "distance", "rank", "reference_distance", "reason"))
  expect_identical(tw$pool_id, s$fx$twin_pool_id)
  expect_identical(tw$reason, "exact")

})


test_that("the twin reference is the 75th percentile, and each neighbour is measured against it", {

  ## Arrange: a pool of three measured rows, whose width is all three. Target
  ## a has one close row against a 75th percentile of 1.1; target b's
  ## neighbourhood is uniformly tight.
  d     <- rbind(a = c(0.10, 1.00, 1.2), b = c(0.5, 0.6, 0.7))
  n_ref <- twin_reference_width(3L)

  ref <- twin_reference(d, k_ref = n_ref)

  expect_identical(n_ref, 3L)
  expect_equal(ref, c(a = 1.1, b = 0.65))
  expect_false(any(twin_flags(d, ref, ratio = 0.05)))

  hit <- twin_flags(d, ref, ratio = 0.20)
  expect_identical(which(hit), 1L)

  tw <- twin_tibble(target_id = "a", pool_id = "x", distance = d[["a", 1]], rank = 1L,
                    reference = ref[["a"]])
  expect_identical(tw$reason, "neighbourhood")
  expect_equal(tw$reference_distance, 1.1)

})


test_that("a replicate majority of the draw's width cannot set its own reference", {

  ## Arrange: a library-sized pool, so the width is SELECT_TWIN_REF (50).
  ## Thirty scans of the target among its 50 nearest, one of them an exact
  ## copy, then twenty ordinary rows: the replicates are the majority, so
  ## the median is a replicate's own distance; the 75th percentile is not.
  d     <- rbind(a = c(0, rep(1e-3, 29), seq(0.3, 0.5, length.out = 20)))
  n_ref <- twin_reference_width(200L)

  ref <- twin_reference(d, k_ref = n_ref)

  expect_identical(n_ref, SELECT_TWIN_REF)
  expect_equal(unname(ref), unname(stats::quantile(d[1, ], 0.75)))
  expect_identical(which(twin_flags(d, ref, ratio = 0.05)[1, ]), 1:30)

  ## Over a width the cluster fills, the cluster is its own reference, and
  ## only the exact copy is flagged
  narrow <- twin_reference(d, k_ref = 5L)
  expect_identical(which(twin_flags(d, narrow, ratio = 0.05)[1, ]), 1L)

})


test_that("the twin rule flags every member of a replicate cluster, not just the first", {

  ## The case a first-to-second-nearest gap rule cannot see: three rows all
  ## at essentially zero, so d1 / d2 is about one and no gap opens. A pool of
  ## seven measured rows, whose width is four.
  d     <- rbind(a = c(0.001, 0.0012, 0.0015, 1.0, 1.1, 1.2, 1.3))
  n_ref <- twin_reference_width(7L)

  ref  <- twin_reference(d, k_ref = n_ref)
  flag <- twin_flags(d, ref, ratio = 0.05)

  expect_identical(n_ref, 4L)
  expect_identical(which(flag[1, ]), 1:3)

  tw <- twin_tibble(target_id = rep("a", 3), pool_id = c("r1", "r2", "r3"), distance = d[1, 1:3],
                    rank = 1:3, reference = rep(unname(ref), 3))
  expect_true(all(tw$reason == "neighbourhood"))

})


test_that("the twin reference is taken over the draw's width, so a wider fetch does not move the flags", {

  ## A target short of k fetches past the width (draw_neighbours()'s spares);
  ## its reference and flags are those of the width alone
  core  <- rbind(a = c(0.01, seq(1, 2, length.out = 49)))
  spare <- cbind(core, rbind(a = seq(2.1, 3, length.out = 10)))
  n_ref <- twin_reference_width(200L)

  a <- twin_reference(core,  k_ref = n_ref)
  b <- twin_reference(spare, k_ref = n_ref)

  expect_identical(a, b)
  expect_identical(which(twin_flags(core, a, ratio = 0.05)), 1L)
  expect_identical(which(twin_flags(spare, b, ratio = 0.05)), 1L)

})


test_that("the twin rule does not flag an NA distance", {

  ## A cosine target on the pool's centroid has no defined angle to anything.
  ## NA is not zero and not below the reference; it is unknown.
  d <- rbind(a = c(NA_real_, NA_real_, NA_real_))

  ref <- twin_reference(d, k_ref = twin_reference_width(3L))

  expect_false(any(twin_flags(d, ref, ratio = 0.05)))

})


test_that("twin_reference() has no width of its own: it takes the one the draw gives it", {

  d <- rbind(a = seq(0.1, 2, length.out = 20))

  ## No default to fall back on, so it cannot be taken over a width the draw
  ## never uses
  expect_error(twin_reference(d), "k_ref")

  expect_equal(twin_reference(d, k_ref = 8L), c(a = unname(stats::quantile(d[1, 1:8], 0.75))))

})


## =============================================================================
## is_exact_copy()
## =============================================================================

test_that("is_exact_copy() is zero distance to rounding, relative to the reference", {

  ## Zero, and the ~1e-16 a copy reaching the space by two paths lands at
  expect_true(is_exact_copy(0, 4))
  expect_true(is_exact_copy(1e-16, 4))

  ## A replicate scan is close but is not a copy
  expect_false(is_exact_copy(5e-3, 4))
  expect_false(is_exact_copy(1e-6, 4))

  ## The tolerance scales with the reference, and a zero reference leaves
  ## only an exact zero
  expect_true(is_exact_copy(1e-10, 1e3))
  expect_false(is_exact_copy(1e-10, 1e-3))
  expect_true(is_exact_copy(0, 0))
  expect_false(is_exact_copy(1e-16, 0))

  ## Unknown is not a copy; the reference recycles
  expect_identical(is_exact_copy(c(NA, 0, 1), 4), c(FALSE, TRUE, FALSE))

})


## =============================================================================
## twin_reference_width()
## =============================================================================

test_that("twin_reference_width() is the fixed width, capped at a quarter of the measured rows", {

  ## A real library: the fixed width binds, whatever its size
  expect_identical(twin_reference_width(17590L), SELECT_TWIN_REF)
  expect_identical(twin_reference_width(200L),   50L)

  ## Under 200 measured rows the cap binds, so the reference stays local.
  ## 63 is the replicate fixture, where scope = "global" used to take 50.
  expect_identical(twin_reference_width(199L), 49L)
  expect_identical(twin_reference_width(63L),  15L)

  ## The floor keeps a percentile meaningful on a tiny pool, and the width
  ## never exceeds the rows there are
  expect_identical(twin_reference_width(12L), 4L)
  expect_identical(twin_reference_width(3L),  3L)

  ## twin_ref is the width before the cap
  expect_identical(twin_reference_width(10000L, twin_ref = 20L), 20L)
  expect_identical(twin_reference_width(40L,    twin_ref = 20L), 10L)

})


## =============================================================================
## resolve_k()
## =============================================================================

test_that("resolve_k() expands a scalar and honours a named vector", {

  expect_identical(resolve_k(5, c("clay", "oc")),               c(clay = 5L, oc = 5L))
  expect_identical(resolve_k(c(clay = 12, oc = 6), c("clay", "oc")), c(clay = 12L, oc = 6L))

  ## Order follows properties, not the names of k
  expect_identical(resolve_k(c(oc = 6, clay = 12), c("clay", "oc")), c(clay = 12L, oc = 6L))

})


test_that("missing_k() is the one rule for a named k, as a finding", {

  ## An unnamed scalar needs nothing; anything else needs an entry for every
  ## property, and an unnamed vector has none
  expect_identical(missing_k(5, c("clay", "oc")), character())
  expect_identical(missing_k(c(clay = 5, oc = 6), c("clay", "oc")), character())
  expect_match(missing_k(c(clay = 5), c("clay", "oc")), "missing \"oc\"", fixed = TRUE)
  expect_match(missing_k(c(5, 6), c("clay", "oc")), "missing \"clay\" and \"oc\"", fixed = TRUE)

})


## =============================================================================
## draw_neighbours()
## =============================================================================

test_that("draw_neighbours() gives k rows per target per property, all measured", {

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay", "oc")]

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = 5L,
                         properties = c("clay", "oc"), metric = "euclidean")

  m <- out$membership
  expect_s3_class(m, "tbl_df")
  expect_named(m, c("target_id", "property", "space", "pool_id", "distance", "rank", "retained"))
  expect_true(all(m$space == "all"))

  ## k retained per target and property; the other targets' twins a target
  ## passed are kept too, unretained, and the ranks run in distance order
  ## over both
  kept <- m[m$retained, ]
  expect_true(all(table(kept$target_id, kept$property) == 5L))
  expect_false(any(m$pool_id[!m$retained] %in% kept$pool_id))

  for (g in split(m, paste(m$target_id, m$property))) {
    expect_identical(g$rank, seq_len(nrow(g)))
    expect_false(is.unsorted(g$distance))
  }

  oc_rows <- m$pool_id[m$property == "oc"]
  expect_false(any(is.na(rsp$oc[match(oc_rows, rsp$sample_id)])))

})


test_that("draw_neighbours() takes a named k per property", {

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay", "oc")]

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = c(clay = 10L, oc = 4L),
                         properties = c("clay", "oc"), metric = "euclidean")

  kept   <- out$membership[out$membership$retained, ]
  counts <- table(kept$target_id, kept$property)
  expect_true(all(counts[, "clay"] == 10L))
  expect_true(all(counts[, "oc"]   == 4L))

})


test_that("draw_neighbours() excludes the twin from its target's rows and reports it", {

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay", "oc")]

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = 5L,
                         properties = "clay", metric = "euclidean", twin_ratio = 0.05)

  twin_rows <- out$membership[out$membership$target_id == s$fx$twin_id, ]
  expect_identical(nrow(twin_rows), 5L)
  expect_false(s$fx$twin_pool_id %in% twin_rows$pool_id)

  expect_identical(out$exclusions$target_id, s$fx$twin_id)
  expect_identical(out$exclusions$pool_id,   s$fx$twin_pool_id)

})


test_that("draw_neighbours() flags the whole replicate cluster at k below its size", {

  ## The regression: with four self-rows in a neighbourhood of five, the
  ## reference the rule used to take was itself a replicate distance, and one
  ## row was flagged instead of four. The reference is now a fixed width,
  ## wider than the cluster and independent of k, so the same four rows are
  ## flagged whether k is 3, 5 or 10, none of them is in the twin target's
  ## neighbourhood, and the draw still reaches k with no short draw.

  fxr <- select_fixture(n_pool = 60, seed = 3, n_replicates = 3)
  rc  <- pool_on_targets(fxr)
  tm  <- axis_matrix(fxr$targets)
  sp  <- space_on(rc$matrix, rc$wavenumbers, ncomp = 4L)
  st  <- project_similarity(sp, tm$matrix, tm$wavenumbers)
  rsp <- fxr$pool$data$analysis[, c("sample_id", "clay")]

  self <- c(fxr$twin_pool_id, fxr$replicate_pool_ids)

  for (k in c(3L, 5L, 10L)) {

    out  <- draw_neighbours(st, sp$scores, responses = rsp, k = k,
                            properties = "clay", metric = "euclidean", twin_ratio = 0.05)
    mine <- out$membership[out$membership$target_id == fxr$twin_id, ]

    expect_setequal(out$exclusions$pool_id[out$exclusions$target_id == fxr$twin_id], self)
    expect_identical(nrow(mine), k)
    expect_false(any(self %in% mine$pool_id))
    expect_identical(nrow(out$short_draws), 0L)

  }

})


test_that("draw_neighbours() fetches past an excluded twin so its target still reaches k", {

  ## Arrange: k at least the twin reference's width, so the first pass
  ## fetches exactly k columns, and the twin among them leaves its target one
  ## short. The pool has measured rows to spare.
  s   <- fixture_scores(n_pool = 60)
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay")]
  k   <- 20L

  expect_gte(k, twin_reference_width(nrow(rsp)))
  expect_lt(k, nrow(rsp))

  ## Act
  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = k,
                         properties = "clay", metric = "euclidean", twin_ratio = 0.05)

  ## Assert: the twin is excluded, and its target still drew k rows
  mine <- out$membership[out$membership$target_id == s$fx$twin_id, ]

  expect_identical(out$exclusions$pool_id[out$exclusions$target_id == s$fx$twin_id],
                   s$fx$twin_pool_id)
  expect_identical(nrow(mine), k)
  expect_false(s$fx$twin_pool_id %in% mine$pool_id)
  expect_identical(nrow(out$short_draws), 0L)

})


test_that("draw_neighbours() fetches enough spares for a target whose copies fill its reference", {

  ## Arrange: four exact copies of the one target in a 20-row pool. The twin
  ## reference is a quarter of the rows wide, 5, so it holds the four copies
  ## and one ordinary row, and its 75th percentile is zero: the copies are
  ## flagged on distance zero alone. At k = 5 the first pass keeps one row of
  ## five, so the second has to fetch the four copies' worth again.
  St <- matrix(c(0, 0), nrow = 1, dimnames = list("T1", NULL))
  Sp <- rbind(matrix(0, nrow = 4, ncol = 2), cbind(seq_len(16), 0))
  rownames(Sp) <- c(sprintf("C%d", 1:4), sprintf("P%02d", 1:16))
  rsp <- tibble::tibble(sample_id = rownames(Sp), clay = seq_len(20))

  expect_identical(twin_reference_width(20L), 5L)

  ## Act
  out <- draw_neighbours(St, Sp, responses = rsp, k = 5L, properties = "clay",
                         metric = "euclidean")

  ## Assert: every copy excluded as exact, and the five nearest others drawn
  expect_setequal(out$exclusions$pool_id, sprintf("C%d", 1:4))
  expect_true(all(out$exclusions$reason == "exact"))
  expect_identical(out$membership$pool_id, sprintf("P%02d", 1:5))
  expect_identical(nrow(out$short_draws), 0L)

})


test_that("draw_neighbours() treats an undefined cosine target as a failed draw", {

  ## A target sitting on the pool's centroid has no defined angle to any pool
  ## row, so every distance is NA and order() falls back on the pool's own
  ## row order. Drawing pool rows 1..k for it would be the silent failure.

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay")]

  St <- s$St
  St[1, ] <- 0

  ## Recorded, not raised: the verb reports it, with the other short draws
  expect_no_warning(out <- draw_neighbours(St, s$Sp, responses = rsp, k = 5L,
                                           properties = "clay", metric = "cosine"))

  bad <- rownames(St)[1]

  expect_false(bad %in% out$membership$target_id)
  expect_false(bad %in% out$target_distances$target_id)

  sd_tbl <- out$short_draws[out$short_draws$target_id == bad, ]
  expect_identical(nrow(sd_tbl), 1L)
  expect_identical(sd_tbl$k_drawn, 0L)
  expect_match(sd_tbl$reason, "no defined distance")

  ## And the targets that do have an angle are drawn as usual
  expect_identical(length(unique(out$membership$target_id)), nrow(St) - 1L)

})


test_that("draw_neighbours() records the nearest and mean-of-k distance per target", {

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay", "oc")]

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = 5L,
                         properties = "clay", metric = "euclidean")

  td <- out$target_distances
  expect_named(td, c("target_id", "property", "space", "nearest", "mean_k"))
  expect_identical(nrow(td), nrow(s$St))
  expect_true(all(td$nearest <= td$mean_k))

})


test_that("draw_neighbours() records a short draw rather than returning a thin neighbourhood", {

  ## Arrange: k equal to the measured rows, so there is no spare to replace
  ## the twin with.
  s   <- fixture_scores(n_pool = 60)
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay")]
  k   <- nrow(rsp)

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = k,
                         properties = "clay", metric = "euclidean", twin_ratio = 0.05)

  sd_tbl <- out$short_draws
  expect_named(sd_tbl, c("target_id", "property", "k_requested", "k_drawn", "reason"))
  expect_gte(nrow(sd_tbl), 1L)
  expect_true(s$fx$twin_id %in% sd_tbl$target_id)
  expect_true(all(sd_tbl$property    == "clay"))
  expect_true(all(sd_tbl$k_requested == as.integer(k)))
  expect_true(all(sd_tbl$k_drawn     <  as.integer(k)))

  ## The record accounts for the shortfall exactly: no target keeps any
  ## target's twin (#149), so with every measured row fetched each target
  ## keeps all but the twins, and records that many
  twins <- unique(out$exclusions$pool_id)
  kept  <- out$membership[out$membership$retained, ]

  expect_setequal(sd_tbl$target_id, rownames(s$St))
  expect_true(all(sd_tbl$k_drawn == as.integer(k) - length(twins)))
  expect_true(all(table(kept$target_id) == as.integer(k) - length(twins)))

})


test_that("draw_neighbours() fetches spares for a target that drew another target's twin (#149)", {

  ## Two targets, one of which is a pool row's copy. The other drew that
  ## row as an ordinary neighbour; it is the first target's twin, so no
  ## target keeps it, and the second target takes a spare instead
  Sp <- cbind(c(0, 1, 2, 3, 4, 5, 6, 7, 8, 9), 0)
  rownames(Sp) <- sprintf("P%02d", 1:10)
  St <- rbind(T1 = c(0, 0), T2 = c(0.4, 0))
  rsp <- tibble::tibble(sample_id = rownames(Sp), clay = 1:10)

  out <- draw_neighbours(St, Sp, responses = rsp, k = 3L, properties = "clay", metric = "euclidean")
  m   <- out$membership

  ## P01 is T1's exact copy, and T2's nearest row
  expect_identical(out$exclusions$pool_id, "P01")
  expect_identical(out$exclusions$target_id, "T1")

  ## T2 passed it, kept it unretained, and still has three rows kept
  t2 <- m[m$target_id == "T2", ]
  expect_identical(t2$pool_id, c("P01", "P02", "P03", "P04"))
  expect_identical(t2$retained, c(FALSE, TRUE, TRUE, TRUE))
  expect_identical(t2$rank, 1:4)
  expect_identical(nrow(out$short_draws), 0L)

  ## Its distances are over the rows it kept
  td <- out$target_distances[out$target_distances$target_id == "T2", ]
  expect_equal(td$nearest, 0.6)
  expect_equal(td$mean_k, mean(c(0.6, 1.6, 2.6)))

  ## With no spare to take, the target is recorded short
  short <- draw_neighbours(St, Sp, responses = rsp, k = 10L, properties = "clay", metric = "euclidean")
  expect_setequal(short$short_draws$target_id, c("T1", "T2"))
  expect_true(all(short$short_draws$k_drawn == 9L))

})


test_that("draw_neighbours() takes spares at width k, not k plus the twins, a chunk at a time (#149)", {

  ## Arrange: forty targets that are pool rows, so each one's copy is a twin
  ## and the twins are as many as the targets, with k above the reference
  ## width, so every first fetch is k wide and every target one short in it
  set.seed(149)
  Sp <- matrix(stats::rnorm(1000), nrow = 200, dimnames = list(sprintf("P%03d", 1:200), NULL))
  St <- Sp[1:40, ]
  rownames(St) <- sprintf("T%02d", 1:40)
  rsp   <- tibble::tibble(sample_id = rownames(Sp), clay = 1)
  k     <- 60L
  chunk <- 10L

  expect_gt(k, twin_reference_width(nrow(Sp)))

  real  <- nearest_neighbours
  asked <- list()
  local_mocked_bindings(nearest_neighbours = function(St, Sp, k, ...) {
    asked[[length(asked) + 1L]] <<- c(targets = nrow(St), width = k)
    real(St, Sp, k, ...)
  })

  ## Act
  out <- draw_neighbours(St, Sp, responses = rsp, k = k, properties = "clay",
                         metric = "euclidean", chunk_size = chunk)

  ## Assert: only a chunk of targets is ever fetched wider than k
  asked <- do.call(rbind, asked)
  expect_true(all(asked[, "width"] <= k | asked[, "targets"] <= chunk))

  ## And the draw is the rule's: each target keeps its k nearest rows that
  ## are no target's copy, and passes the other copies nearer than its k-th
  D     <- brute_distance(St, Sp)
  twins <- rownames(Sp)[1:40]
  free  <- setdiff(rownames(Sp), twins)

  kept <- passed <- character()

  for (i in seq_len(nrow(St))) {

    near   <- free[order(D[i, free])][seq_len(k)]
    reach  <- D[i, near[k]]
    kept   <- c(kept,   paste(rownames(St)[i], near))
    passed <- c(passed, paste(rownames(St)[i], setdiff(twins[D[i, twins] < reach], twins[i])))

  }

  m <- out$membership
  expect_setequal(paste(m$target_id, m$pool_id)[m$retained],  kept)
  expect_setequal(paste(m$target_id, m$pool_id)[!m$retained], passed)
  expect_setequal(paste(out$exclusions$target_id, out$exclusions$pool_id), paste(rownames(St), twins))
  expect_identical(nrow(out$short_draws), 0L)

})


test_that("a short target's spares and the twins it passed tie in pool order (#149)", {

  ## Arrange: two targets that are copies of P01 and P03 on a line. T2 is
  ## short in its first fetch of four, and its spares tie twice: P01 (T1's
  ## twin) and P05 at distance 2, P00 and P06 at distance 3
  Sp <- cbind(0:9, 0)
  rownames(Sp) <- sprintf("P%02d", 0:9)
  St <- rbind(T1 = c(1, 0), T2 = c(3, 0))
  rsp <- tibble::tibble(sample_id = rownames(Sp), clay = 1)

  ## Act
  out <- draw_neighbours(St, Sp, responses = rsp, k = 4L, properties = "clay", metric = "euclidean")

  ## Assert: ties go in pool order, as in a fetch over every measured row
  t2 <- out$membership[out$membership$target_id == "T2", ]
  expect_identical(t2$pool_id, c("P02", "P04", "P01", "P05", "P00"))
  expect_identical(t2$retained, c(TRUE, TRUE, FALSE, TRUE, TRUE))
  expect_identical(out$exclusions$pool_id[out$exclusions$target_id == "T2"], "P03")

})


test_that("draw_neighbours() labels the space it measured in", {

  s   <- fixture_scores()
  rsp <- s$fx$pool$data$analysis[, c("sample_id", "clay")]

  out <- draw_neighbours(s$St, s$Sp, responses = rsp, k = 5L, properties = "clay",
                         metric = "euclidean", space_label = "clay")

  expect_true(all(out$membership$space       == "clay"))
  expect_true(all(out$target_distances$space == "clay"))

})


## =============================================================================
## cluster_targets()
## =============================================================================

test_that("cluster_targets() recovers the two families with a low floor", {

  s   <- fixture_scores(n_pool = 100)
  out <- cluster_targets(s$St, cluster_min = 2L, seed = 1L)

  expect_identical(out$k, 2L)
  expect_identical(length(out$assignment), nrow(s$St))
  expect_identical(names(out$assignment), rownames(s$St))

  ## Same family, same cluster
  fam <- s$fx$family_of_target[names(out$assignment)]
  expect_identical(length(unique(paste(fam, out$assignment))), 2L)
  expect_identical(out$reason, "silhouette")

  ## Nothing merged, so the count chosen is the count returned, and the
  ## silhouette reported is the mean silhouette of the returned assignment
  expect_identical(out$k_chosen, 2L)
  expect_equal(out$silhouette,
               mean(cluster::silhouette(out$assignment, stats::dist(s$St))[, 3]))

})


test_that("cluster_targets(clusters = ) forces the count before merging", {

  s   <- fixture_scores(n_pool = 100)
  out <- cluster_targets(s$St, clusters = 3L, cluster_min = 1L, seed = 1L)

  expect_identical(out$k, 3L)
  expect_identical(out$k_chosen, 3L)
  expect_identical(names(out$assignment), rownames(s$St))
  expect_identical(sort(unique(unname(out$assignment))), 1:3)

  ## No search, so no silhouette
  expect_identical(out$silhouette, NA_real_)
  expect_identical(out$reason, "specified")

})


test_that("cluster_targets() moves each target of a cluster under the floor to its own nearest remaining centroid", {

  s   <- fixture_scores(n_pool = 100)
  out <- cluster_targets(s$St, clusters = 3L, cluster_min = 3L, seed = 1L)

  expect_identical(out$k, 2L)
  expect_identical(out$k_chosen, 3L)
  expect_match(out$reason, "merg")
  expect_identical(out$reason, "specified chose 3, 2 after merging clusters under 3")
  expect_true(all(table(out$assignment) >= 3L))

  ## The target left alone joins the rest of its family, the nearest
  ## centroid, and the labels run 1 to k again after the merge
  fam <- s$fx$family_of_target[names(out$assignment)]
  expect_identical(length(unique(paste(fam, out$assignment))), 2L)
  expect_identical(sort(unique(unname(out$assignment))), 1:2)

  ## A one-component space, where the nearest centroid is plain to see: two
  ## groups of four and two singletons, c nearer group b and d nearer group a
  St1 <- matrix(c(0, 0.1, 0.2, 0.3, 10, 10.1, 10.2, 10.3, 7, -3), ncol = 1,
                dimnames = list(c(paste0("a", 1:4), paste0("b", 1:4), "c", "d"), NULL))
  out1 <- cluster_targets(St1, clusters = 4L, cluster_min = 2L, seed = 1L)

  expect_identical(out1$k_chosen, 4L)
  expect_identical(out1$k, 2L)
  expect_identical(sort(unique(unname(out1$assignment))), 1:2)
  expect_true(all(out1$assignment[c(paste0("a", 1:4), "d")] == out1$assignment[["a1"]]))
  expect_true(all(out1$assignment[c(paste0("b", 1:4), "c")] == out1$assignment[["b1"]]))
  expect_false(out1$assignment[["a1"]] == out1$assignment[["b1"]])

})


test_that("cluster_targets() returns one cluster when the batch is too small", {

  s   <- fixture_scores(n_pool = 100)
  out <- cluster_targets(s$St, cluster_min = 5L, seed = 1L)   # 8 targets < 2 * 5

  expect_identical(out$k, 1L)
  expect_true(all(out$assignment == 1L))
  expect_match(out$reason, "too few")
  expect_identical(names(out$assignment), rownames(s$St))
  expect_identical(out$k_chosen, 1L)
  expect_identical(out$silhouette, NA_real_)

  ## The same when the count is fixed, rather than k-means run and every
  ## cluster folded into one
  expect_identical(cluster_targets(s$St, clusters = 3L, cluster_min = 5L, seed = 1L), out)

  ## and when a batch large enough for two clusters has a search bound
  ## below two
  expect_identical(cluster_targets(s$St, cluster_min = 2L, seed = 1L, k_max = 1L), out)

})


test_that("cluster_targets() seeds its k-means and leaves the caller's RNG state as it found it", {

  withr::local_preserve_seed()
  s <- fixture_scores(n_pool = 100)

  ## The caller's stream continues as if the call had not happened
  set.seed(11)
  before <- get(".Random.seed", envir = globalenv())
  cluster_targets(s$St, cluster_min = 2L, seed = 1L)
  expect_identical(get0(".Random.seed", envir = globalenv(), inherits = FALSE), before)

  ## and a session with no stream yet is left without one
  rm(".Random.seed", envir = globalenv())
  cluster_targets(s$St, cluster_min = 2L, seed = 1L)
  expect_false(exists(".Random.seed", envir = globalenv(), inherits = FALSE))

  ## The assignment follows `seed`, not the caller's state, on both paths.
  ## Unseeded, k-means labels this fixture's clusters differently under
  ## these two caller states.
  set.seed(1)
  search_1 <- cluster_targets(s$St, cluster_min = 2L, seed = 1L)$assignment
  set.seed(3)
  search_3 <- cluster_targets(s$St, cluster_min = 2L, seed = 1L)$assignment
  expect_identical(search_3, search_1)

  set.seed(1)
  fixed_1 <- cluster_targets(s$St, clusters = 3L, cluster_min = 1L, seed = 1L)$assignment
  set.seed(3)
  fixed_3 <- cluster_targets(s$St, clusters = 3L, cluster_min = 1L, seed = 1L)$assignment
  expect_identical(fixed_3, fixed_1)

})


test_that("cluster_targets() runs the k-means at each count as the unit select_training/clusters/k-<K>", {

  s <- fixture_scores(n_pool = 100)

  ## Each k-means starts from its unit's stream: the search's at every count,
  ## and a specified count's. Its 25 starts find the same labelled solution
  ## from most streams on this fixture, so the stream itself is compared.
  started <- list()
  real    <- stats::kmeans
  local_mocked_bindings(kmeans = function(x, centers, ...) {
    started[[length(started) + 1L]] <<- list(K = centers, stream = .Random.seed)
    real(x, centers, ...)
  }, .package = "stats")

  cluster_targets(s$St, cluster_min = 2L, seed = 1L)
  cluster_targets(s$St, clusters = 3L, cluster_min = 1L, seed = 1L)

  expect_gte(length(started), 3L)

  for (run in started) {

    expect_identical(run$stream,
                     with_unit_seed(1L, c("select_training", "clusters", paste0("k-", run$K)), .Random.seed),
                     info = run$K)

  }

  ## The count the search chooses draws as the same count specified
  searched <- cluster_targets(s$St, cluster_min = 2L, seed = 1L)

  expect_identical(searched$k_chosen, 2L)
  expect_identical(searched$assignment,
                   cluster_targets(s$St, clusters = 2L, cluster_min = 2L, seed = 1L)$assignment)

})

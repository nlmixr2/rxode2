rxTest({
  # the forward-sensitivity layout liblsoda and ros4 parse from the state names (rxData.cpp rxSensLayBuild)
  test_that("the layout parses rx__sens_ states, rx_as_ tangent states and second-order names", {
    .lay <- function(x) .Call("_rxode2_rxSensLayTest", x, PACKAGE = "rxode2")
    # n, nb, ros4 blkN, ros4 blkMax, block offsets
    expect_identical(
      .lay(c("a", "b", "rx__sens_a_BY_p__", "rx__sens_b_BY_p__", "rx__sens_a_BY_q__", "rx__sens_b_BY_q__")),
      c(2L, 3L, 2L, 3L, 0L, 2L, 4L, 6L)
    )
    expect_identical(
      .lay(c("a", "b", "rx_as_a_ETA_1", "rx_as_b_ETA_1", "rx_as_a_ETA_2", "rx_as_b_ETA_2")),
      c(2L, 3L, 2L, 3L, 0L, 2L, 4L, 6L)
    )
    # a pruned tangent block (a subset of the states), still one block per direction
    expect_identical(
      .lay(c("a", "b", "rx_as_a_ETA_1", "rx_as_b_ETA_1", "rx_as_b_ETA_2")),
      c(2L, 3L, 2L, 2L, 0L, 2L, 4L, 5L)
    )
    # second-order tangents: rx__sens_<state>_BY_<p>_BY_<q>__
    expect_identical(
      .lay(c("a", "rx__sens_a_BY_p__", "rx__sens_a_BY_q__", "rx__sens_a_BY_p_BY_q__")),
      c(1L, 4L, 1L, 4L, 0L, 1L, 2L, 3L, 4L)
    )
    # states that are not in the layout: dense
    expect_identical(.lay(c("a", "b", "rx_as_a_ETA_1", "other"))[1:2], c(0L, 0L))
    expect_identical(.lay(c("a", "b"))[1:2], c(0L, 0L))
    # an rx_as_ name two states' prefixes start (a and a_eta, direction eta_1 or 1): dense
    expect_identical(.lay(c("a", "a_eta", "rx_as_a_eta_1", "rx_as_a_eta_eta_1"))[1:2], c(0L, 0L))
  })

  test_that("the block lower triangle of the Jacobian follows from the names", {
    .dep <- function(x) .Call("_rxode2_rxSensDepTest", x, PACKAGE = "rxode2")
    # nb, number of colours, colour of each block, dep row by row
    # first-order tangents read block 0 only: no column of a tangent block is read, no colour
    expect_identical(
      .dep(c("a", "b", "rx_as_a_ETA_1", "rx_as_b_ETA_1", "rx_as_a_ETA_2", "rx_as_b_ETA_2")),
      c(3L, 0L, -1L, -1L, -1L, 0L, 0L, 0L, 1L, 0L, 0L, 1L, 0L, 0L)
    )
    # a second-order block reads the two first-order blocks it is named for, which then need two colours
    expect_identical(
      .dep(c("a", "rx__sens_a_BY_p__", "rx__sens_a_BY_q__", "rx__sens_a_BY_p_BY_q__")),
      c(4L, 2L, -1L, 0L, 1L, -1L, 0L, 0L, 0L, 0L, 1L, 0L, 0L, 0L, 1L, 0L, 0L, 0L, 1L, 1L, 1L, 0L)
    )
    # p and q both read by no common block can share a colour: x_pp and x_qq only
    expect_identical(
      .dep(c("a", "rx__sens_a_BY_p__", "rx__sens_a_BY_q__", "rx__sens_a_BY_p_BY_p__", "rx__sens_a_BY_q_BY_q__"))[1:6],
      c(5L, 1L, -1L, 0L, 0L, -1L)
    )
    # a second-order block before its first-order block, a missing one, a third order without its singles: dense
    expect_identical(length(.dep(c("a", "rx__sens_a_BY_p_BY_q__", "rx__sens_a_BY_p__", "rx__sens_a_BY_q__"))), 0L)
    expect_identical(length(.dep(c("a", "rx__sens_a_BY_p__", "rx__sens_a_BY_p_BY_q__"))), 0L)
    expect_identical(length(.dep(c("a", "rx__sens_a_BY_p__", "rx__sens_a_BY_p_BY_q_BY_r__"))), 0L)
    # a third-order block reads p, q, r and the pair blocks that exist (the pair r_BY_q is named the other way round)
    .t <- c(
      "a",
      "rx__sens_a_BY_p__",
      "rx__sens_a_BY_q__",
      "rx__sens_a_BY_r__",
      "rx__sens_a_BY_p_BY_q__",
      "rx__sens_a_BY_r_BY_q__",
      "rx__sens_a_BY_p_BY_q_BY_r__"
    )
    .d <- .dep(.t)
    expect_identical(.d[1], 7L)
    .m <- matrix(.d[-seq_len(2 + 7)], 7, byrow = TRUE)
    expect_identical(which(.m[7, ] == 1L), c(1L, 2L, 3L, 4L, 5L, 6L, 7L)[-7])
    # without its pair blocks it reads the single ones only
    .m <- matrix(.dep(.t[-c(5, 6)])[-seq_len(2 + 5)], 5, byrow = TRUE)
    expect_identical(which(.m[5, ] == 1L), 1:4)
    # a pair named both ways round keeps the table, and the third-order block reads both
    .t2 <- c(.t[1:5], "rx__sens_a_BY_q_BY_p__", .t[6:7])
    .m <- matrix(.dep(.t2)[-seq_len(2 + 8)], 8, byrow = TRUE)
    expect_identical(which(.m[8, ] == 1L), 1:7)
    # a second-order block split in two by a state out of order (its suffix repeats): dense
    expect_identical(
      length(.dep(c(
        "a",
        "b",
        "rx__sens_a_BY_p__",
        "rx__sens_b_BY_p__",
        "rx__sens_a_BY_q__",
        "rx__sens_b_BY_q__",
        "rx__sens_b_BY_p_BY_q__",
        "rx__sens_a_BY_p_BY_q__"
      ))),
      0L
    )
    # a missing single block, or a pair block that comes later: dense
    expect_identical(length(.dep(.t[-4])), 0L)
    expect_identical(length(.dep(.t[c(1:4, 7, 5, 6)])), 0L)
  })
})

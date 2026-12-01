# Scale map: constructors, resolver, palette, serialization. The hash-pin
# test at the bottom is the convention's single source: saved boards rely on
# stable assignment across versions, so the expected values never change.

test_that("scale_binding validates channels", {
  b <- scale_binding("BOR", color = c(CR = "#006400", PD = "#8b0000"))
  expect_s3_class(b, "scale_binding")
  expect_named(b$color, c("CR", "PD"))

  # named and unnamed entries mix: pins on top of a pool
  mixed <- scale_binding("X", color = c(CR = "#1", "#2", "#3"))
  expect_identical(scale_spec_fixed(mixed$color), c(CR = "#1"))
  expect_identical(scale_spec_pool(mixed$color), c("#2", "#3"))
  expect_error(
    scale_binding("X", color = c(CR = "#1", CR = "#2")),
    "duplicated"
  )
  expect_error(scale_binding(""), "nzchar")

  # shape coerced to integer, names kept
  b <- scale_binding("V", shape = c(EOT = 18, SCHEDULED = 19))
  expect_identical(b$shape, c(EOT = 18L, SCHEDULED = 19L))
})

test_that("new_scale_map flattens with later-wins by variable", {
  m <- new_scale_map(
    scale_binding("A", color = c(x = "#111111")),
    scale_binding("B", color = c(y = "#222222"))
  )
  m2 <- new_scale_map(
    m,
    scale_binding("A", color = c(x = "#999999"))
  )

  expect_identical(names(m2), c("A", "B"))
  expect_identical(m2$A$color, c(x = "#999999"))
  expect_identical(m2$B$color, c(y = "#222222"))

  # whole-binding replacement, no channel merge
  m3 <- new_scale_map(
    new_scale_map(scale_binding("A", color = c(x = "#1"), shape = c(x = 1))),
    scale_binding("A", color = c(x = "#2"))
  )
  expect_null(m3$A$shape)
})

test_that("as_scale_map normalizes deser shapes and rejects junk", {
  plain <- list(
    BOR = list(color = list(CR = "#006400", PD = "#8b0000")),
    POOL = list(color = list("#111111", "#222222")),
    BARE = list()
  )
  m <- as_scale_map(plain)

  expect_s3_class(m, "scale_map")
  expect_identical(m$BOR$color, c(CR = "#006400", PD = "#8b0000"))
  expect_identical(m$POOL$color, c("#111111", "#222222"))
  expect_length(m$BARE, 0L)

  expect_error(as_scale_map(list(list(color = "#1"))), "named")
  expect_null(as_scale_map(NULL))
})

test_that("as_scale_map tolerates unknown binding entries (forward compat)", {
  m <- as_scale_map(list(
    PCHG = list(color = list(a = "#111111"), ramp = list("#1", "#2"))
  ))
  expect_identical(m$PCHG$color, c(a = "#111111"))
  expect_null(m$PCHG$ramp)

  r <- resolve_scales(m, "PCHG", levels = "a")
  expect_identical(r$color, c(a = "#111111"))
})

test_that("reserved dotted variable names are rejected", {
  expect_error(
    as_scale_map(list(.weird = list())),
    "reserved"
  )
})

test_that("board palette: construction, merge, fallback order", {
  pal <- c("#0072B2", "#D55E00", "#F0E442")

  m <- new_scale_map(scale_binding("TRT"), palette = pal)
  expect_identical(attr(m, "palette"), pal)
  expect_error(
    new_scale_map(palette = c(a = "#111111")),
    "unnamed"
  )

  # merge keeps the last non-NULL palette
  m2 <- new_scale_map(m, scale_binding("SEX"))
  expect_identical(attr(m2, "palette"), pal)
  m3 <- new_scale_map(m, palette = c("#101010"))
  expect_identical(attr(m3, "palette"), "#101010")

  # binding pool > board palette > caller palette
  pool <- c("#101010", "#202020")
  mp <- new_scale_map(scale_binding("ID", color = pool), palette = pal)
  r <- resolve_scales(mp, "ID", levels = c("p1", "p2"),
                      palette = "#aaaaaa")
  expect_true(all(r$color %in% pool))

  r2 <- resolve_scales(mp, "TRT", levels = "A", palette = "#aaaaaa")
  expect_null(r2) # TRT not in mp

  m4 <- new_scale_map(scale_binding("TRT"), palette = pal)
  r3 <- resolve_scales(m4, "TRT", levels = "A", palette = "#aaaaaa")
  expect_true(r3$color[["A"]] %in% pal)

  m5 <- new_scale_map(scale_binding("TRT"))
  r4 <- resolve_scales(m5, "TRT", levels = "A", palette = "#aaaaaa")
  expect_identical(r4$color[["A"]], "#aaaaaa")
})

test_that("resolve_scales: fixed values, pool fallback, order", {
  m <- new_scale_map(
    scale_binding(
      "BOR",
      color = c(CR = "#006400", PR = "#FFD700", PD = "#8b0000")
    )
  )
  pal <- c("#aaaaaa", "#bbbbbb", "#cccccc")

  r <- resolve_scales(m, "BOR", levels = c("PD", "CR", "NEW"), palette = pal)

  # fixed beats palette; unbound level gets a palette color
  expect_identical(r$color[["PD"]], "#8b0000")
  expect_identical(r$color[["CR"]], "#006400")
  expect_true(r$color[["NEW"]] %in% pal)

  # order: fixed levels in binding order first, then the rest in input order
  expect_identical(r$order, c("CR", "PD", "NEW"))

  # unregistered variable -> NULL; empty levels -> NULL
  expect_null(resolve_scales(m, "NOPE", levels = "a"))
  expect_null(resolve_scales(m, "BOR", levels = character()))
  expect_null(resolve_scales(NULL, "BOR", levels = "CR"))
})

test_that("resolve_scales_col: a factor's levels set the order", {
  m <- new_scale_map(
    scale_binding(
      "GR",
      color = c("1" = "#111111", "2" = "#222222", "3" = "#333333")
    )
  )

  fct <- factor(c("1", "3", "2"), levels = c("3", "2", "1"))
  r <- resolve_scales_col(m, "GR", fct)
  expect_identical(r$order, c("3", "2", "1"))
  expect_identical(r$color[["3"]], "#333333")

  # character keeps the binding's order
  r2 <- resolve_scales_col(m, "GR", c("3", "1", "2"))
  expect_identical(r2$order, c("1", "2", "3"))
})

test_that("resolve_scales: hash assignment is stable across level subsets", {
  m <- new_scale_map(scale_binding("TRT"))
  pal <- c("#0072B2", "#D55E00", "#F0E442")

  all_lv <- resolve_scales(m, "TRT", levels = c("A", "B", "C"), palette = pal)
  one_lv <- resolve_scales(m, "TRT", levels = "B", palette = pal)

  expect_identical(all_lv$color[["B"]], one_lv$color[["B"]])
})

test_that("resolve_scales: shape has no fallback pool", {
  m <- new_scale_map(
    scale_binding("V", shape = c(EOT = 18L))
  )
  r <- resolve_scales(m, "V", levels = c("EOT", "WEEK 1"), palette = "#111111")

  expect_identical(r$shape, c(EOT = 18L))
  expect_true("WEEK 1" %in% names(r$color))
})

test_that("scale_map option round-trips through core JSON serdes", {
  opt <- new_scale_map_option(new_scale_map(
    scale_binding("BEST_OVERALL_RESPONSE",
                  color = c(CR = "#111111", PD = "#222222")),
    scale_binding("USUBJID", color = c("#101010", "#202020")),
    scale_binding("SUBJID", color = c(S1 = "#ff0000", "#101010", "#202020")),
    scale_binding("VISIT_TYPE", shape = c(EOT = 18L)),
    palette = c("#0072B2", "#D55E00")
  ))

  ser <- blockr.core::blockr_ser(opt)
  json <- jsonlite::toJSON(ser, null = "null")
  back <- jsonlite::fromJSON(json, simplifyDataFrame = FALSE,
                             simplifyMatrix = FALSE)
  opt2 <- blockr.core::blockr_deser(back)

  v1 <- blockr.core::board_option_value(opt)
  v2 <- blockr.core::board_option_value(opt2)
  expect_identical(v1, v2)
  expect_identical(attr(v2, "palette"), c("#0072B2", "#D55E00"))
  expect_identical(blockr.core::board_option_id(opt2), "scale_map")
})

test_that("v1 deck shape (no .palette) deserializes unchanged", {
  plain <- list(
    BOR = list(color = list(CR = "#006400", PD = "#8b0000")),
    TRT = list()
  )
  m <- as_scale_map(plain)
  expect_null(attr(m, "palette"))
  expect_identical(m$BOR$color, c(CR = "#006400", PD = "#8b0000"))
})

test_that("the scale map summarises as its number of variables", {
  map <- as_scale_map(list(
    SEX = list(color = c(F = "#0072B2", M = "#E69F00")),
    AESEV = list(color = c(MILD = "#CA8A04"))
  ))
  expect_identical(scale_map_option_summary(NULL, map), "2 variables")
  expect_identical(
    scale_map_option_summary(NULL, as_scale_map(list(SEX = list()))),
    "1 variable"
  )
  expect_identical(scale_map_option_summary(NULL, new_scale_map()),
                   "No variables")
})

test_that("the editor asks the options sidebar for more width", {
  ui <- as.character(scale_map_editor_ui("x"))
  expect_match(ui, 'data-blockr-page-width="480"', fixed = TRUE)
  expect_match(ui, 'class="bsm-editor"', fixed = TRUE)
})

test_that("pins on top of a pool: pinned levels fixed, others hashed", {
  pool <- palette_colors(12, "Many")
  pinned <- new_scale_map(
    scale_binding("USUBJID", color = c("01-701-1015" = "#d55e00", pool))
  )
  plain <- new_scale_map(scale_binding("USUBJID", color = pool))
  ids <- c("01-701-1023", "01-701-1015", "01-704-1100")

  r <- resolve_scales(pinned, "USUBJID", ids)
  expect_identical(r$color[["01-701-1015"]], "#d55e00")
  # unpinned patients keep the colour the pool alone gives them
  r0 <- resolve_scales(plain, "USUBJID", ids)
  expect_identical(r$color[c(1, 3)], r0$color[c(1, 3)])
  expect_true(all(r$color[c(1, 3)] %in% pool))
  # pinned first in the order
  expect_identical(r$order[[1]], "01-701-1015")

  expect_output(print(pinned), "fixed 1 \\+ pool 12")
})

test_that("a mixed channel round-trips through JSON", {
  pool <- c("#101010", "#202020")
  m <- new_scale_map(
    scale_binding("USUBJID", color = c(A = "#ff0000", pool)),
    scale_binding("BOR", color = c(CR = "#006400")),
    scale_binding("RACE", color = pool)
  )
  js <- jsonlite::toJSON(scale_map_to_plain(m), auto_unbox = TRUE)
  expect_match(js, '"\\.pool":\\["#101010","#202020"\\]')
  back <- as_scale_map(jsonlite::fromJSON(js, simplifyVector = FALSE))
  expect_identical(unclass(back), unclass(m))
  back2 <- as_scale_map(jsonlite::fromJSON(js))
  expect_identical(unclass(back2), unclass(m))
})

test_that("resolve_scales_col notes the levels shown, per bound variable", {
  map <- new_scale_map(scale_binding("USUBJID", color = c("#1", "#2")))
  session <- shiny::MockShinySession$new()
  shiny::withReactiveDomain(session, {
    resolve_scales_col(map, "USUBJID", c("b", "a"))
    col <- c("c", "a")
    attr(col, "blockr_source") <- "USUBJID"
    resolve_scales_col(map, "color", col)
    resolve_scales_col(map, "OTHER", c("x"))
    expect_identical(
      shiny::isolate(scale_map_seen_levels("USUBJID")), c("a", "b", "c")
    )
    expect_identical(shiny::isolate(scale_map_seen_levels("OTHER")),
                     character())
  })
  expect_identical(scale_map_seen_levels("USUBJID", session = NULL),
                   character())
})

test_that("a hashed level never takes a colour pinned in its binding", {
  pool <- c("#111111", "#222222", "#333333", "#444444")
  lv <- paste0("ARM", 1:40)
  plain <- resolve_scales(new_scale_map(scale_binding("T", color = pool)),
                          "T", lv)$color
  pinned_col <- plain[["ARM1"]]
  map <- new_scale_map(scale_binding(
    "T", color = c(ARM1 = toupper(pinned_col), pool)
  ))
  r <- resolve_scales(map, "T", lv)$color

  others <- setdiff(lv, "ARM1")
  expect_false(any(tolower(r[others]) == tolower(pinned_col)))
  # only the levels that landed on the pinned colour move
  moved <- others[plain[others] != r[others]]
  expect_true(all(plain[moved] == pinned_col))
  expect_gt(length(moved), 0L)

  # every pool colour pinned: the hash stands
  full <- new_scale_map(scale_binding(
    "T", color = c(A = pool[1], B = pool[2], C = pool[3], D = pool[4], pool)
  ))
  expect_true(resolve_scales(full, "T", "E")$color %in% pool)
})

test_that("a variable added in the editor starts on the Many pool", {
  map <- scale_map_apply_action(new_scale_map(),
                                list(action = "addvar", var = " USUBJID "))
  expect_identical(map$USUBJID$color, palette_colors(NULL, "Many"))
  expect_null(names(map$USUBJID$color))

  res <- resolve_scales(map, "USUBJID", c("01-701-1015", "01-701-1023"))
  expect_true(all(res$color %in% palette_colors(NULL, "Many")))
})

test_that("removing the pool keeps the pins, adding it back keeps them too", {
  map <- new_scale_map(scale_binding(
    "USUBJID",
    color = c("01-701-1015" = "#d55e00", palette_colors(NULL, "Many"))
  ))

  map <- scale_map_apply_action(map, list(action = "rmpool", var = "USUBJID"))
  expect_identical(map$USUBJID$color, c("01-701-1015" = "#d55e00"))

  map <- scale_map_apply_action(map, list(action = "addpool", var = "USUBJID"))
  expect_identical(scale_spec_fixed(map$USUBJID$color),
                   c("01-701-1015" = "#d55e00"))
  expect_identical(scale_spec_pool(map$USUBJID$color),
                   palette_colors(NULL, "Many"))
})

test_that("removing the pool of an unpinned binding leaves a bare binding", {
  map <- scale_map_apply_action(new_scale_map(),
                                list(action = "addvar", var = "USUBJID"))
  map <- scale_map_apply_action(map, list(action = "rmpool", var = "USUBJID"))
  expect_true("USUBJID" %in% names(map))
  expect_null(map$USUBJID$color)
})

test_that("pinning and unpinning keep the pool", {
  map <- scale_map_apply_action(new_scale_map(),
                                list(action = "addvar", var = "USUBJID"))
  map <- scale_map_apply_action(map, list(action = "addlev", var = "USUBJID",
                                          level = "01-701-1015",
                                          color = "#d55e00"))
  expect_identical(scale_spec_fixed(map$USUBJID$color),
                   c("01-701-1015" = "#d55e00"))
  expect_length(scale_spec_pool(map$USUBJID$color), 240L)

  map <- scale_map_apply_action(map, list(action = "rmlev", var = "USUBJID",
                                          level = "01-701-1015"))
  expect_identical(map$USUBJID$color, palette_colors(NULL, "Many"))
})

test_that("data colors sit between fixed colors and the pool", {
  pool <- c("#111111", "#222222", "#333333", "#444444")
  map <- new_scale_map(scale_binding(
    "AESEV",
    color = c(SEVERE = "#aa0000", pool)
  ))
  dc <- c(SEVERE = "#00ff00", MILD = "#0000ff")

  r <- resolve_scales(map, "AESEV", c("MILD", "SEVERE", "OTHER"),
                      data_colors = dc)
  expect_identical(r$color[["SEVERE"]], "#aa0000")
  expect_identical(r$color[["MILD"]], "#0000ff")
  expect_true(r$color[["OTHER"]] %in% pool)

  # without a fixed color the data wins over the pool
  map2 <- new_scale_map(scale_binding("AESEV", color = pool))
  r2 <- resolve_scales(map2, "AESEV", c("MILD", "SEVERE"), data_colors = dc)
  expect_identical(unname(r2$color), c("#0000ff", "#00ff00"))

  # pooled levels avoid the data colors
  pool2 <- c("#0000ff", "#00ff00")
  map3 <- new_scale_map(scale_binding("AESEV", color = pool2))
  r3 <- resolve_scales(map3, "AESEV", c("MILD", "SEVERE", "X", "Y", "Z"),
                       data_colors = dc)
  # both pool colours are taken, so the hash stands on its own pick
  expect_identical(r3$color[["X"]], scale_map_hash_pick("X", pool2))
})

test_that("data colors apply to a variable without a binding", {
  map <- new_scale_map(scale_binding("OTHER", color = "#111111"))
  dc <- c(MILD = "#0000ff")
  pal <- c("#aaaaaa", "#bbbbbb")

  expect_null(resolve_scales(map, "AESEV", c("MILD", "SEVERE")))

  r <- resolve_scales(map, "AESEV", c("MILD", "SEVERE"), palette = pal,
                      data_colors = dc)
  expect_identical(r$color[["MILD"]], "#0000ff")
  expect_true(r$color[["SEVERE"]] %in% pal)
  expect_identical(r$order, c("MILD", "SEVERE"))

  # a NULL map works too, and resolve_scales_col passes the argument on
  r2 <- resolve_scales_col(NULL, "AESEV", c("MILD", "SEVERE"),
                           data_colors = dc)
  expect_identical(r2$color[["MILD"]], "#0000ff")
  r3 <- resolve_scales_col(map, "AESEV", c("MILD", "SEVERE"),
                           data_colors = dc)
  expect_identical(r3$color[["MILD"]], "#0000ff")

  expect_error(resolve_scales(map, "AESEV", "MILD", data_colors = "#fff"),
               "named character")
})

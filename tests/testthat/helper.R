## Check that each offset is one named vector per component count,
## with names matching the rows of the corresponding matrix.
expect_offset_versions <- function(offset, matrix, n_comp) {
  expect_true(all(vapply(offset, is.list, FALSE)))
  expect_true(all(lengths(offset) == n_comp))
  for (i in seq_along(offset)) {
    nms <- rownames(matrix[[i]])
    for (g in offset[[i]]) {
      expect_true(is.numeric(g))
      expect_identical(names(g), nms)
    }
  }
  invisible(offset)
}

# Where letters open. A frame on the page's own address loads anywhere; an
# app that embeds the page may send another site's frame to the system
# browser instead, so a server with the PDFs serves its own copies.

viewer_cfg <- function(viewer, pdf_dir) list(viewer = viewer, pdf_dir = pdf_dir)

test_that("auto serves this server's copies when it has the PDFs, DHCS's when it has none", {
  dir <- tempfile("pdf"); on.exit(unlink(dir, recursive = TRUE))
  expect_identical(kb_viewer(viewer_cfg("auto", dir)), "dhcs")          # no folder at all
  dir.create(file.path(dir, "dhcs_apl"), recursive = TRUE)
  expect_identical(kb_viewer(viewer_cfg("auto", dir)), "dhcs")          # an empty one
  writeLines("%PDF-1.4", file.path(dir, "dhcs_apl", "APL_23_024.pdf"))
  expect_identical(kb_viewer(viewer_cfg("auto", dir)), "local")
  expect_identical(kb_viewer(viewer_cfg(" AUTO ", dir)), "local")
  expect_identical(kb_viewer(viewer_cfg(NULL, dir)), "local")
})

test_that("local and dhcs are taken as set, whatever the folder holds", {
  dir <- tempfile("pdf"); on.exit(unlink(dir, recursive = TRUE))
  expect_identical(kb_viewer(viewer_cfg("local", dir)), "local")        # required, even if empty
  dir.create(file.path(dir, "dhcs_apl"), recursive = TRUE)
  writeLines("%PDF-1.4", file.path(dir, "dhcs_apl", "APL_23_024.pdf"))
  expect_identical(kb_viewer(viewer_cfg("dhcs", dir)), "dhcs")
})

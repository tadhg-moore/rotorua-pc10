# Which targets the website needs, worked out from the site itself so the list never has to be
# kept by hand. Used by build_data.R in CI, which builds only these (and what they depend on).
#
# A target is a "root" when
#   * a page or website script reads it: tar_read(x), tar_load(x), tar_read_raw("x"), or the
#     tr("x") helper some pages define around tar_read_raw(); or
#   * its command writes into website/ (www/plots, downloads, the OneDrive asset folders, ...).
# Everything upstream of a root is needed too; every other target is not.

site_target_roots <- function(script, website_dir) {
  manifest <- targets::tar_manifest(script = script, fields = c("name", "command"))
  files <- list.files(website_dir, pattern = "\\.(qmd|R|r)$", recursive = TRUE, full.names = TRUE)
  files <- files[!grepl("(^|/)(_freeze|_site|R|renv|scripts)/", sub(website_dir, "", files, fixed = TRUE))]
  txt <- unlist(lapply(files, readLines, warn = FALSE))
  pats <- c("tar_(?:read|load)(?:_raw)?\\(\\s*[\"']?([A-Za-z][A-Za-z0-9_.]*)",
            "\\btr\\(\\s*\"([A-Za-z][A-Za-z0-9_.]*)\"")
  read <- unique(unlist(lapply(pats, function(p) {
    m <- regmatches(txt, gregexpr(p, txt, perl = TRUE))
    sub(p, "\\1", unlist(m), perl = TRUE)
  })))
  writes <- manifest$name[grepl("\"website\"|website/", manifest$command)]
  intersect(union(read, writes), manifest$name)
}

site_targets <- function(script, website_dir) {
  roots <- site_target_roots(script, website_dir)
  edges <- targets::tar_network(script = script, targets_only = TRUE)$edges
  parents <- split(edges$from, edges$to)
  need <- roots
  repeat {
    add <- setdiff(unlist(parents[need], use.names = FALSE), need)
    if (!length(add)) break
    need <- c(need, add)
  }
  list(roots = roots, need = need,
       unneeded = setdiff(targets::tar_manifest(script = script, fields = "name")$name, need))
}

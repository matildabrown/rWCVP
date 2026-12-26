test_that("match names with author returns expected output", {
  matches <- wcvp_match_names(match_data, lookup_data,
    id_col = "taxonId",
    name_col = "scientificName", author_col = "authority"
  )

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data))
  expect_equal(sum(matches$multiple_matches, na.rm = TRUE), 0)
  expect_equal(sum(matches$match_type == "Exact (with author)"), 2)
  expect_equal(sum(matches$match_type == "Exact (without author)"), 2)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)"), 2)
})

test_that("match names without author returns expected output", {
  matches <- wcvp_match_names(match_data, lookup_data,
    id_col = "taxonId",
    name_col = "scientificName", author_col = NULL
  )

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data) + 1)
  expect_equal(sum(matches$multiple_matches, na.rm = TRUE), 2)
  expect_equal(sum(matches$match_type == "Exact (with author)"), 0)
  expect_equal(sum(matches$match_type == "Exact (without author)"), 5)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)"), 2)
})

test_that("match names without fuzzy returns expected output", {
  matches <- wcvp_match_names(match_data, lookup_data,
    id_col = "taxonId", name_col = "scientificName",
    author_col = "authority", fuzzy = FALSE
  )

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data))
  expect_equal(sum(matches$multiple_matches, na.rm = TRUE), 0)
  expect_equal(sum(matches$match_type == "Exact (with author)", na.rm = TRUE), 2)
  expect_equal(sum(matches$match_type == "Exact (without author)", na.rm = TRUE), 2)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)", na.rm = TRUE), 0)
})

test_that("match names without taxon name parts returns expected output", {
  matches <- wcvp_match_names(match_data, lookup_data,
    id_col = "taxonId",
    join_cols = c("genus", "species", "infra_rank", "infra")
  )

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data) + 1)
  expect_equal(sum(matches$multiple_matches, na.rm = TRUE), 2)
  expect_equal(sum(matches$match_type == "Exact (with author)"), 0)
  expect_equal(sum(matches$match_type == "Exact (without author)"), 5)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)"), 2)
})

test_that("match names returns original columns", {
  matches <- wcvp_match_names(match_data, lookup_data,
    id_col = "taxonId", name_col = "scientificName",
    author_col = "authority"
  )

  expect_true(all(colnames(match_data) %in% colnames(matches)))
})

test_that("match names works when all names match exactly", {
  names <- tibble(original_name=c("Fagonia laevis","Dalea seemannii"),
                  author=c("Standl.","S.Watson ex Orcutt"))

  matches <- wcvp_match_names(
    names,
    name_col="original_name",
    author_col="author",
    fuzzy=TRUE,
    progress_bar=FALSE
  )

  expect_true(all(matches$match_type == "Exact (with author)"))
})

test_that("matching works with vectors", {
  name_vec <- c("Fagonia laevis","Dalea seemannii")
  author_vec <- c("Standl.","S.Watson ex Orcutt")

  match <- wcvp_match_names(name_col=name_vec,
                            author_col=author_vec,
                            fuzzy=TRUE,
                            progress_bar=FALSE)

  expect_equal(colnames(match)[1:2], c("name_vec","author_vec"))
})

test_that("matching fails with vectors of different lengths", {
   name_vec <- c("Fagonia laevis","Dalea seemannii")
   author_vec <-c("Standl.","Standl.","S.Watson ex Orcutt")

   expect_error(wcvp_match_names(name_col=name_vec,
                                 author_col=author_vec,
                                 fuzzy=TRUE,
                                 progress_bar=FALSE))

})

test_that("match names ignores case without penalising match_edit_distance", {
  df <- data.frame(
    name = c("poa annua", "POA ANNUA", "myrcia almosensis", "MYRCIA ALMOSENSIS")
  )
  matches <- wcvp_match_names(df, lookup_data, name_col = "name", progress_bar = FALSE)

  expect_equal(
    matches$match_type,
    c("Exact (without author)", "Exact (without author)", "Fuzzy (phonetic)", "Fuzzy (phonetic)")
  )
  expect_equal(matches$match_edit_distance, c(0, 0, 1, 1))
  expect_equal(
    matches$wcvp_name,
    c("Poa annua", "Poa annua", "Myrcia almasensis", "Myrcia almasensis")
  )
})

test_that("match names accepts a character vector without specifying name_col", {
  name_vec <- c("poa annua", "Myrcia almosensis")
  author_vec <- c("L.", "NicLug")

  sym_match <- wcvp_match_names(name_vec, lookup_data, progress_bar = FALSE)
  expect_equal(colnames(sym_match)[1], "name_vec")
  expect_equal(sym_match$wcvp_name, c("Poa annua", "Myrcia almasensis"))
  expect_equal(sym_match$match_edit_distance, c(0, 1))

  lit_match <- wcvp_match_names(c("Poa annua", "POA ANNUA"), lookup_data, progress_bar = FALSE)
  expect_equal(colnames(lit_match)[1], "original_name")
  expect_equal(lit_match$match_type, c("Exact (without author)", "Exact (without author)"))

  auth_match <- wcvp_match_names(name_vec, lookup_data, author_col = author_vec, progress_bar = FALSE)
  expect_equal(colnames(auth_match)[1:2], c("name_vec", "author_vec"))
  expect_equal(auth_match$match_type[1], "Exact (with author)")

  name_col_vec_match <- wcvp_match_names(name_col = name_vec, wcvp_names = lookup_data, progress_bar = FALSE)
  expect_equal(colnames(name_col_vec_match)[1], "name_vec")
  expect_equal(name_col_vec_match$wcvp_name, c("Poa annua", "Myrcia almasensis"))
})

test_that("match names accepts a single-column data frame without specifying name_col", {
  single_df <- data.frame(species = c("poa annua", "Myrcia almosensis"))
  matches <- wcvp_match_names(single_df, lookup_data, progress_bar = FALSE)

  expect_equal(colnames(matches)[1], "species")
  expect_equal(matches$wcvp_name, c("Poa annua", "Myrcia almasensis"))
  expect_equal(matches$match_edit_distance, c(0, 1))

  single_tbl <- tibble::tibble(taxon = c("Poa annua"))
  tbl_matches <- wcvp_match_names(single_tbl, lookup_data, progress_bar = FALSE)
  expect_equal(colnames(tbl_matches)[1], "taxon")
  expect_equal(tbl_matches$match_type, "Exact (without author)")

  expect_error(wcvp_match_names(match_data, lookup_data, progress_bar = FALSE))
})



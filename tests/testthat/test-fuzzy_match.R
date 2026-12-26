test_that("edit match returns name within correct distance", {
  name <- "Myrcia almosensis"

  match <- edit_match_name_(name, lookup_data)
  expect_equal(match$taxon_name, "Myrcia almasensis")
  expect_equal(match$match_edit_distance, 1)
})

test_that("edit match returns name within correct distance when genus mispelled", {
  name <- "Mercia almasensis"

  match <- edit_match_name_(name, lookup_data)
  expect_equal(match$taxon_name, "Myrcia almasensis")
  expect_equal(match$match_edit_distance, 1)
})

test_that("edit match returns expected output", {
  matches <- edit_match(match_data, lookup_data, name_col = "scientificName")

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data) + 1)
  expect_equal(sum(matches$multiple_matches), 2)
  expect_equal(sum(matches$match_type == "Fuzzy (edit distance)", na.rm = TRUE), 8)
})

test_that("phonetic match returns expected output", {
  matches <- phonetic_match(match_data, lookup_data, name_col = "scientificName")

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data) + 1)
  expect_equal(sum(matches$multiple_matches), 2)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)", na.rm = TRUE), 7)
})

test_that("fuzzy match returns expected output", {
  matches <- wcvp_match_fuzzy(match_data, lookup_data, name_col = "scientificName")

  expect_true(all(c("taxon1", "taxon2", "taxon3", "taxon4", "taxon5") %in% matches$taxonId))
  expect_equal(nrow(matches), nrow(match_data) + 1)
  expect_equal(sum(matches$multiple_matches), 2)
  expect_equal(sum(matches$match_type == "Fuzzy (phonetic)"), 7)
  expect_equal(sum(matches$match_type == "Fuzzy (edit distance)"), 1)
})

test_that("phonetic match returns NA if match is too disimilar", {
  phonetic <- phonetic_match(tail(match_data, 1), lookup_data, name_col = "scientificName")
  expect_true(is.na(phonetic$match_type))
  expect_true(is.na(phonetic$wcvp_name))
})

test_that("fail for vectors data", {
  name_vec <- c("Fagonia laevis","Dalea seemannii")
  author_vec <- c("Standl.","S.Watson ex Orcutt")

  expect_error(wcvp_match_fuzzy(name_col=name_vec))
})

test_that("fuzzy match returns expected output for hybrids", {
  names_df <-  data.frame(scientificName = c("Quercus × kinselae", "Sarracenia × readii", "Asplenium × waikomoi"),
                              Authority = c("(C.H.Mull.) Nixon & C.H.Mull.", "C.R.Bell", "W.H.Wagner & D.D.Palmer"))

  matches <- wcvp_match_fuzzy(names_df, lookup_data, name_col = "scientificName")

  expect_equal(sum(matches$match_edit_distance), 3)
})

test_that("fuzzy match ignores case in edit distance and similarity", {
  proper <- wcvp_match_fuzzy(
    data.frame(scientificName = c("Myrcia almosensis", "Mercia almasensis")),
    lookup_data,
    name_col = "scientificName",
    progress_bar = FALSE
  )
  lower <- wcvp_match_fuzzy(
    data.frame(scientificName = c("myrcia almosensis", "mercia almasensis")),
    lookup_data,
    name_col = "scientificName",
    progress_bar = FALSE
  )
  upper <- wcvp_match_fuzzy(
    data.frame(scientificName = c("MYRCIA ALMOSENSIS", "MERCIA ALMASENSIS")),
    lookup_data,
    name_col = "scientificName",
    progress_bar = FALSE
  )

  expect_equal(lower$wcvp_name, proper$wcvp_name)
  expect_equal(upper$wcvp_name, proper$wcvp_name)
  expect_equal(lower$match_edit_distance, c(1, 1))
  expect_equal(upper$match_edit_distance, c(1, 1))
  expect_equal(lower$match_similarity, proper$match_similarity)
  expect_equal(upper$match_similarity, proper$match_similarity)

  edit_lower <- edit_match_name_("mercia almasensis", lookup_data)
  edit_upper <- edit_match_name_("MERCIA ALMASENSIS", lookup_data)
  expect_equal(edit_lower$taxon_name, "Myrcia almasensis")
  expect_equal(edit_upper$taxon_name, "Myrcia almasensis")
  expect_equal(edit_lower$match_edit_distance, 1)
  expect_equal(edit_upper$match_edit_distance, 1)
})

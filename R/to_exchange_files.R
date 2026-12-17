#' @title Transfer Observations and Metadata to GloboXylo DB
#'
#' @description
#' This function processes the observations and metadata data from Excel files and prepares them for insertion into the GloboXylo database. 
#' It loads observation and metadata data, processes the data frames, and generates various exchange files for different categories (e.g., sample, tree, zone).
#'
#' @param obs_file_path Character. The file path to the observations Excel file.
#' @param meta_file_path Character. The file path to the metadata Excel file.
#' @param dir Character. Directory where files should be saved. Defaults to tempdir().
#' @param dataset_name Character. Name of the dataset. Defaults to NULL.
#' @param version Numeric. Version number for the dataset. Defaults to 1.
#' @param embargo Date. Embargo date for the dataset. Defaults to the current date.
#' @param description Character. Description of the dataset. Defaults to "your dataset description".
#'
#' @return
#' Saves processed data frames as CSV files in the specified directory.
#' 
#' @examples
#' \dontrun{
#' obs_file_path <- system.file("extdata", "Ltal.2007_xylo_data_2025-06-22.xlsx", package = "xyloR")
#' meta_file_path <- system.file("extdata", "Ltal.2007_xylo_meta_2025-06-22.xlsx", package = "xyloR")
#' dir <- tempdir()
#' dataset_name <- "test"
#' to_exchange_files(obs_file_path, meta_file_path)
#' }
#'
#' @import dplyr
#' @import readxl
#' @import writexl
#' @importFrom readr write_csv
#' @importFrom stringr str_extract
#' @export
to_exchange_files <- function(obs_file_path, meta_file_path, dir = tempdir(), dataset_name = "name_your_dataset", version = 1, embargo = Sys.Date(), description = "your dataset description") {


  # Hierarchical Exchange Export V2 -- candidate for regression testing.
  # Requires dplyr >= 1.1.1 for explicit join cardinality.
  fail <- function(message) stop(message, call. = FALSE)
  require_cols <- function(x, cols, label) {
    missing <- setdiff(cols, names(x))
    if (length(missing)) fail(paste(label, "missing columns:", paste(missing, collapse = ", ")))
  }
  unique_key <- function(x, keys, label, optional = character()) {
    require_cols(x, keys, label)
    for (k in setdiff(keys, optional)) {
      if (any(is.na(x[[k]]) | !nzchar(trimws(as.character(x[[k]])))))
        fail(paste(label, "has missing key:", k))
    }
    if (anyDuplicated(x[keys])) fail(paste(label, "has ambiguous keys:", paste(keys, collapse = ", ")))
  }
  reference <- function(child, parent, keys, label) {
    if (nrow(dplyr::anti_join(child, parent, by = keys))) fail(paste("Unmatched", label))
  }
  date_normalize <- function(x) {
    if (inherits(x, "Date")) return(x)
    if (inherits(x, "POSIXt")) return(as.Date(x, tz = "UTC"))
    x <- trimws(as.character(x))
    out <- rep(as.Date(NA), length(x))
    i <- !is.na(x) & grepl("^[0-9]+(\\.[0-9]+)?$", x)
    out[i] <- as.Date(as.numeric(x[i]), origin = "1899-12-30")
    i <- !is.na(x) & grepl("^\\d{4}-\\d{2}-\\d{2}$", x)
    out[i] <- as.Date(x[i], format = "%Y-%m-%d")
    i <- !is.na(x) & grepl("^\\d{1,2}/\\d{1,2}/\\d{4}$", x)
    out[i] <- as.Date(x[i], format = "%d/%m/%Y")
    out
  }
  read_sheet <- function(path, sheet) {
    x <- readxl::read_excel(path, sheet = sheet)
    x <- x[-seq_len(6), , drop = FALSE]
    x[rowSums(!is.na(x)) > 0, , drop = FALSE]
  }
  obs <- read_sheet(obs_file_path, "Xylo_obs_data")
  meta <- setNames(lapply(c("sample", "tree", "site", "person"),
    function(s) read_sheet(meta_file_path, s)), c("sample", "tree", "site", "person"))
  if (!nrow(obs)) fail("No observations found")
  sk <- c("sample_label", "sample_id")
  tk <- c("site_label", "plot_label", "tree_label")
  zk <- c("network_label", "site_label", "plot_label")
  codes <- c("suggested_network_code", "suggested_site_code", "suggested_plot_code")
  clean_keys <- function(x, keys) {
    require_cols(x, keys, "Input")
    x %>% mutate(across(all_of(keys), ~ na_if(trimws(as.character(.x)), "")))
  }
  obs <- clean_keys(obs, c(zk, "tree_label", sk))
  meta$sample <- clean_keys(meta$sample, c(sk, "tree_label", "suggested_sample_code"))
  meta$tree <- clean_keys(meta$tree, c(tk, "suggested_tree_code", "suggested_plot_code"))
  meta$site <- clean_keys(meta$site, c(zk, codes))
  # Missing optional levels collapse to the site. Do not invent a new zone.
  obs <- obs %>% mutate(network_label = coalesce(network_label, site_label),
                         plot_label = coalesce(plot_label, site_label))
  meta$tree <- meta$tree %>% mutate(plot_label = coalesce(plot_label, site_label))
  meta$site <- meta$site %>% mutate(
    network_label = coalesce(network_label, site_label),
    plot_label = coalesce(plot_label, site_label),
    suggested_network_code = if_else(network_label == site_label,
      coalesce(suggested_network_code, suggested_site_code), suggested_network_code),
    suggested_plot_code = if_else(plot_label == site_label,
      coalesce(suggested_plot_code, suggested_site_code), suggested_plot_code))
  unique_key(meta$site, zk, "Site metadata")
  unique_key(meta$tree, tk, "Tree metadata")
  unique_key(meta$sample, sk, "Sample metadata", "sample_id")
  # Tree worksheet has no network identifier: reject cross-network ambiguity.
  tree_identity <- obs %>% distinct(across(all_of(c(zk, "tree_label"))))
  unique_key(tree_identity, tk, "Observation tree identity across networks")
  obs$sample_date <- date_normalize(obs$sample_date)
  meta$sample$sample_date <- date_normalize(meta$sample$sample_date)
  if (anyNA(obs$sample_date) || anyNA(meta$sample$sample_date)) fail("Invalid or missing sampling dates")
  lookup <- obs %>% distinct(across(all_of(c(zk, "tree_label", sk, "sample_date"))))
  unique_key(lookup, sk, "Observation sample identity", "sample_id")
  reference(lookup, meta$sample, c(sk, "tree_label", "sample_date"), "observation samples or dates")
  reference(meta$sample, lookup, c(sk, "tree_label", "sample_date"), "metadata samples or dates")
  reference(tree_identity, meta$tree, tk, "observation trees")
  reference(meta$tree, tree_identity, tk, "metadata trees")
  reference(tree_identity, meta$site, zk, "observation zones")
  reference(meta$site, tree_identity, zk, "metadata zones")
  zones <- meta$site
  unique_key(zones, c(zk, codes), "Zone codes")
  if (any(vapply(zones[codes], function(x) any(grepl(".", x, fixed = TRUE)), logical(1))))
    fail("Zone codes cannot contain the hierarchy separator (.)")
  zones <- zones %>% mutate(
    network_path = suggested_network_code,
    site_path = if_else(suggested_network_code == suggested_site_code,
      suggested_site_code, paste(suggested_network_code, suggested_site_code, sep = ".")),
    zone_hierarchy = if_else(suggested_plot_code == suggested_site_code,
      site_path, paste(site_path, suggested_plot_code, sep = ".")))
  unique_key(zones, "zone_hierarchy", "Leaf zones")
  network_map <- zones %>% distinct(network_label, suggested_network_code)
  unique_key(network_map, "network_label", "Network label mapping")
  unique_key(network_map, "suggested_network_code", "Network code mapping")
  site_map <- zones %>% distinct(network_label, site_label, site_path)
  unique_key(site_map, c("network_label", "site_label"), "Site label mapping")
  unique_key(site_map, "site_path", "Site code mapping")
  table_zone <- bind_rows(
    zones %>% filter(network_path != site_path) %>% distinct(network_path, suggested_network_code, network_label) %>%
      transmute(zone_hierarchy = network_path, zone_code = suggested_network_code, zone_label = network_label, zone_type = "network"),
    zones %>% distinct(site_path, suggested_site_code, site_label) %>%
      transmute(zone_hierarchy = site_path, zone_code = suggested_site_code, zone_label = site_label, zone_type = "site"),
    zones %>% filter(zone_hierarchy != site_path) %>%
      transmute(zone_hierarchy, zone_code = suggested_plot_code, zone_label = plot_label, zone_type = "plot"))
  unique_key(table_zone, "zone_hierarchy", "Study zones")
  trees <- tree_identity %>% left_join(meta$tree, by = tk, relationship = "one-to-one") %>%
    left_join(zones %>% select(all_of(zk), zone_hierarchy, zone_plot_code = suggested_plot_code), by = zk, relationship = "many-to-one")
  if (any(!is.na(trees$suggested_plot_code) & trees$suggested_plot_code != trees$zone_plot_code)) fail("Tree and site plot codes disagree")
  tree_key <- c("zone_hierarchy", "suggested_tree_code")
  sample_key <- c(tree_key, "suggested_sample_code")
  unique_key(trees, tree_key, "Export trees")
  base <- meta$sample %>% left_join(lookup, by = c(sk, "tree_label", "sample_date"), relationship = "one-to-one") %>%
    left_join(trees %>% select(all_of(c(zk, "tree_label", tree_key, "species_code"))), by = c(zk, "tree_label"), relationship = "many-to-one")
  unique_key(base, sample_key, "Export samples")
  sample_data <- base %>% transmute(zone_hierarchy, suggested_tree_code, suggested_sample_code,
    sampling_date = format(sample_date, "%d/%m/%Y"), sample_label, comment = NA_character_) %>%
    arrange(zone_hierarchy, suggested_tree_code, sampling_date)
  tree_data <- trees %>% transmute(zone_hierarchy, species_code, suggested_tree_code, tree_label, comment = NA_character_) %>%
    arrange(zone_hierarchy, suggested_tree_code)
  descriptors <- c("Observation_measure", "Date_measure", "Precision_date_measure")
  add_descriptors <- function(x) {
    for (v in descriptors) x[[v]] <- NA_character_
    x
  }
  obs_vars <- setdiff(names(obs), c(zk, sk, "tree_label", "tree_species", "sample_date", "sample_comment"))
  sample_vars <- setdiff(names(meta$sample), c(sk, "tree_label", "sample_date", "suggested_sample_code", "sample_comment"))
  if (length(intersect(obs_vars, sample_vars))) fail("Observation and sample metadata variables overlap")
  measure_sample <- base %>% select(all_of(c(sample_key, sk, "sample_date", sample_vars, "sample_comment"))) %>%
    left_join(obs %>% select(all_of(c(sk, obs_vars))), by = sk, relationship = "one-to-many") %>%
    mutate(sampling_date = format(sample_date, "%d/%m/%Y")) %>% add_descriptors() %>%
    select(all_of(c(sample_key, "sampling_date", descriptors, "measure_type", "measure_repetition", sample_vars,
      setdiff(obs_vars, c("measure_type", "measure_repetition")), "sample_comment")))
  tree_vars <- setdiff(names(meta$tree), c(tk, "suggested_tree_code", "suggested_plot_code", "tree_species", "species_code", "number_of_samples"))
  measure_tree <- trees %>% add_descriptors() %>% select(all_of(c(tree_key, descriptors, tree_vars)))
  # Allocate only complete, identical values to a parent; preserve missingness.
  env_vars <- setdiff(names(meta$site), c(zk, codes, "site_country_code", "number_of_trees"))
  pi_vars <- c("last_name", "first_name", "email", "orcid", "main_organization_name", "main_organization_registry", "department", "street", "postal_code", "city", "organization_country", "organization_country_code")
  measure_zone <- table_zone %>% add_descriptors() %>% mutate(
    network_label = if_else(zone_type == "network", zone_label, NA_character_),
    site_label = if_else(zone_type == "site", zone_label, NA_character_),
    plot_label = if_else(zone_type == "plot", zone_label, NA_character_))
  for (v in c(env_vars, "site_country_code", pi_vars)) measure_zone[[v]] <- NA_character_
  put <- function(path, variable, value) {
    i <- match(path, measure_zone$zone_hierarchy)
    if (anyNA(i)) fail("Missing metadata allocation zone")
    measure_zone[[variable]][i] <<- as.character(value)
  }
  for (site in unique(zones$site_path)) {
    rows <- zones[zones$site_path == site, , drop = FALSE]
    for (v in c(env_vars, "site_country_code")) {
      x <- as.character(rows[[v]])
      if (all(is.na(x))) next
      if (!anyNA(x) && length(unique(x)) == 1L) put(site, v, x[1])
      else {
        if (any(rows$zone_hierarchy == site)) fail(paste("Cannot represent conflicting metadata at collapsed site", site, v))
        put(rows$zone_hierarchy, v, x)
      }
    }
  }
  # Preserve legacy country duplication at network and site where safe.
  for (net in table_zone$zone_hierarchy[table_zone$zone_type == "network"]) {
    x <- as.character(zones$site_country_code[zones$network_path == net])
    if (length(x) && !anyNA(x) && length(unique(x)) == 1L) put(net, "site_country_code", x[1])
  }
  for (v in c(env_vars, "site_country_code")) {
    actual <- coalesce(measure_zone[[v]][match(zones$zone_hierarchy, measure_zone$zone_hierarchy)],
                       measure_zone[[v]][match(zones$site_path, measure_zone$zone_hierarchy)])
    if (!identical(unname(actual), unname(as.character(zones[[v]])))) fail(paste("Metadata reconstruction failed:", v))
  }
  require_cols(meta$person, c("person_role", pi_vars), "Person metadata")
  pi <- meta$person[grepl("Principal Investigator", meta$person$person_role, ignore.case = TRUE), , drop = FALSE]
  contact <- meta$person[grepl("Contact", meta$person$person_role, ignore.case = TRUE), , drop = FALSE]
  roots <- table_zone$zone_hierarchy[!grepl(".", table_zone$zone_hierarchy, fixed = TRUE)]
  if (nrow(contact) != 1L) fail("Exactly one dataset contact is required")
  if (nrow(pi) != 1L || length(roots) != 1L) fail("Cannot assign PI unambiguously: exactly one PI and one root zone required")
  for (v in pi_vars) put(roots, v, pi[[v]])
  measure_zone <- measure_zone %>% select(all_of(c("zone_hierarchy", descriptors, pi_vars,
    "network_label", "site_country_code", "site_label", "plot_label", env_vars)))
  # Validate before writing any output.
  reference(tree_data, table_zone, "zone_hierarchy", "tree zones")
  reference(sample_data, tree_data, tree_key, "sample trees")
  reference(measure_sample, sample_data, sample_key, "sample measurements")
  reference(sample_data, measure_sample, sample_key, "samples without measurements")
  unique_key(measure_tree, tree_key, "Tree measurements")
  unique_key(measure_zone, "zone_hierarchy", "Zone measurements")
  if (nrow(measure_sample) != nrow(obs) || nrow(sample_data) != nrow(lookup) ||
      nrow(measure_tree) != nrow(tree_data) || nrow(measure_zone) != nrow(table_zone)) fail("Export row counts disagree")
  # Compare all observation measurement columns as a multiset.
  original_values <- obs %>% select(all_of(c(sk, obs_vars))) %>% count(across(everything()), name = ".n")
  exported_values <- measure_sample %>% left_join(base %>% select(all_of(c(sample_key, sk))), by = sample_key, relationship = "many-to-one") %>%
    select(all_of(c(sk, obs_vars))) %>% count(across(everything()), name = ".n")
  if (!dplyr::setequal(original_values, exported_values)) fail("Observation values changed during export")
  metainfo <- function(x, exclude) {
    v <- setdiff(names(x), exclude)
    tibble::tibble(code_variable_fichier = v, colonne_ignore = 0, code_variable_base = v,
      date_mesure = NA, precision_date_mesure = NA, protocole = NA, norme = NA,
      norme_version = NA, type_mesure = NA, operateur_role = NA, precision_mesure = NA, code_variable_liee = NA)
  }
  if (is.null(dataset_name)) dataset_name <- "name_your_dataset"
  dataset <- tibble::tibble(code = paste(contact$last_name, dataset_name, sep = "_"),
    label = paste("The GloboXylo exchange files named", dataset_name, "version", version, "created by", contact$first_name, contact$last_name, "using xyloR on", Sys.Date()),
    version = version, embargo = format(as.Date(embargo), "%d/%m/%Y"), description = description, note = NA_character_)
  dataset$description <- gsub("\n", "\\\\n", dataset$description)
  work <- tibble::tibble(ancienne_version = "false", measure_zon = "true", measure_tre = "true", sample = "true", measure_sam = "true")
  tables <- list(sample = sample_data, tree = tree_data, zone_etude = table_zone,
    measure_sam = measure_sample, measure_tre = measure_tree, measure_zon = measure_zone,
    measure_sam_metainfos = metainfo(measure_sample, c(sample_key, "sampling_date", descriptors, "measure_repetition")),
    measure_tre_metainfos = metainfo(measure_tree, c(tree_key, descriptors)),
    measure_zon_metainfos = metainfo(measure_zone, c("zone_hierarchy", descriptors)), dataset = dataset, work = work)
  if (!dir.exists(dir) && !dir.create(dir, recursive = TRUE)) fail("Cannot create export directory")
  for (nm in names(tables)) {
    readr::write_csv2(tables[[nm]], file.path(dir, paste0(nm, ".csv")), na = "",
      quote = if (nm == "dataset") "none" else "needed")
  }
  return(paste("Files saved in", dir))
}

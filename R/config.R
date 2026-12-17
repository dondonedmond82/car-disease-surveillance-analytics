# Configuration ------------------------------------------------------------------------

`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a

#' Read the YAML configuration files.
load_config <- function(config_dir = "config") {
  regions <- yaml::read_yaml(file.path(config_dir, "regions.yaml"))
  alerts <- yaml::read_yaml(file.path(config_dir, "alerts.yaml"))

  districts <- do.call(rbind, lapply(regions$regions, function(r) {
    do.call(rbind, lapply(r$districts, function(d) {
      data.frame(region = r$code, region_name = r$name, district = d$name,
                 population = as.numeric(d$population), lat = d$lat, lon = d$lon,
                 stringsAsFactors = FALSE)
    }))
  }))
  diseases <- do.call(rbind, lapply(regions$diseases, function(d) {
    data.frame(code = d$code, label = d$label, stringsAsFactors = FALSE)
  }))
  aliases <- unlist(lapply(regions$diseases, function(d) {
    stats::setNames(rep(d$code, length(d$aliases) + 1), c(norm_key(d$code), norm_key(d$aliases)))
  }))

  list(
    districts = districts,
    diseases = diseases,
    disease_aliases = aliases,
    settings = regions$settings,
    alerts = alerts
  )
}

#' Lower-case, accent-free, letters and digits only: "Ombella M'Poko " -> "ombellampoko".
norm_key <- function(x) {
  x <- iconv(as.character(x), to = "ASCII//TRANSLIT", sub = "")
  gsub("[^a-z0-9]", "", tolower(trimws(x)))
}

disease_label <- function(cfg, code) {
  out <- cfg$diseases$label[match(code, cfg$diseases$code)]
  ifelse(is.na(out), code, out)
}

# Epidemiological (ISO) weeks ---------------------------------------------------------

#' Monday of ISO week `week` of `year`.
epi_week_start <- function(year, week) {
  jan4 <- as.Date(sprintf("%d-01-04", as.integer(year)))
  jan4 - (as.integer(format(jan4, "%u")) - 1) + 7 * (as.integer(week) - 1)
}

epi_week_label <- function(date) {
  date <- as.Date(date)
  sprintf("%s-W%02d", format(date, "%G"), as.integer(format(date, "%V")))
}

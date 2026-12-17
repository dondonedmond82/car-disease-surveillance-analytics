# KPI-triggered alerts and SMS -----------------------------------------------------------

#' All alerts raised by the rules, for every district and week.
evaluate_alerts <- function(dk, cfg) {
  out <- list()
  for (r in cfg$alerts$rules) {
    d <- if (identical(r$disease, "ANY")) dk else dk[dk$disease == r$disease, ]
    if (!nrow(d)) next
    value <- switch(r$metric,
      missing = as.numeric(!d$reported),
      cases = d$cases,
      suspected = ifelse(is.na(d$suspected), 0, d$suspected),
      d[[r$metric]]
    )
    hit <- !is.na(value) & value > r$threshold
    if (!is.null(r$min_cases)) hit <- hit & d$cases >= r$min_cases
    if (!is.null(r$min_tests)) hit <- hit & !is.na(d$tested) & d$tested >= r$min_tests
    if (!is.null(r$min_cum_cases)) hit <- hit & d$cum_cases >= r$min_cum_cases
    if (identical(r$metric, "missing")) hit <- hit & d$disease == cfg$diseases$code[1]
    if (!any(hit)) next
    h <- d[hit, ]
    out[[r$id]] <- data.frame(
      alert_id = paste(r$id, h$district, h$disease, h$epi_week_label, sep = "|"),
      rule = r$id, label = r$label, severity = r$severity %||% "medium",
      district = h$district, region = h$region, disease = h$disease,
      week_start = h$week_start, epi_week_label = h$epi_week_label,
      value = value[hit], threshold = r$threshold,
      cases = h$cases, stringsAsFactors = FALSE
    )
  }
  if (!length(out)) return(NULL)
  alerts <- do.call(rbind, out)
  alerts$message <- alert_message(alerts, cfg)
  rownames(alerts) <- NULL
  alerts
}

format_value <- function(rule, value) {
  ifelse(rule %in% c("covid_positivity", "covid_cfr"), sprintf("%.1f%%", 100 * value),
  ifelse(rule == "covid_growth", sprintf("+%.0f%%", 100 * value),
  ifelse(rule == "covid_incidence", sprintf("%.1f per 100,000", value),
         sprintf("%.0f", value))))
}

alert_message <- function(a, cfg) {
  sender <- cfg$alerts$sms$sender %||% "SURV"
  detail <- ifelse(a$rule == "missing_report", "no report received",
                   sprintf("%s (threshold %s), %d cases", format_value(a$rule, a$value),
                           format_value(a$rule, a$threshold), as.integer(a$cases)))
  sprintf("[%s] %s ALERT %s - %s (%s) %s: %s. %s", sender, toupper(a$severity),
          disease_label(cfg, a$disease), a$district, a$region, a$epi_week_label, a$label, detail)
}

mask_phone <- function(x) ifelse(nchar(x) > 4, paste0("***", substr(x, nchar(x) - 1, nchar(x))), "")

recipients_for <- function(alert, cfg) {
  out <- list()
  for (r in cfg$alerts$recipients) {
    env <- gsub("{region}", alert$region, r$phone_env, fixed = TRUE)
    role <- if (identical(r$scope, "region")) paste(r$role, alert$region) else r$role
    out[[length(out) + 1]] <- data.frame(role = role, phone = Sys.getenv(env), stringsAsFactors = FALSE)
  }
  do.call(rbind, out)
}

#' Send one SMS. Modes: "simulate" (default, nothing is sent) or "twilio".
send_sms <- function(phone, message, cfg) {
  mode <- Sys.getenv("SMS_MODE", cfg$alerts$sms$mode %||% "simulate")
  if (mode != "twilio") return("simulated")
  if (!nzchar(phone)) return("skipped: no phone number")
  sid <- Sys.getenv("TWILIO_ACCOUNT_SID")
  token <- Sys.getenv("TWILIO_AUTH_TOKEN")
  from <- Sys.getenv("TWILIO_FROM")
  if (!nzchar(sid) || !nzchar(token) || !nzchar(from)) return("failed: Twilio settings missing")
  res <- tryCatch({
    req <- httr2::request(sprintf("https://api.twilio.com/2010-04-01/Accounts/%s/Messages.json", sid))
    req <- httr2::req_auth_basic(req, sid, token)
    req <- httr2::req_body_form(req, To = phone, From = from, Body = message)
    httr2::req_perform(req)
    "sent"
  }, error = function(e) paste("failed:", conditionMessage(e)))
  res
}

#' Send SMS for new alerts of the latest week; log every message.
dispatch_alerts <- function(new_alerts, latest_week, cfg) {
  if (is.null(new_alerts) || !nrow(new_alerts)) return(NULL)
  now <- format(Sys.time(), "%Y-%m-%d %H:%M:%S")
  logs <- list()
  for (i in seq_len(nrow(new_alerts))) {
    a <- new_alerts[i, ]
    current <- a$week_start == latest_week
    for (j in seq_len(nrow(rc <- recipients_for(a, cfg)))) {
      status <- if (current) send_sms(rc$phone[j], a$message, cfg) else "not sent (historical)"
      logs[[length(logs) + 1]] <- data.frame(
        alert_id = a$alert_id, recipient = rc$role[j], phone = mask_phone(rc$phone[j]),
        status = status, sent_at = now, message = a$message, stringsAsFactors = FALSE
      )
    }
  }
  do.call(rbind, logs)
}

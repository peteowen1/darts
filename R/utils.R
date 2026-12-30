#' Utility helpers for name normalization, tour classification, and safe HTTP
#'
#' @name darts-utils
NULL

#' Normalize a darts player name to canonical "First Last" format
#'
#' Handles DartConnect's `"Last, First"` format, Unicode diacritics,
#' extra whitespace, punctuation variants, and known PDC player aliases.
#'
#' @param x Character vector of raw player names.
#' @return Character vector of normalized player names.
#' @export
normalize_player_name <- function(x) {
  x <- as.character(x)
  out <- trimws(x)

  # Strip parenthetical suffixes like "(ENG)" or "(1)" or "(Q)"
  out <- gsub("\\s*\\([^)]*\\)\\s*", " ", out)
  # Strip leading seed numbers like "1. " or "(1) "
  out <- gsub("^\\s*\\d+\\.?\\s+", "", out)

  # Convert "Last, First" (DartConnect format) -> "First Last"
  has_comma <- !is.na(out) & grepl(",", out, fixed = TRUE)
  if (any(has_comma)) {
    parts <- strsplit(out[has_comma], ",", fixed = TRUE)
    out[has_comma] <- vapply(parts, function(p) {
      if (length(p) >= 2L) {
        paste(trimws(p[2]), trimws(p[1]))
      } else {
        trimws(p[1])
      }
    }, character(1))
  }

  # Collapse whitespace
  out <- trimws(gsub("\\s+", " ", out))

  # Apply known canonical aliases (case-insensitive key match)
  aliases <- player_name_aliases()
  key <- make_player_key(out)
  hit <- match(key, names(aliases))
  matched <- !is.na(hit)
  if (any(matched)) {
    out[matched] <- unname(aliases[hit[matched]])
  }

  out
}

#' Create a lowercase ASCII matching key for player names
#'
#' Strips diacritics, apostrophes, hyphens, and punctuation so minor spelling
#' differences (`"Jeffrey de Zwaan"` vs `"Jeffrey De Zwaan"`,
#' `"Jose de Sousa"` vs `"José de Sousa"`) join cleanly.
#'
#' @param x Character vector of player names.
#' @return Lowercase ASCII alphanumeric+space key.
#' @export
make_player_key <- function(x) {
  x <- as.character(x)
  # Transliterate common European diacritics to ASCII
  ascii <- iconv(x, from = "UTF-8", to = "ASCII//TRANSLIT")
  ascii[is.na(ascii)] <- x[is.na(ascii)]
  ascii <- tolower(ascii)
  ascii <- gsub("['`\u2019\u2018]", "", ascii)
  ascii <- gsub("[^a-z0-9]+", " ", ascii)
  trimws(gsub("\\s+", " ", ascii))
}

#' Canonical player name alias table (key -> canonical display name)
#'
#' @return Named character vector.
#' @keywords internal
player_name_aliases <- function() {
  c(
    "michael van gerwen" = "Michael van Gerwen",
    "raymond van barneveld" = "Raymond van Barneveld",
    "dirk van duijvenbode" = "Dirk van Duijvenbode",
    "gian van veen" = "Gian van Veen",
    "danny van trijp" = "Danny van Trijp",
    "berry van peer" = "Berry van Peer",
    "vincent van der voort" = "Vincent van der Voort",
    "dimitri van den bergh" = "Dimitri Van den Bergh",
    "mario vandenbogaerde" = "Mario Vandenbogaerde",
    "mike de decker" = "Mike De Decker",
    "jeffrey de zwaan" = "Jeffrey de Zwaan",
    "jeffrey de graaf" = "Jeffrey de Graaf",
    "jose de sousa" = "Jose de Sousa",
    "william oconnor" = "William O'Connor",
    "wessel nijman" = "Wessel Nijman",
    "jimmy van schie" = "Jimmy van Schie",
    "jermaine wattimena" = "Jermaine Wattimena",
    "martijn dragt" = "Martijn Dragt",
    "niels zonneveld" = "Niels Zonneveld",
    "richard veenstra" = "Richard Veenstra",
    "christiaan kist" = "Christian Kist",
    "mickey mansell" = "Mickey Mansell",
    "cameron menzies" = "Cameron Menzies",
    "mensur suljovic" = "Mensur Suljovic",
    "gabriel clemens" = "Gabriel Clemens",
    "martin schindler" = "Martin Schindler",
    "ricardo pietreczko" = "Ricardo Pietreczko",
    "florian hempel" = "Florian Hempel",
    "lukas wenig" = "Lukas Wenig",
    "niko springer" = "Niko Springer",
    "kai gotthardt" = "Kai Gotthardt",
    "krzysztof ratajski" = "Krzysztof Ratajski",
    "radek szaganski" = "Radek Szaganski",
    "sebastian bialecki" = "Sebastian Bialecki",
    "karel sedlacek" = "Karel Sedlacek",
    "madars razma" = "Madars Razma",
    "darius labanauskas" = "Darius Labanauskas",
    "cor dekker" = "Cor Dekker",
    "paolo nebrida" = "Paolo Nebrida",
    "alexis toylo" = "Alexis Toylo",
    "lourence ilagan" = "Lourence Ilagan",
    "christian perez" = "Christian Perez",
    "haruki muramatsu" = "Haruki Muramatsu",
    "ryusei azemoto" = "Ryusei Azemoto",
    "tomoya goto" = "Tomoya Goto",
    "lok yin lee" = "Lok Yin Lee",
    "lihao wen" = "Lihao Wen",
    "xiaochen zong" = "Xiaochen Zong",
    "kam weng cheng" = "Kam Weng Cheng",
    "rashad sweeting" = "Rashad Sweeting",
    "matt campbell" = "Matt Campbell",
    "jim long" = "Jim Long",
    "stowe bunts" = "Stowe Buntz",
    "stowe buntz" = "Stowe Buntz",
    "leonard gates" = "Leonard Gates",
    "adam sevada" = "Adam Sevada",
    "david munyua" = "David Munyua",
    "cameron carolis" = "Cameron Carolissen",
    "jesus salate" = "Jesus Salate",
    "beau greaves" = "Beau Greaves",
    "fallon sherrock" = "Fallon Sherrock",
    "noa lynn van leuven" = "Noa-Lynn van Leuven",
    "lisa ashton" = "Lisa Ashton",
    "gemma hayter" = "Gemma Hayter",
    "rusty jake rodriguez" = "Rusty-Jake Rodriguez",
    "rowby john rodriguez" = "Rowby-John Rodriguez",
    "haupai puha" = "Haupai Puha",
    "ben robb" = "Ben Robb",
    "gordon mathers" = "Gordon Mathers",
    "raymond smith" = "Raymond Smith",
    "damon heta" = "Damon Heta",
    "simon whitlock" = "Simon Whitlock",
    "joe comito" = "Joe Comito",
    "mal cuming" = "Mal Cuming",
    "tim pusey" = "Tim Pusey",
    "fred krueger" = "Frederick Krueger",
    "frederick krueger" = "Frederick Krueger",
    "dawid herberg" = "Dawid Herberg"
  )
}

#' Classify a tournament title into a standard tour tier
#'
#' @param title Character vector of tournament names.
#' @return Character vector of tier labels matching `DARTS_DEFAULTS$tier_prior_3da`.
#' @export
classify_tour_tier <- function(title) {
  t_low <- tolower(as.character(title))
  dplyr::case_when(
    grepl("world championship|premier league|world matchplay|world grand prix|grand slam|uk open|players championship finals|european championship|the masters|world masters|world series.*finals", t_low) &
      !grepl("qualifier|youth|women|junior|jdc", t_low) ~ "major_tv",
    grepl("european tour|darts open|darts grand prix|darts trophy|darts masters|flanders|baltic sea|german darts|belgian darts|dutch darts|austrian darts|hungarian darts|czech darts|swiss darts", t_low) &
      !grepl("qualifier", t_low) ~ "euro_tour",
    grepl("players championship", t_low) & !grepl("finals|qualifier", t_low) ~ "players_championship",
    grepl("qualifier|q-school|q school|tour card", t_low) ~ "qualifier",
    grepl("challenge tour", t_low) ~ "challenge_tour",
    grepl("development tour|world youth|jdc", t_low) ~ "development_tour",
    grepl("women", t_low) ~ "womens_series",
    grepl("asian|china|cdc|anz|dpa|dpnz|nordic|baltic|latin|african|super league|european championship|india|japan|philippines", t_low) ~ "regional",
    TRUE ~ "other"
  )
}

#' Safe null-coalescing operator
#' @noRd
`%||%` <- function(a, b) if (!is.null(a) && length(a) > 0) a else b

#' Safe numeric conversion without warnings
#' @keywords internal
safe_num <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_real_)
  suppressWarnings(as.numeric(x))
}

#' Safe integer conversion without warnings
#' @keywords internal
safe_int <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_integer_)
  suppressWarnings(as.integer(x))
}

#' Perform an HTTP GET with polite retry and backoff
#'
#' @param url Character URL.
#' @param headers Named character vector of extra headers.
#' @param timeout Timeout in seconds.
#' @param max_tries Maximum retry attempts.
#' @return An `httr2_response` object.
#' @keywords internal
http_get_retry <- function(url, headers = NULL, timeout = 30, max_tries = 3) {
  req <- httr2::request(url) |>
    httr2::req_user_agent(DEFAULT_USER_AGENT) |>
    httr2::req_timeout(timeout) |>
    httr2::req_retry(
      max_tries = max_tries,
      backoff = ~ 1.5 ^ .x,
      retry_on_failure = TRUE
    ) |>
    httr2::req_error(is_error = \(r) FALSE)
  if (!is.null(headers) && length(headers) > 0) {
    req <- do.call(httr2::req_headers, c(list(.req = req), as.list(headers)))
  }
  httr2::req_perform(req)
}

#' Extract Inertia.js JSON payload from HTML
#'
#' Supports both DartConnect's `<script data-page="app" type="application/json">`
#' format and classic `<div id="app" data-page="...">` format.
#'
#' @param html_txt Character scalar HTML.
#' @return Parsed R list (`simplifyVector = FALSE`), or `NULL` if not found.
#' @keywords internal
extract_inertia_json <- function(html_txt) {
  if (is.null(html_txt) || !nzchar(html_txt)) return(NULL)
  m <- regmatches(
    html_txt,
    regexpr('<script[^>]*data-page="app"[^>]*>.*?</script>', html_txt, perl = TRUE)
  )
  if (length(m) == 1L && nzchar(m)) {
    json_str <- sub('^<script[^>]*>(.*)</script>$', '\\1', m, perl = TRUE)
    return(jsonlite::fromJSON(json_str, simplifyVector = FALSE))
  }
  doc <- tryCatch(xml2::read_html(html_txt), error = function(e) NULL)
  if (is.null(doc)) return(NULL)
  node <- rvest::html_element(doc, "#app[data-page], div[data-page]")
  if (inherits(node, "xml_missing")) return(NULL)
  dp <- rvest::html_attr(node, "data-page")
  if (is.na(dp) || !nzchar(dp)) return(NULL)
  jsonlite::fromJSON(dp, simplifyVector = FALSE)
}

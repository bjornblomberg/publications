#!/usr/bin/env Rscript
# Builds a publication list for bjornblomberg.org from OpenAlex (which reads ORCID/Crossref/PubMed).
# Needs R >= 4.1 and the packages httr2 and jsonlite.
# Needs a free OpenAlex API key in the environment variable OPENALEX_API_KEY.
# Output: docs/publications.html (full page, for an iframe) and docs/publications_embed.html (fragment, for pasting).

library(httr2)
library(jsonlite)

## ---- Settings you may want to change -----------------------------------------------------------
orcid        <- "0000-0001-5647-4297"
my_surname   <- "Blomberg"          # this surname is shown in bold in author lists
max_authors  <- 5                   # authors shown before "et al."

# Look of the full page (publications.html). Change these to match bjornblomberg.org.
site_url <- "https://www.bjornblomberg.org"       # the "Back" link goes here (could be your Publications page)
accent   <- "#0b4f8a"                             # main colour: links, buttons, header line (hex code)
font     <- "system-ui,-apple-system,'Segoe UI',Roboto,sans-serif"   # font stack
out_dir      <- "docs"
skip_types   <- c("peer-review", "paratext", "erratum", "dataset", "preprint")  # remove "preprint" to keep preprints

# Hide list for articles that should not be in the list
hide_dois    <- c(
  "10.3109/00365528809093879",
  "10.3109/00365528809091715",
  "10.1055/s-2007-1008995",
  "10.1055/s-2007-1010548",
  "10.1111/j.1699-0463.1989.tb00755.x",
  "10.1136/gut.34.5.599",
  "10.1136/jcp.47.7.667",
  "10.3109/00365529409090450",
  "10.1136/gut.40.3.431-b",
  "10.1111/j.1572-0241.1998.00628.x",
  "10.1136/jcp.53.4.318",
  "10.1055/s-2007-1008995",
  "10.1097/00054725-200008000-00008",
  "10.1080/00365520500529488",
  "10.1080/00365520600610618",
  "10.1002/ibd.20255",
  "10.1111/j.1365-2036.2012.05203.x",
  "10.1111/apt.12176",
  "10.1111/j.1365-2036.2012.05146.x",
  "10.1111/apt.12213"
)
  
# Optional: hide every paper whose title contains these words (not case sensitive)
hide_titles  <- character(0)    # e.g. c("duodenal ulcer", "Helicobacter pylori")



# High impact tab: your own selection, shown in exactly this order (first = top).
# DOIs without https://doi.org/ ; upper or lower case both work. Edit, add, remove and reorder freely.
high_impact_dois <- c(
  "10.1038/s41591-021-01433-3",      # Nature Medicine 2021, long COVID in home-isolated patients
  "10.1016/S1473-3099(26)00244-6",   # Lancet Infect Dis 2026, PANORAMIC Norway (nirmatrelvir to prevent long COVID)
  "10.1016/S2214-109X(25)00064-6",   # Lancet Glob Health 2025, ProRIDE
  "10.1016/S2214-109X(24)00255-9",   # Lancet Glob Health 2024, Ebola post-exposure prophylaxis
  "10.1016/j.xcrm.2022.100552",      # Cell Rep Med 2022, long COVID review
  "10.1016/j.xcrm.2026.102752",      # Cell Rep Med 2026, probiotics and resistant pathobionts
  "10.1016/j.ijid.2026.109150",      # Int J Infect Dis 2026, CoTrimResist
  "10.1093/cid/ciac655"              # Clin Infect Dis 2022, symptom burden after mild SARS-CoV-2
)

# Case reports cannot be told from the title alone, so list their DOIs here (lower case, no https://doi.org/)
case_report_dois <- c(
  "10.4045/tidsskr.25.0105", "10.4045/tidsskr.23.0614", "10.4045/tidsskr.23.0444",
  "10.1186/s12348-024-00408-y", "10.4045/tidsskr.19.0171", "10.1136/bcr-2022-249608",
  "10.1136/bcr-2020-240095", "10.12669/pjms.40.4.8685"
)

# Topic tags are set by words in the title. Adjust the patterns as you like.
topics <- list(
  "Long COVID" = "long.?covid|post.?covid|covid|sars-cov-2|coronavirus|nirmatrelvir",
  "AMR"        = "resistan|esbl|antimicrobial|antibiotic|carbapenem|klebsiella|enterococc|probiotic|ndm|mrsa",
  "Ebola/VHF"  = "ebola|marburg|haemorrhagic|hemorrhagic|filovirus|lassa",
  "Malaria"    = "malaria|plasmodium|antimalarial|artemether|artesunate|piperaquine"
)

## ---- Fetch from OpenAlex -----------------------------------------------------------------------
api_key <- Sys.getenv("OPENALEX_API_KEY")
if (!nzchar(api_key)) stop("Set the environment variable OPENALEX_API_KEY (free key from openalex.org/settings/api).")

`%||%` <- function(a, b) if (is.null(a)) b else a

fetch_all <- function() {
  works <- list()
  cursor <- "*"
  repeat {
    resp <- request("https://api.openalex.org/works") |>
      req_url_query(
        filter   = paste0("author.orcid:", orcid),
        per_page = 200,
        cursor   = cursor,
        select   = "id,doi,display_name,publication_year,type,authorships,primary_location,cited_by_count",
        api_key  = api_key
      ) |>
      req_retry(max_tries = 3) |>
      req_perform()
    body   <- resp_body_json(resp)
    works  <- c(works, body$results)
    cursor <- body$meta$next_cursor
    if (is.null(cursor) || length(body$results) == 0) break
  }
  works
}

raw <- fetch_all()
message("Fetched ", length(raw), " records from OpenAlex")

## ---- Tidy up -----------------------------------------------------------------------------------
# Repairs text that was saved with the wrong encoding, e.g. "BjÃ¸rn" -> "Bjørn", and makes sure all text is UTF-8
fix_enc <- function(x) {
  x <- enc2utf8(as.character(x))
  bad <- grepl("\u00C3|\u00C2", x)
  for (i in which(bad)) {
    for (to in c("latin1", "CP1252")) {
      y <- suppressWarnings(iconv(x[i], from = "UTF-8", to = to))
      if (!is.na(y)) {
        Encoding(y) <- "UTF-8"
        if (validUTF8(y)) { x[i] <- y; break }
      }
    }
  }
  x
}

parse_work <- function(w) {
  names_ <- vapply(w$authorships %||% list(), function(a) fix_enc(a$author$display_name %||% ""), character(1))
  doi <- sub("^https?://doi.org/", "", tolower(w$doi %||% ""))
  data.frame(
    title   = fix_enc(w$display_name %||% "(untitled)"),
    year    = w$publication_year %||% NA_integer_,
    type    = w$type %||% "",
    doi     = doi,
    venue   = fix_enc(w$primary_location$source$display_name %||% ""),
    authors = I(list(names_)),
    cited   = w$cited_by_count %||% 0L,
    stringsAsFactors = FALSE
  )
}

df <- do.call(rbind, lapply(raw, parse_work))

not_found <- setdiff(tolower(hide_dois), df$doi)
if (length(not_found)) message("Hide list: not found in the OpenAlex data (check spelling): ",
                               paste(not_found, collapse = ", "))
hide_title_hit <- rep(FALSE, nrow(df))
for (p in hide_titles) hide_title_hit <- hide_title_hit | grepl(p, df$title, ignore.case = TRUE)
n_before <- nrow(df)
df <- df[!(df$type %in% skip_types) & !(df$doi %in% tolower(hide_dois)) & !hide_title_hit & !is.na(df$year), ]
message("Removed ", n_before - nrow(df), " records (hide list, titles and unwanted types)")
                   
# Remove duplicates (for example a preprint and the published paper with the same title)
df <- df[order(-df$cited), ]
df <- df[!duplicated(gsub("[^a-z0-9]", "", tolower(df$title))), ]
df <- df[order(-df$year, -df$cited), ]

tags_for <- function(title, doi) {
  tg <- names(topics)[vapply(topics, function(p) grepl(p, title, ignore.case = TRUE), logical(1))]
  if (doi %in% case_report_dois) tg <- c(tg, "Case report")
  tg
}

## ---- Build HTML --------------------------------------------------------------------------------
esc <- function(x) {
  x <- gsub("&", "&amp;", x, fixed = TRUE)
  x <- gsub("<", "&lt;", x, fixed = TRUE)
  gsub(">", "&gt;", x, fixed = TRUE)
}

fmt_authors <- function(a) {
  n <- length(a)
  fmt <- function(x) {
    x <- esc(x)
    if (grepl(my_surname, x, fixed = TRUE)) paste0("<strong>", x, "</strong>") else x
  }
  fmt_all <- function(v) paste(vapply(v, fmt, character(1)), collapse = ", ")
  me <- which(grepl(my_surname, a, fixed = TRUE))[1]       # your position in the author list

  if (n <= max_authors) return(fmt_all(a))                                   # short list: show everyone
  if (is.na(me) || me <= max_authors) return(paste0(fmt_all(a[1:max_authors]), " et al."))

  # You are author number max_authors + 1 or later: show first authors, ..., you, and ... if more follow
  gap_before <- me > max_authors + 1
  paste0(
    fmt_all(a[1:max_authors]),
    if (gap_before) ", &hellip;, " else ", ",
    fmt(a[me]),
    if (me < n) ", &hellip;" else ""
  )
}

item_html <- function(i) {
  r    <- df[i, ]
  a    <- r$authors[[1]]
  tg   <- tags_for(r$title, r$doi)
  link <- if (nzchar(r$doi)) paste0("https://doi.org/", r$doi) else NA
  title <- if (!is.na(link)) paste0("<a href=\"", link, "\" target=\"_blank\" rel=\"noopener\">", esc(r$title), "</a>") else esc(r$title)
  paste0(
    "<li data-tags=\"", esc(paste(tg, collapse = "|")), "\">",
    "<div class=\"pt\">", title, "</div>",
    "<div class=\"pa\">", fmt_authors(a), "</div>",
    "<div class=\"pj\"><em>", esc(r$venue), "</em>, ", r$year, "</div>",
    "</li>"
  )
}

years <- sort(unique(df$year), decreasing = TRUE)
sections <- vapply(years, function(y) {
  idx <- which(df$year == y)
  paste0("<h3>", y, " <span class=\"n\">(", length(idx), ")</span></h3><ul>",
         paste(vapply(idx, item_html, character(1)), collapse = "\n"), "</ul>")
}, character(1))

# High impact tab: papers in the order given in high_impact_dois
hi_keys <- tolower(high_impact_dois)
hi_idx  <- match(hi_keys, df$doi)
if (any(is.na(hi_idx))) {
  warning("Not found in the list (check the DOI, or the paper is not in OpenAlex yet): ",
          paste(hi_keys[is.na(hi_idx)], collapse = ", "))
}
hi_idx  <- hi_idx[!is.na(hi_idx)]
hi_html <- if (length(hi_idx)) {
  paste0("<div class=\"hi\" style=\"display:none\"><ul>",
         paste(vapply(hi_idx, item_html, character(1)), collapse = "\n"), "</ul></div>")
} else ""

buttons <- paste0(
  "<button data-f=\"\" class=\"on\">All</button>",
  if (length(hi_idx)) "<button data-f=\"__hi\">High impact</button>" else "",
  paste0("<button data-f=\"", esc(c(names(topics), "Case report")), "\">", esc(c(names(topics), "Case report")), "</button>", collapse = "")
)

css <- "
.pubs{font-family:system-ui,-apple-system,Segoe UI,Roboto,sans-serif;line-height:1.45;color:#222;max-width:860px}
.pubs h3{margin:1.4em 0 .4em;border-bottom:1px solid #ddd;padding-bottom:.2em}
.pubs .n{color:#888;font-weight:400;font-size:.8em}
.pubs ul{list-style:none;padding:0;margin:0}
.pubs li{margin:.7em 0}
.pubs .pt a{font-weight:600;color:#0b4f8a;text-decoration:none}
.pubs .pt a:hover{text-decoration:underline}
.pubs .pa,.pubs .pj{font-size:.9em;color:#444}
.pubs .bar{margin:.5em 0 1em}
.pubs button{border:1px solid #bbb;background:#fff;border-radius:999px;padding:.25em .8em;margin:0 .3em .3em 0;cursor:pointer;font:inherit;font-size:.9em}
.pubs button.on{background:#0b4f8a;color:#fff;border-color:#0b4f8a}
.pubs .upd{font-size:.8em;color:#888;margin-top:2em}
"

js <- "
(function(){
 var root=document.currentScript.parentNode;
 var years=root.querySelector('.years'), hi=root.querySelector('.hi');
 root.querySelectorAll('.bar button').forEach(function(b){
  b.addEventListener('click',function(){
   root.querySelectorAll('.bar button').forEach(function(x){x.classList.remove('on')});
   b.classList.add('on'); var f=b.getAttribute('data-f');
   if(f==='__hi'){years.style.display='none'; if(hi)hi.style.display=''; send(); return;}
   years.style.display=''; if(hi)hi.style.display='none';
   root.querySelectorAll('li').forEach(function(li){
    var t=(li.getAttribute('data-tags')||'').split('|');
    li.style.display=(!f||t.indexOf(f)>-1)?'':'none';});
   root.querySelectorAll('h3').forEach(function(h){
    var ul=h.nextElementSibling, any=false;
    ul.querySelectorAll('li').forEach(function(li){if(li.style.display!=='none')any=true});
    h.style.display=ul.style.display=any?'':'none';});
   send();});});
 function send(){try{parent.postMessage({pubsHeight:document.documentElement.scrollHeight},'*')}catch(e){}}
 window.addEventListener('load',send);
})();
"

css <- gsub("#0b4f8a", accent, css, fixed = TRUE)
css <- gsub("system-ui,-apple-system,Segoe UI,Roboto,sans-serif", font, css, fixed = TRUE)

body <- paste0(
  "<div class=\"pubs\"><style>", css, "</style>",
  "<p>", nrow(df), " publications. Source: OpenAlex (linked to ORCID <a href=\"https://orcid.org/", orcid, "\">", orcid, "</a>).</p>",
  "<div class=\"bar\">", buttons, "</div>",
  "<div class=\"years\">", paste(sections, collapse = "\n"), "</div>",
  hi_html,
  "<p class=\"upd\">Updated ", format(Sys.Date(), "%d %B %Y"), ".</p>",
  "<script>", js, "</script></div>"
)

page_css <- paste0(
  "body{margin:0;font-family:", font, ";background:#fff;color:#222}",
  ".wrap{max-width:900px;margin:0 auto;padding:0 1.2em}",
  "header.site{border-bottom:3px solid ", accent, ";padding:1em 0 .8em;margin-bottom:1em}",
  "header.site a{color:", accent, ";text-decoration:none;font-size:.9em}",
  "header.site a:hover{text-decoration:underline}",
  "header.site h1{margin:.5em 0 .1em;font-size:1.8em}",
  "header.site p{margin:0;color:#555}",
  "footer.site{border-top:1px solid #ddd;margin-top:2.5em;padding:1em 0 2.5em;font-size:.9em;color:#555}",
  "footer.site a{color:", accent, "}"
)

page_header <- paste0(
  "<header class=\"site\"><div class=\"wrap\">",
  "<a href=\"", site_url, "\">&larr; Back to bjornblomberg.org</a>",
  "<h1>Bj&oslash;rn Blomberg</h1>",
  "<p>Publications &middot; Professor of infectious diseases, University of Bergen &middot; ",
  "Consultant, Haukeland University Hospital</p></div></header>"
)

page_footer <- paste0(
  "<footer class=\"site\"><div class=\"wrap\">",
  "<a href=\"", site_url, "\">bjornblomberg.org</a> &middot; ",
  "<a href=\"https://orcid.org/", orcid, "\">ORCID</a> &middot; ",
  "<a href=\"https://scholar.google.com/citations?user=G5_0QbwAAAAJ&amp;hl=en\">Google Scholar</a> &middot; ",
  "<a href=\"https://www.uib.no/finn-ansatte/bjorn.blomberg\">University of Bergen</a>",
  "</div></footer>"
)

full <- paste0(
  "<!doctype html><html lang=\"en\"><head><meta charset=\"utf-8\">",
  "<meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>Publications | Bj&oslash;rn Blomberg</title>",
  "<style>", page_css, "</style></head><body>",
  page_header, "<div class=\"wrap\">", body, "</div>", page_footer, "</body></html>"
)

dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
# Write as UTF-8 bytes, so that ø, æ and å survive on any computer (also Windows)
write_utf8 <- function(x, path) writeBin(charToRaw(enc2utf8(paste0(x, "\n"))), path)
# The embed file starts with a charset line so that a browser opening it directly also reads UTF-8
write_utf8(full, file.path(out_dir, "publications.html"))
write_utf8(paste0("<meta charset=\"utf-8\">\n", body), file.path(out_dir, "publications_embed.html"))
message("Wrote ", nrow(df), " publications to ", out_dir, "/")

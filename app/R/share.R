# Share: image cards (grades + projection, movement) and links that open the app on a pitcher

# Links

# Pitcher pages a link can open, slug = tab title
SHARE_TABS <- c("grades" = "Grades", "player-projections" = "Player Projections", "movement" = "Movement",
                "location" = "Location", "command-tunneling" = "Command & Tunneling", "rolling" = "Rolling")

# Query string for a selection, e.g. "?level=MLB&season=2026&pitcher=669373&tab=movement"
share_query <- function(s, tab = NULL) {
  slug <- names(SHARE_TABS)[match(tab, SHARE_TABS)]
  paste0(sprintf("?level=%s&season=%d&pitcher=%d", s$level, as.integer(s$season), as.integer(s$pitcher)),
         if (length(slug) == 1 && !is.na(slug)) paste0("&tab=", slug) else "")
}

# Read a share query; NULL unless it names a pitcher with a line that season and level
parse_share_query <- function(search, pitchers) {
  q <- shiny::parseQueryString(search %||% "")
  pitcher <- suppressWarnings(as.integer(q$pitcher)); season <- suppressWarnings(as.integer(q$season))
  level <- if (identical(q$level, "AAA")) "AAA" else "MLB"
  if (length(pitcher) != 1 || is.na(pitcher) || length(season) != 1 || is.na(season)) return(NULL)
  if (!any(pitchers$pitcher == pitcher & pitchers$season == season & pitchers$level == level)) return(NULL)
  list(level = level, season = season, pitcher = pitcher, tab = unname(SHARE_TABS[q$tab %||% ""]))
}

# Full link to the app for a selection, from the browser's own address
share_link <- function(client, s, tab = NULL) {
  port <- client$url_port %||% ""
  host <- paste0(client$url_hostname %||% "", if (nzchar(port) && !port %in% c("80", "443")) paste0(":", port) else "")
  paste0(client$url_protocol %||% "https:", "//", host, client$url_pathname %||% "/", share_query(s, tab))
}

# Open the app on the pitcher in the link, then keep the address bar in step with the selection
deeplinkServer <- function(input, session, sel, outputs, search = isolate(session$clientData$url_search)) {
  start <- parse_share_query(search, outputs$pitchers)
  if (!is.null(start)) {
    observeEvent(sel$state(), once = TRUE, {
      sel$select(start$level, start$season, start$pitcher)
      if (!is.na(start$tab %||% NA)) bslib::nav_select("main_nav", start$tab, session = session)
    })
  }
  observe({
    s <- sel$state()
    updateQueryString(share_query(s, input$main_nav), mode = "replace", session = session)
  })
}

# Card data

PITCH_NAMES <- c("4S" = "Four-Seam", "SNK" = "Sinker", "CUT" = "Cutter", "SL" = "Slider", "SW" = "Sweeper",
                 "CB" = "Curveball", "CS" = "Slow Curve", "SV" = "Slurve", "CH" = "Changeup", "SP" = "Splitter",
                 "FK" = "Forkball", "KN" = "Knuckleball")

CARD_W <- 1080; CARD_H <- 1350; CARD_RES <- 144  # 1 pt = 2 px
CARD_MAX_TYPES <- 8L
CARD_MIN_USAGE <- 0.02  # leave off pitches thrown a handful of times

# Everything a card shows for the selection
share_info <- function(outputs, s, rows) {
  p <- outputs$pitchers[outputs$pitchers$pitcher == s$pitcher & outputs$pitchers$level == s$level &
                          outputs$pitchers$season == s$season, ]
  if (nrow(p) == 0) return(NULL)
  p <- p[1, ]
  overall <- outputs$grades[outputs$grades$pitcher == s$pitcher & outputs$grades$level == s$level &
                              outputs$grades$season == s$season & outputs$grades$half == "full" &
                              outputs$grades$pitch_type == "ALL", ]
  side <- s$side %||% "All"
  tbl <- grades_table(outputs$grades, outputs$components, s$pitcher, s$level, s$season,
                      pitch_summary(rows, side), s$scale %||% "global", s$min_pitches %||% 0)
  types <- if (is.null(tbl)) NULL else tbl[tbl$pitch_type != "ALL", ]
  if (!is.null(types) && nrow(types)) {
    types$usage <- dplyr::coalesce(types$usage, types$n / sum(types$n))
    types <- utils::head(types[types$usage >= CARD_MIN_USAGE, ], CARD_MAX_TYPES)
  }
  proj <- pitcher_projection(outputs$projections, s$pitcher, s$season)
  h1 <- if (is.null(proj)) NULL else proj[proj$horizon == 1, ]
  list(p = p, level = s$level, season = s$season, side = side, overall = overall, types = types,
       proj = if (!is.null(h1) && nrow(h1)) h1[1, ] else NULL)
}

# Card file name like "tarik-skubal-2026-grades.png"
share_filename <- function(info, kind) {
  nm <- tolower(gsub("[^A-Za-z0-9]+", "-", iconv(info$p$name %||% "pitcher", to = "ASCII//TRANSLIT")))
  sprintf("%s-%d-%s.png", gsub("^-|-$", "", nm), as.integer(info$season), kind)
}

# MLB headshot as a raster, NULL if it can't be fetched; kept for the life of the process
HEADSHOTS <- new.env(parent = emptyenv())
fetch_headshot <- function(pitcher) {
  key <- as.character(pitcher)
  if (!is.null(HEADSHOTS[[key]])) return(HEADSHOTS[[key]])
  img <- tryCatch({
    resp <- httr2::request(sprintf(HEADSHOT_URL, as.integer(pitcher))) %>% httr2::req_timeout(5) %>% httr2::req_perform()
    x <- png::readPNG(httr2::resp_body_raw(resp))
    # Gray and gray + alpha PNGs to RGB(A)
    if (length(dim(x)) == 2) x <- array(x, c(dim(x), 1))
    if (dim(x)[3] <= 2) x <- array(c(rep(x[, , 1], 3), if (dim(x)[3] == 2) x[, , 2]), c(dim(x)[1:2], dim(x)[3] + 2))
    x
  }, error = function(e) NULL)
  if (!is.null(img)) HEADSHOTS[[key]] <- img
  img
}

# Drawing on a pixel canvas (y measured from the top)

grade_ink <- function(g) ifelse(!is.na(g) & (g < 40 | g >= 70), "#ffffff", INK)
grade_num <- function(g) ifelse(is.na(g), "–", as.character(round(clamp_grade(g))))
grade_fill_or_blank <- function(g) ifelse(is.na(g), LINE, grade_color(g))

canvas <- function() {
  ggplot2::ggplot() +
    ggplot2::coord_cartesian(xlim = c(0, CARD_W), ylim = c(0, CARD_H), expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(plot.background = ggplot2::element_rect(fill = "#ffffff", color = NA),
                   plot.margin = ggplot2::margin(0, 0, 0, 0))
}
box <- function(x0, y0, x1, y1, fill, color = NA) {
  ggplot2::annotate("rect", xmin = x0, xmax = x1, ymin = CARD_H - y1, ymax = CARD_H - y0, fill = fill, color = color)
}
txt <- function(x, y, label, size, color = INK, hjust = 0, bold = FALSE, vjust = 0.5) {
  ggplot2::annotate("text", x = x, y = CARD_H - y, label = label, size = size, size.unit = "pt", color = color,
                    hjust = hjust, vjust = vjust, fontface = if (bold) "bold" else "plain", family = "sans")
}
dot <- function(x, y, color, size = 7) {
  ggplot2::annotate("point", x = x, y = CARD_H - y, color = color, size = size)
}

# Dark band with headshot, name and season line
card_header <- function(info) {
  p <- info$p
  hand <- c(R = "RHP", L = "LHP")[p$throws] %||% ""
  ip <- if (is.na(p$ip_outs)) "–" else sprintf("%d.%d", p$ip_outs %/% 3, p$ip_outs %% 3)
  img <- fetch_headshot(p$pitcher)
  layers <- list(box(0, 0, CARD_W, 250, INK), box(0, 250, CARD_W, 262, FIELD))
  x_text <- 50
  if (!is.null(img)) {
    h <- 210; w <- h * ncol(img) / nrow(img)
    layers <- c(layers, list(ggplot2::annotation_raster(img, xmin = 45, xmax = 45 + w, ymin = CARD_H - 250, ymax = CARD_H - 250 + h)))
    x_text <- 45 + w + 30
  }
  name <- ifelse(is.na(p$name), paste("Pitcher", p$pitcher), p$name)
  c(layers, list(
    txt(x_text, 92, name, if (nchar(name) > 20) 27 else 32, "#ffffff", bold = TRUE),
    txt(x_text, 152, paste(c(p$team_abbrev, hand, sprintf("%s %d", LEVEL_LABELS[[info$level]], info$season)), collapse = "  ·  "),
        15, "#d6dde8"),
    txt(x_text, 196, sprintf("%s G (%s GS)  ·  %s IP  ·  %s pitches", fmt_num(p$g, 0), fmt_num(p$gs, 0), ip,
                             format(p$pitches, big.mark = ",")), 12, "#aab4c4")))
}

# Link and scale note along the bottom
card_footer <- function(link) {
  list(box(0, CARD_H - 64, CARD_W, CARD_H, PAPER),
       txt(50, CARD_H - 32, "Grades on the 20-80 scale, 50 = MLB average", 10.5, SLATE),
       if (!is.null(link)) txt(CARD_W - 50, CARD_H - 32, sub("^https?://", "", sub("\\?.*$", "", link)), 10.5, SLATE, hjust = 1))
}

# Colored grade box with the number centered
grade_box <- function(xc, yc, w, h, g, size) {
  list(box(xc - w / 2, yc - h / 2, xc + w / 2, yc + h / 2, grade_fill_or_blank(g)),
       txt(xc, yc, grade_num(g), size, grade_ink(g), hjust = 0.5, bold = TRUE))
}

# Section heading with a rule under it
section <- function(y, label) {
  list(txt(50, y, label, 15, INK, bold = TRUE), box(50, y + 22, CARD_W - 50, y + 24, LINE))
}

# Grades card

# Overall tiles, arsenal table, next-season projection
grades_card <- function(info, link = NULL) {
  g <- function(f) { r <- info$overall[info$overall$facet == f, ]; if (nrow(r)) r$grade_global[1] else NA_real_ }
  rng <- function(f) { r <- info$overall[info$overall$facet == f, ]
    if (nrow(r) && !is.na(r$grade_lo90[1])) sprintf("%d–%d", round(clamp_grade(r$grade_lo90[1])), round(clamp_grade(r$grade_hi90[1]))) else "" }
  L <- c(list(canvas()), card_header(info))
  # Overall tiles
  y0 <- 292; th <- 140; tw <- 300; xs <- c(50, 390, 730)
  for (i in 1:3) {
    f <- c("stuff", "location", "pitching")[i]; v <- g(f)
    L <- c(L, list(box(xs[i], y0, xs[i] + tw, y0 + th, grade_fill_or_blank(v)),
                   txt(xs[i] + tw / 2, y0 + 30, tools::toTitleCase(f), 13, grade_ink(v), hjust = 0.5, bold = TRUE),
                   txt(xs[i] + tw / 2, y0 + 78, grade_num(v), 38, grade_ink(v), hjust = 0.5, bold = TRUE),
                   txt(xs[i] + tw / 2, y0 + 120, rng(f), 10.5, grade_ink(v), hjust = 0.5)))
  }
  # Arsenal
  y <- y0 + th + 52
  L <- c(L, section(y, "Arsenal"))
  cols <- c(usage = 400, velo = 520, stuff = 680, location = 820, pitching = 960)
  y <- y + 56
  L <- c(L, list(txt(60, y, "Pitch", 11, SLATE, bold = TRUE), txt(cols[["usage"]], y, "Usage", 11, SLATE, hjust = 1, bold = TRUE),
                 txt(cols[["velo"]], y, "Velo", 11, SLATE, hjust = 1, bold = TRUE),
                 txt(cols[["stuff"]], y, "Stuff", 11, SLATE, hjust = 0.5, bold = TRUE),
                 txt(cols[["location"]], y, "Location", 11, SLATE, hjust = 0.5, bold = TRUE),
                 txt(cols[["pitching"]], y, "Pitching", 11, SLATE, hjust = 0.5, bold = TRUE)))
  types <- info$types
  row_h <- if (is.null(info$proj)) 64 else 54
  y <- y + 46
  if (is.null(types) || !nrow(types)) {
    L <- c(L, list(txt(60, y, "No pitch grades yet", 14, SLATE)))
    y <- y + row_h
  } else for (i in seq_len(nrow(types))) {
    r <- types[i, ]
    L <- c(L, list(dot(70, y, PITCH_COLORS[[r$pitch_type]]),
                   txt(92, y, PITCH_NAMES[[r$pitch_type]] %||% r$pitch_type, 15, INK, bold = TRUE),
                   txt(cols[["usage"]], y, fmt_pct(r$usage), 14, INK, hjust = 1),
                   txt(cols[["velo"]], y, fmt_num(r$velo), 14, INK, hjust = 1)),
           grade_box(cols[["stuff"]], y, 110, row_h - 12, r$stuff_value, 17),
           grade_box(cols[["location"]], y, 110, row_h - 12, r$location_value, 17),
           grade_box(cols[["pitching"]], y, 110, row_h - 12, r$pitching_value, 17))
    y <- y + row_h
  }
  # Projection
  h1 <- info$proj
  if (!is.null(h1)) {
    y <- y + 30
    L <- c(L, section(y, sprintf("%d projection%s", h1$target_season,
                                 if (identical(h1$basis, "MLB-equivalent")) " (MLB-equivalent)" else "")))
    y <- y + 44
    tiles <- list(list("True talent", grade_num(h1$tt_grade), sprintf("%d–%d", round(h1$tt_lo), round(h1$tt_hi)), h1$tt_grade),
                  list("ERA", sprintf("%.2f", h1$era), sprintf("%.2f–%.2f", h1$era_lo, h1$era_hi), NA),
                  list("FIP", sprintf("%.2f", h1$fip), sprintf("%.2f–%.2f", h1$fip_lo, h1$fip_hi), NA))
    if ("ip" %in% names(h1) && !is.na(h1$ip)) tiles <- c(tiles, list(list("Innings", sprintf("%.0f", h1$ip), sprintf("%.0f–%.0f", h1$ip_lo, h1$ip_hi), NA)))
    if ("war" %in% names(h1) && !is.na(h1$war)) tiles <- c(tiles, list(list("WAR", sprintf("%.1f", h1$war), sprintf("%.1f to %.1f", h1$war_lo, h1$war_hi), NA)))
    gap <- 16; tw <- (CARD_W - 100 - gap * (length(tiles) - 1)) / length(tiles); th <- 132
    for (i in seq_along(tiles)) {
      t <- tiles[[i]]; x0 <- 50 + (i - 1) * (tw + gap)
      fill <- if (is.na(t[[4]])) PAPER else grade_color(t[[4]])
      ink <- if (is.na(t[[4]])) INK else grade_ink(t[[4]])
      L <- c(L, list(box(x0, y, x0 + tw, y + th, fill, LINE),
                     txt(x0 + tw / 2, y + 26, t[[1]], 11, if (is.na(t[[4]])) SLATE else ink, hjust = 0.5, bold = TRUE),
                     txt(x0 + tw / 2, y + 70, t[[2]], 28, ink, hjust = 0.5, bold = TRUE),
                     txt(x0 + tw / 2, y + 110, t[[3]], 9.5, if (is.na(t[[4]])) SLATE else ink, hjust = 0.5)))
    }
  }
  L <- c(L, card_footer(link))
  Reduce(`+`, L)
}

# Movement card

# HB x IVB scatter from the pitcher's view with league ovals, season averages and arm angle
movement_gg <- function(d, movement_ref, level, season) {
  d <- to_pitcher_view(d)
  hand <- d$p_throws[1]
  arm <- mean(d$arm_angle, na.rm = TRUE)
  types <- intersect(PITCH_LABELS, unique(d$pitch_type))
  ref <- movement_ref[movement_ref$level == level & movement_ref$season == season, ]
  ref$mean_hb <- -ref$mean_hb; ref$rho <- -ref$rho
  dec <- pitcher_arm_decile(ref, hand, arm)
  ell <- dplyr::bind_rows(lapply(types, function(ty) {
    e <- ref[ref$p_throws == hand & ref$pitch_type == ty & ref$arm_decile %in% dec, ]
    if (nrow(e) == 1) dplyr::mutate(make_ellipse(e$mean_hb, e$mean_ivb, e$sd_hb, e$sd_ivb, e$rho), pitch_type = ty)
  }))
  avg <- d %>% dplyr::group_by(pitch_type) %>%
    dplyr::summarise(hb = mean(hb, na.rm = TRUE), ivb = mean(ivb, na.rm = TRUE), .groups = "drop")
  g <- ggplot2::ggplot() +
    ggplot2::geom_hline(yintercept = 0, color = LINE) + ggplot2::geom_vline(xintercept = 0, color = LINE)
  if (nrow(ell)) g <- g + ggplot2::geom_path(data = ell, ggplot2::aes(x, y, color = pitch_type, group = pitch_type),
                                             linetype = "dotted", linewidth = 0.6)
  if (!is.na(arm)) {
    side <- sign(mean(d$rel_x, na.rm = TRUE)); side <- ifelse(side == 0, 1, side)
    g <- g + ggplot2::annotate("segment", x = 0, y = 0, xend = side * 22 * cos(arm * pi / 180), yend = 22 * sin(arm * pi / 180),
                               color = "#2e8b57", linetype = "dashed", linewidth = 0.9) +
      ggplot2::annotate("text", x = side * 23 * cos(arm * pi / 180), y = 23 * sin(arm * pi / 180) + 1.5,
                        label = sprintf("arm %.0f°", arm), color = "#2e8b57", size = 10, size.unit = "pt",
                        hjust = if (side > 0) 0 else 1)
  }
  g + ggplot2::geom_point(data = d, ggplot2::aes(hb, ivb, color = pitch_type), alpha = 0.45, size = 1.6) +
    ggplot2::geom_point(data = avg, ggplot2::aes(hb, ivb, fill = pitch_type), shape = 21, size = 6.5, color = INK, stroke = 1.1) +
    ggplot2::scale_color_manual(values = PITCH_COLORS, guide = "none") +
    ggplot2::scale_fill_manual(values = PITCH_COLORS, guide = "none") +
    ggplot2::scale_x_continuous(breaks = seq(-20, 20, 10)) + ggplot2::scale_y_continuous(breaks = seq(-20, 20, 10)) +
    ggplot2::coord_fixed(xlim = c(-28, 28), ylim = c(-28, 28), expand = FALSE, clip = "off") +
    ggplot2::labs(x = "Horizontal break (in, pitcher's view)", y = "Induced vertical break (in)") +
    theme_pv() + ggplot2::theme(axis.title = ggplot2::element_text(size = 11), axis.text = ggplot2::element_text(size = 10))
}

PLOT_TOP <- 280; PLOT_BOTTOM <- 990

# Header, legend and footer around a plot drawn into the middle
movement_frame <- function(info, d, link = NULL) {
  L <- c(list(canvas()), card_header(info))
  L <- c(L, list(txt(CARD_W - 50, PLOT_TOP + 14, if (info$side %in% c("L", "R")) sprintf("vs %sHB only", info$side) else "",
                     10, SLATE, hjust = 1)))
  d <- to_pitcher_view(d)
  m <- d %>% dplyr::group_by(pitch_type) %>%
    dplyr::summarise(n = dplyr::n(), velo = mean(velo, na.rm = TRUE), ivb = mean(ivb, na.rm = TRUE),
                     hb = mean(hb, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(usage = n / sum(n)) %>% dplyr::arrange(dplyr::desc(usage)) %>% utils::head(CARD_MAX_TYPES)
  types <- info$types
  stuff <- if (is.null(types)) rep(NA_real_, nrow(m)) else types$stuff_value[match(m$pitch_type, types$pitch_type)]
  ncol <- if (nrow(m) > 4) 2 else 1
  col_w <- (CARD_W - 100) / ncol
  row_h <- if (ceiling(nrow(m) / ncol) > 3) 64 else 78
  y_top <- PLOT_BOTTOM + 30
  L <- c(L, list(box(50, y_top - 12, CARD_W - 50, y_top - 10, LINE)))
  for (i in seq_len(nrow(m))) {
    r <- m[i, ]; ci <- (i - 1) %/% ceiling(nrow(m) / ncol); ri <- (i - 1) %% ceiling(nrow(m) / ncol)
    x0 <- 50 + ci * col_w; y <- y_top + row_h / 2 + ri * row_h
    L <- c(L, list(dot(x0 + 14, y - 10, PITCH_COLORS[[r$pitch_type]], 6),
                   txt(x0 + 34, y - 10, PITCH_NAMES[[r$pitch_type]] %||% r$pitch_type, 14, INK, bold = TRUE),
                   txt(x0 + 34, y + 16, sprintf("%s  ·  %s mph", fmt_pct(r$usage), fmt_num(r$velo)), 11, SLATE)),
           grade_box(x0 + col_w - 60, y, 84, row_h - 18, stuff[i], 15))
  }
  L <- c(L, list(txt(CARD_W - 50 - 60, y_top - 26 + 0, "Stuff", 9.5, SLATE, hjust = 0.5, bold = TRUE)),
         if (ncol == 2) list(txt(50 + col_w - 60, y_top - 26, "Stuff", 9.5, SLATE, hjust = 0.5, bold = TRUE)),
         card_footer(link))
  Reduce(`+`, L)
}

# Render

# Write a card PNG; kind is "grades" or "movement". Returns the file path, NULL if there's nothing to draw
render_share_card <- function(file, kind, info, rows = NULL, movement_ref = NULL, link = NULL) {
  if (is.null(info)) return(NULL)
  d <- if (kind == "movement") side_filter(rows, info$side) else NULL
  if (!is.null(d) && nrow(d)) {
    share <- table(d$pitch_type) / nrow(d)
    d <- d[d$pitch_type %in% names(share)[share >= CARD_MIN_USAGE], ]
  }
  if (kind == "movement" && (is.null(d) || nrow(d) == 0)) return(NULL)
  ragg::agg_png(file, width = CARD_W, height = CARD_H, res = CARD_RES, background = "#ffffff")
  dev <- grDevices::dev.cur()
  on.exit(grDevices::dev.off(dev), add = TRUE)
  if (kind == "grades") {
    print(grades_card(info, link))
  } else {
    print(movement_frame(info, d, link))
    grid::pushViewport(grid::viewport(x = 0.5, y = 1 - (PLOT_TOP + PLOT_BOTTOM) / 2 / CARD_H,
                                      width = 1 - 60 / CARD_W, height = (PLOT_BOTTOM - PLOT_TOP - 30) / CARD_H))
    print(movement_gg(d, movement_ref, info$level, info$season), newpage = FALSE)
    grid::popViewport()
  }
  file
}

# Share button and dialog

SHARE_JS <- "
window.pvShare = async function() {
  const img = document.getElementById('pv-share-img'); if (!img) return;
  const name = img.dataset.filename, link = document.getElementById('pv-share-link').value;
  try {
    const blob = await (await fetch(img.src)).blob();
    const file = new File([blob], name, {type: 'image/png'});
    if (navigator.canShare && navigator.canShare({files: [file]})) { await navigator.share({files: [file], text: link}); return; }
  } catch (e) { if (e.name === 'AbortError') return; }
  pvDownload();
};
window.pvDownload = function() {
  const img = document.getElementById('pv-share-img'); if (!img) return;
  const a = document.createElement('a'); a.href = img.src; a.download = img.dataset.filename;
  document.body.appendChild(a); a.click(); a.remove();
};
window.pvCopyLink = function(btn) {
  const el = document.getElementById('pv-share-link');
  const done = function() { btn.textContent = 'Copied'; setTimeout(function() { btn.textContent = 'Copy link'; }, 1500); };
  if (navigator.clipboard) navigator.clipboard.writeText(el.value).then(done, function() { el.select(); });
  else el.select();
};
"

# Navbar button
shareButtonUI <- function(id) {
  ns <- NS(id)
  tagList(tags$script(HTML(SHARE_JS)),
          actionButton(ns("open"), "Share", icon = icon("share-from-square"), class = "btn-sm pv-share-btn"))
}

# Dialog with the card preview, share / download / copy link
shareServer <- function(id, outputs, sel, display, nav) {
  moduleServer(id, function(input, output, session) {
    observeEvent(input$open, {
      kind <- if (identical(nav(), "Movement")) "movement" else "grades"
      showModal(modalDialog(
        title = "Share", size = "l", easyClose = TRUE,
        radioButtons(session$ns("kind"), NULL, c("Grades + projection" = "grades", "Movement" = "movement"),
                     selected = kind, inline = TRUE),
        div(class = "pv-share-preview", uiOutput(session$ns("preview"))),
        tags$label(class = "pv-note", `for` = "pv-share-link", "Link to this pitcher"),
        uiOutput(session$ns("link_box")),
        footer = tagList(
          tags$button(type = "button", class = "btn btn-primary", onclick = "pvShare()", icon("share-from-square"), "Share image"),
          tags$button(type = "button", class = "btn btn-outline-secondary", onclick = "pvDownload()", icon("download"), "Download"),
          tags$button(type = "button", class = "btn btn-outline-secondary", onclick = "pvCopyLink(this)", "Copy link"),
          modalButton("Close"))))
    })
    tab <- reactive(if (identical(input$kind, "movement")) "Movement" else "Grades")
    link <- reactive(share_link(session$clientData, sel$state(), tab()))
    output$link_box <- renderUI(tags$input(id = "pv-share-link", type = "text", class = "form-control form-control-sm",
                                           readonly = NA, value = link(), onclick = "this.select()"))
    output$preview <- renderUI({
      req(input$kind)
      s <- sel$state()
      rows <- display$rows()
      info <- share_info(outputs, s, rows)
      if (is.null(info)) return(div(class = "alert alert-info", "Nothing to share for this pitcher yet."))
      f <- tempfile(fileext = ".png"); on.exit(unlink(f), add = TRUE)
      ok <- shiny::withProgress(message = "Drawing card",
                                render_share_card(f, input$kind, info, rows, outputs$movement_ref, link()))
      if (is.null(ok)) return(div(class = "alert alert-warning",
                                  if (input$kind == "movement") UNAVAILABLE else "Nothing to share for this pitcher yet."))
      tags$img(id = "pv-share-img", src = base64enc::dataURI(file = f, mime = "image/png"),
               `data-filename` = share_filename(info, input$kind), alt = "Share card")
    })
  })
}

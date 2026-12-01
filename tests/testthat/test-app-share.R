fx <- function() { local_app_fixture(.frame = parent.frame()); load_outputs(app_config()) }
state <- function(pitcher, side = "All") list(level = "MLB", season = 2026L, pitcher = pitcher, side = side, scale = "global", min_pitches = 0)

test_that("share query round-trips and rejects pitchers without that season", {
  o <- fx()
  q <- share_query(state(101L), "Movement")
  expect_equal(q, "?level=MLB&season=2026&pitcher=101&tab=movement")
  p <- parse_share_query(q, o$pitchers)
  expect_equal(p[c("level", "season", "pitcher", "tab")], list(level = "MLB", season = 2026L, pitcher = 101L, tab = "Movement"))
  expect_true(is.na(parse_share_query("?level=MLB&season=2026&pitcher=101&tab=nope", o$pitchers)$tab))
  expect_null(parse_share_query("?level=MLB&season=2019&pitcher=101", o$pitchers))
  expect_null(parse_share_query("?pitcher=abc", o$pitchers))
  expect_null(parse_share_query("", o$pitchers))
  expect_equal(share_query(state(101L), "Leaderboard"), "?level=MLB&season=2026&pitcher=101")  # not a pitcher page
})

test_that("share link uses the browser's address", {
  client <- list(url_protocol = "https:", url_hostname = "example.org", url_port = "", url_pathname = "/app/")
  expect_equal(share_link(client, state(101L), "Grades"), "https://example.org/app/?level=MLB&season=2026&pitcher=101&tab=grades")
  client$url_port <- "4321"; client$url_protocol <- "http:"
  expect_match(share_link(client, state(101L)), "^http://example.org:4321/app/\\?")
})

test_that("grades and movement cards render as 1080x1350 PNGs", {
  o <- fx()
  d <- fixture_display()
  for (id in c(101L, 102L, 103L)) {
    rows <- d[d$pitcher == id, ]
    info <- share_info(o, state(id), rows)
    expect_equal(nrow(info$types), length(unique(rows$pitch_type)))
    for (kind in c("grades", "movement")) {
      f <- withr::local_tempfile(fileext = ".png")
      expect_equal(render_share_card(f, kind, info, rows, o$movement_ref, "https://example.org/?pitcher=1"), f)
      expect_equal(dim(png::readPNG(f))[1:2], c(1350L, 1080L))
    }
  }
  expect_equal(share_filename(share_info(o, state(101L), NULL), "grades"), "ace-one-2026-grades.png")
})

test_that("movement card needs pitch data; grades card works without it", {
  o <- fx()
  info <- share_info(o, state(101L), NULL)
  expect_null(render_share_card(withr::local_tempfile(fileext = ".png"), "movement", info, NULL, o$movement_ref))
  expect_false(is.null(render_share_card(withr::local_tempfile(fileext = ".png"), "grades", info)))
  expect_null(share_info(o, state(999L), NULL))
})

test_that("share dialog draws the card and the link", {
  o <- fx()
  d <- fixture_display()
  sel <- list(state = shiny::reactive(state(101L)))
  display <- list(rows = shiny::reactive(d[d$pitcher == 101, ]))
  shiny::testServer(shareServer, args = list(outputs = o, sel = sel, display = display, nav = shiny::reactive("Movement")), {
    session$setInputs(kind = "movement")
    expect_match(output$preview$html, "data:image/png;base64")
    expect_match(output$preview$html, "ace-one-2026-movement.png")
    expect_match(output$link_box$html, "pitcher=101")
    expect_match(output$link_box$html, "tab=movement")
  })
})

test_that("a share link selects its pitcher once, then the URL follows the selection", {
  o <- fx()
  calls <- list()
  cur <- shiny::reactiveVal(state(101L))
  sel <- list(state = cur, select = function(level, season, pitcher) calls[[length(calls) + 1]] <<- list(level, season, pitcher))
  shiny::testServer(function(input, output, session) {
    deeplinkServer(input, session, sel, o, search = "?level=MLB&season=2026&pitcher=103&tab=movement")
  }, {
    session$flushReact()
    expect_equal(calls, list(list("MLB", 2026L, 103L)))
    cur(state(103L)); session$flushReact()
    expect_length(calls, 1)  # only on the first selection
  })
})

# Pitching app: public and read-only, the editor unlocks with the admin password
library(shiny)
library(bslib)

cfg <- app_config()
outputs <- load_outputs(cfg)
cache <- bucket_cache(max = 12L)  # shared by every session

# Navbar with one tab per page module
ui <- page_navbar(
  title = "Pitch grades",
  id = "main_nav",
  theme = app_theme(),
  window_title = "Pitch grades",
  fillable = FALSE,
  sidebar = sidebar(width = 300, sidebarUI("sel")),
  nav_panel("Grades", gradesUI("grades")),
  nav_panel("Player Projections", projectionUI("projection")),
  nav_panel("Movement", movementUI("movement")),
  nav_panel("Location", locationUI("location")),
  nav_panel("Leaderboard", leaderboardUI("leaderboard")),
  nav_panel("League Projections", projectionsUI("projections")),
  nav_panel("Stuff Map", stuffmapUI("stuffmap")),
  nav_panel("Command & Tunneling", commandUI("command")),
  nav_panel("Rolling", rollingUI("rolling")),
  nav_panel("Pitch-Type Editor", editorUI("editor")),
  nav_panel("Scorecard", scorecardUI("scorecard")),
  nav_spacer(),
  nav_item(shareButtonUI("share"))
)

# Wire the shared sidebar selection into every page
server <- function(input, output, session) {
  sel <- sidebarServer("sel", outputs)
  display <- displayServer(cfg, sel, cache)
  gradesServer("grades", outputs, sel, display)
  projectionServer("projection", outputs, sel)
  movementServer("movement", outputs, sel, display, cfg, cache)
  locationServer("location", sel, display)
  leaderboardServer("leaderboard", outputs, sel, session)
  projectionsServer("projections", outputs, sel, session)
  stuffmapServer("stuffmap", outputs, sel)
  commandServer("command", outputs, sel)
  rollingServer("rolling", outputs, sel, display)
  editorServer("editor", cfg, sel, display, outputs)
  scorecardServer("scorecard", outputs)
  shareServer("share", outputs, sel, display, reactive(input$main_nav))
  deeplinkServer(input, session, sel, outputs)
}

shinyApp(ui, server)

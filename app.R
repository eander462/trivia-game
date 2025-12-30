library(shiny)
library(readxl)
library(here)

# Shared state file
STATE_FILE <- "game_state.rds"

# Initialize state file if doesn't exist
if (!file.exists(STATE_FILE)) {
  saveRDS(
    list(
      data = NULL,
      current_q = 0,
      show_answer = FALSE,
      round_name = "",
      selected_round = NULL,
      banner_path = NULL,
      reveal_answers = FALSE,
      players = list(),
      answers = list()
    ),
    STATE_FILE
  )
}

ui <- fluidPage(
  tags$head(
    tags$style(HTML(
      "
      .banner-container {
        width: 100%;
        text-align: center;
        margin-bottom: 20px;
      }
      .banner-img {
        max-width: 100%;
        height: auto;
      }
      .player-answer-box {
        border: 2px solid #ddd;
        padding: 10px;
        margin: 10px 0;
        border-radius: 5px;
      }
      .answer-hidden {
        filter: blur(8px);
        user-select: none;
      }
    "
    ))
  ),

  uiOutput("banner"),
  titlePanel("Trivia Game"),
  uiOutput("main_ui")
)

server <- function(input, output, session) {
  # Read state from file
  read_state <- function() {
    if (file.exists(STATE_FILE)) {
      readRDS(STATE_FILE)
    } else {
      list(
        data = NULL,
        current_q = 0,
        show_answer = FALSE,
        round_name = "",
        selected_round = NULL,
        banner_path = NULL,
        reveal_answers = FALSE,
        players = list(),
        answers = list()
      )
    }
  }

  # Write state to file
  write_state <- function(state) {
    saveRDS(state, STATE_FILE)
  }

  # Update game state helper
  update_state <- function(updates) {
    state <- read_state()
    state <- modifyList(state, updates)
    write_state(state)
    state
  }

  # Reactive poll to check for state changes every 500ms
  game_state <- reactivePoll(
    500,
    session,
    checkFunc = function() {
      if (file.exists(STATE_FILE)) {
        file.info(STATE_FILE)$mtime
      } else {
        Sys.time()
      }
    },
    valueFunc = function() {
      read_state()
    }
  )

  # Track user role
  user_role <- reactiveVal("")
  player_registered <- reactiveVal(FALSE)

  # Track which answers have been marked to prevent duplicates
  marked_answers <- reactiveVal(list())

  # Main UI rendering
  output$main_ui <- renderUI({
    if (user_role() == "") {
      # Role selection
      div(
        selectInput("role", "I am:", choices = c("", "Host", "Player")),
        actionButton("select_role", "Continue")
      )
    } else if (user_role() == "Player" && !player_registered()) {
      # Player name entry
      div(
        textInput("player_name", "Enter Your Name:"),
        actionButton("register_player", "Join Game")
      )
    } else if (user_role() == "Host") {
      # Host interface
      sidebarLayout(
        sidebarPanel(
          fileInput(
            "banner_file",
            "Upload Banner Image",
            accept = c(".png", ".jpg", ".jpeg")
          ),
          fileInput("file", "Upload Excel File", accept = c(".xlsx", ".xls")),
          uiOutput("round_selector"),
          actionButton("start_round", "Start/Reset Round"),
          hr(),
          actionButton("prev_q", "Previous Question", class = "btn-secondary"),
          actionButton("next_q", "Next Question", class = "btn-primary"),
          actionButton("show_ans", "Show Answer", class = "btn-info"),
          hr(),
          actionButton(
            "reveal_player_ans",
            "Reveal Player Answers",
            class = "btn-warning"
          )
        ),

        mainPanel(
          h3(textOutput("round_display_host")),
          uiOutput("scoreboard_host"),
          hr(),
          h2(textOutput("question_num_host")),
          h3(textOutput("question_host")),
          uiOutput("image_display_host"),
          h3(textOutput("answer_host"), style = "color: green;"),
          hr(),
          h4("Player Answers:"),
          uiOutput("player_answers_host")
        )
      )
    } else if (user_role() == "Player" && player_registered()) {
      # Player interface
      div(
        style = "max-width: 600px; margin: auto;",
        h3(textOutput("round_display_player")),
        h4(textOutput("player_score")),
        hr(),
        h2(textOutput("question_num_player")),
        h3(textOutput("question_player")),
        uiOutput("image_display_player"),
        hr(),
        textInput("player_answer", "Your Answer:", width = "100%"),
        actionButton(
          "submit_answer",
          "Submit Answer",
          class = "btn-primary",
          style = "width: 100%;"
        ),
        hr(),
        h4("Your submitted answer:"),
        textOutput("submitted_answer")
      )
    }
  })

  # Set role
  observeEvent(input$select_role, {
    req(input$role != "")
    user_role(input$role)
  })

  # Register player
  observeEvent(input$register_player, {
    req(input$player_name != "")
    state <- game_state()
    player_id <- session$token

    state$players[[player_id]] <- list(
      name = input$player_name,
      score = 0
    )
    write_state(state)
    player_registered(TRUE)
  })

  # Banner upload (host only)
  observeEvent(input$banner_file, {
    req(user_role() == "Host")
    update_state(list(banner_path = input$banner_file$datapath))
  })

  output$banner <- renderUI({
    state <- game_state()
    req(state$banner_path)
    div(
      class = "banner-container",
      tags$img(
        src = base64enc::dataURI(file = state$banner_path),
        class = "banner-img"
      )
    )
  })

  # Load questions (host only)
  observeEvent(input$file, {
    req(user_role() == "Host")
    data <- read_excel(input$file$datapath)

    # Ensure required columns exist
    if (!"image_path" %in% names(data)) {
      data$image_path <- NA
    }
    if (!"round" %in% names(data)) {
      data$round <- "Round 1"
    }

    update_state(list(
      data = data,
      current_q = 0,
      show_answer = FALSE,
      selected_round = NULL,
      round_name = ""
    ))
  })

  # Round selector
  output$round_selector <- renderUI({
    state <- game_state()
    req(state$data)

    rounds <- unique(state$data$round)
    selectInput("selected_round", "Select Round:", choices = rounds)
  })

  # Start/reset round (host only)
  observeEvent(input$start_round, {
    req(user_role() == "Host", input$selected_round)

    update_state(list(
      current_q = 0,
      show_answer = FALSE,
      round_name = input$selected_round,
      selected_round = input$selected_round,
      reveal_answers = FALSE
    ))
  })

  # Get current round data
  current_round_data <- reactive({
    state <- game_state()
    req(state$data, state$selected_round)
    state$data[state$data$round == state$selected_round, ]
  })

  # Previous question (host only)
  observeEvent(input$prev_q, {
    req(user_role() == "Host")
    state <- game_state()

    if (state$current_q > 1) {
      update_state(list(
        current_q = state$current_q - 1,
        show_answer = FALSE,
        reveal_answers = FALSE
      ))
    }
  })

  # Next question (host only)
  observeEvent(input$next_q, {
    req(user_role() == "Host")
    state <- game_state()
    round_data <- current_round_data()
    req(round_data)

    if (state$current_q < nrow(round_data)) {
      update_state(list(
        current_q = state$current_q + 1,
        show_answer = FALSE,
        reveal_answers = FALSE
      ))
    }
  })

  # Show answer (host only)
  observeEvent(input$show_ans, {
    req(user_role() == "Host")
    update_state(list(show_answer = TRUE))
  })

  # Reveal player answers (host only)
  observeEvent(input$reveal_player_ans, {
    req(user_role() == "Host")
    update_state(list(reveal_answers = TRUE))

    # Clear marked answers when revealing new question
    marked_answers(list())
  })

  # Submit answer (player only)
  observeEvent(input$submit_answer, {
    req(user_role() == "Player", input$player_answer != "")
    state <- game_state()
    player_id <- session$token
    q_num <- state$current_q

    if (q_num > 0) {
      # Use round+question as key
      key <- paste(state$round_name, q_num, sep = "_")
      state$answers[[key]][[player_id]] <- list(
        name = state$players[[player_id]]$name,
        answer = input$player_answer,
        correct = NULL
      )
      write_state(state)
      updateTextInput(session, "player_answer", value = "")
    }
  })

  # Mark answer correct/incorrect
  observeEvent(game_state(), {
    req(user_role() == "Host")
    state <- game_state()
    key <- paste(state$round_name, state$current_q, sep = "_")

    if (state$current_q > 0 && !is.null(state$answers[[key]])) {
      lapply(names(state$answers[[key]]), function(pid) {
        observeEvent(
          input[[paste0("correct_", pid)]],
          {
            marked <- marked_answers()
            mark_key <- paste(key, pid, "correct", sep = "_")

            if (!mark_key %in% marked) {
              state <- game_state()
              state$answers[[key]][[pid]]$correct <- TRUE
              state$players[[pid]]$score <- state$players[[pid]]$score + 1
              write_state(state)

              marked_answers(c(marked, mark_key))
            }
          },
          ignoreInit = TRUE,
          once = TRUE
        )

        observeEvent(
          input[[paste0("incorrect_", pid)]],
          {
            marked <- marked_answers()
            mark_key <- paste(key, pid, "incorrect", sep = "_")

            if (!mark_key %in% marked) {
              state <- game_state()
              state$answers[[key]][[pid]]$correct <- FALSE
              write_state(state)

              marked_answers(c(marked, mark_key))
            }
          },
          ignoreInit = TRUE,
          once = TRUE
        )
      })
    }
  })

  # HOST OUTPUTS
  output$round_display_host <- renderText({
    game_state()$round_name
  })

  output$scoreboard_host <- renderUI({
    state <- game_state()
    req(length(state$players) > 0)

    fluidRow(
      lapply(state$players, function(p) {
        column(
          12 / min(length(state$players), 4),
          h4(p$name),
          h2(p$score, style = "color: blue;")
        )
      })
    )
  })

  output$question_num_host <- renderText({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data)
    if (state$current_q > 0) {
      paste("Question", state$current_q, "of", nrow(round_data))
    }
  })

  output$question_host <- renderText({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data)
    if (state$current_q > 0) {
      round_data$questions[state$current_q]
    }
  })

  output$answer_host <- renderText({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data)
    if (state$current_q > 0 && state$show_answer) {
      paste("Answer:", round_data$answers[state$current_q])
    }
  })

  output$image_display_host <- renderUI({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data, state$current_q > 0)

    img_path <- round_data$image_path[state$current_q]

    if (!is.na(img_path) && img_path != "") {
      full_path <- here(img_path)
      if (file.exists(full_path)) {
        tags$img(src = base64enc::dataURI(file = full_path), width = "400px")
      }
    }
  })

  output$player_answers_host <- renderUI({
    state <- game_state()
    key <- paste(state$round_name, state$current_q, sep = "_")
    req(state$current_q > 0)

    answers <- state$answers[[key]]
    if (length(answers) == 0) {
      return(p("No answers submitted yet"))
    }

    lapply(names(answers), function(pid) {
      ans <- answers[[pid]]
      answer_class <- if (!state$reveal_answers) "answer-hidden" else ""

      div(
        class = "player-answer-box",
        h5(ans$name),
        p(class = answer_class, ans$answer),
        if (state$reveal_answers && is.null(ans$correct)) {
          div(
            actionButton(
              paste0("correct_", pid),
              "Correct",
              class = "btn-success"
            ),
            actionButton(
              paste0("incorrect_", pid),
              "Incorrect",
              class = "btn-danger"
            )
          )
        } else if (!is.null(ans$correct)) {
          p(
            if (ans$correct) "✓ Correct" else "✗ Incorrect",
            style = if (ans$correct) "color: green; font-weight: bold;" else
              "color: red; font-weight: bold;"
          )
        }
      )
    })
  })

  # PLAYER OUTPUTS
  output$round_display_player <- renderText({
    game_state()$round_name
  })

  output$player_score <- renderText({
    state <- game_state()
    player_id <- session$token
    if (player_id %in% names(state$players)) {
      paste("Your Score:", state$players[[player_id]]$score)
    }
  })

  output$question_num_player <- renderText({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data)
    if (state$current_q > 0) {
      paste("Question", state$current_q, "of", nrow(round_data))
    }
  })

  output$question_player <- renderText({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data)
    if (state$current_q > 0) {
      round_data$questions[state$current_q]
    }
  })

  output$image_display_player <- renderUI({
    round_data <- current_round_data()
    state <- game_state()
    req(round_data, state$current_q > 0)

    img_path <- round_data$image_path[state$current_q]

    if (!is.na(img_path) && img_path != "") {
      full_path <- here(img_path)
      if (file.exists(full_path)) {
        tags$img(src = base64enc::dataURI(file = full_path), width = "100%")
      }
    }
  })

  output$submitted_answer <- renderText({
    state <- game_state()
    player_id <- session$token
    key <- paste(state$round_name, state$current_q, sep = "_")

    if (!is.null(state$answers[[key]][[player_id]])) {
      ans <- state$answers[[key]][[player_id]]
      result <- if (!is.null(ans$correct)) {
        if (ans$correct) " - ✓ Correct!" else " - ✗ Incorrect"
      } else ""
      paste0(ans$answer, result)
    }
  })
}

shinyApp(ui, server)

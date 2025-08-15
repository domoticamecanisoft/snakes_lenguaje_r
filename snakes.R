############################################################
##  S N A K E   en   R   
##  - Puntaje y High Score persistente en la sesión
##  - Reinicio tras colisión (Game Over -> ¿Jugar de nuevo?)
##  - Pausa con P
##  - autor Juan Carlos Constantine Daza.
############################################################
library(tcltk)

#### Parámetros #######################################
cell_px   <- 20L
init_rows <- 20L
init_cols <- 20L
speed     <- 0.10              # segundos entre pasos
high_score <- 0L               # mejor puntaje global en la sesión

#### Igualdad por valor (ignora integer/double) ############
same_cell <- function(a, b) all(a == b)

#### Ventana + menú de inicio ##############################
win <- tktoplevel()
tkwm.title(win, "Snake en R")

start_frame <- tkframe(win, bg = "black")
tkpack(start_frame, fill = "both", expand = TRUE)

tklabel(start_frame, text = "S  N  A  K  E",
        font = "Helvetica 26 bold", fg = "limegreen", bg = "black") |>
  tkpack(pady = 25)
tklabel(start_frame,
        text = "Flechas para mover\nP para pausar/continuar\nEsc para salir",
        font = "Helvetica 12", fg = "white", bg = "black") |>
  tkpack(pady = 5)

tkbutton(start_frame, text = "Comenzar",
         font = "Helvetica 14", width = 12,
         command = function() {
           tkpack.forget(start_frame)
           start_game()
         }) |> tkpack(pady = 15)

tkbutton(start_frame, text = "Salir",
         font = "Helvetica 12",
         command = function() tkdestroy(win)) |> tkpack(pady = 5)

####------------- LÓGICA DEL JUEGO -------------------------#
start_game <- function() {
  ## Dimensiones dinámicas del tablero
  n_rows <<- init_rows
  n_cols <<- init_cols

  ## Canvas
  canvas <- tkcanvas(win,
                     width  = n_cols * cell_px,
                     height = n_rows * cell_px,
                     bg     = "black")
  tkpack(canvas, fill = "both", expand = TRUE)
  tkfocus(canvas)

  ## Dirección y controles
  dirs <- list(Up = c(-1L,  0L), Down = c(1L,  0L),
               Left = c(0L, -1L), Right = c(0L, 1L))
  current_dir <- dirs$Right
  paused <- FALSE

  tkbind(canvas, "<Up>",
         function() if (!same_cell(current_dir, dirs$Down))  current_dir <<- dirs$Up)
  tkbind(canvas, "<Down>",
         function() if (!same_cell(current_dir, dirs$Up))    current_dir <<- dirs$Down)
  tkbind(canvas, "<Left>",
         function() if (!same_cell(current_dir, dirs$Right)) current_dir <<- dirs$Left)
  tkbind(canvas, "<Right>",
         function() if (!same_cell(current_dir, dirs$Left))  current_dir <<- dirs$Right)
  tkbind(canvas, "<KeyPress-p>",
         function() {
           paused <<- !paused
           if (paused) show_pause() else tkdelete(canvas, "pause")
         })
  tkbind(canvas, "<Escape>", function() {
    tkdestroy(canvas)
    tkdestroy(win)
  })

  ## Redimensionamiento de ventana
  tkbind(canvas, "<Configure>", function() {
    new_w <- as.numeric(tkwinfo("width",  canvas))
    new_h <- as.numeric(tkwinfo("height", canvas))
    new_cols <- max(5L, floor(new_w / cell_px))
    new_rows <- max(5L, floor(new_h / cell_px))
    if (new_cols != n_cols || new_rows != n_rows) {
      n_cols <<- new_cols
      n_rows <<- new_rows
      ## Reubicar comida si quedara fuera
      if (food[1] > n_rows || food[2] > n_cols)
        food <<- place_food()
    }
  })

  ## Estado inicial
  center <- c(as.integer(floor(n_rows/2)), as.integer(floor(n_cols/2)))
  snake  <- list(center + c(0L, -1L),
                 center,
                 center + c(0L,  1L))
  score  <- 0L

  place_food <- function() {
    repeat {
      f <- c(sample.int(n_rows, 1L), sample.int(n_cols, 1L))
      if (!any(vapply(snake, same_cell, logical(1), b = f))) return(f)
    }
  }
  food <- place_food()

  ## Dibujo
  draw_scene <- function() {
    tkdelete(canvas, "all")
    # cuerpo + cabeza
    for (i in seq_along(snake)) {
      s <- snake[[i]]
      col <- if (i == length(snake)) "limegreen" else "green3"
      tkcreate(canvas, "rectangle",
               (s[2]-1) * cell_px, (s[1]-1) * cell_px,
               s[2] * cell_px,     s[1] * cell_px,
               fill = col, outline = "")
    }
    # comida
    tkcreate(canvas, "oval",
             (food[2]-1) * cell_px + 2, (food[1]-1) * cell_px + 2,
             food[2] * cell_px - 2,     food[1] * cell_px - 2,
             fill = "red", outline = "")
    # HUD: score & high score
    tkcreate(canvas, "text",
             5, 12,
             anchor = "nw",
             fill   = "white",
             font   = "Helvetica 10",
             text   = sprintf("Score: %d   Best: %d", score, high_score),
             tag    = "hud")
  }

  show_pause <- function() {
    tkcreate(canvas, "text",
             n_cols * cell_px / 2, n_rows * cell_px / 2,
             text = "PAUSA", fill = "white",
             font = "Helvetica 24 bold",
             tag  = "pause")
  }

  ## Bucle principal
  game_over <- FALSE
  while (!game_over) {
    if (paused) { tcl("update"); Sys.sleep(0.05); next }

    head <- snake[[length(snake)]]
    new_head <- as.integer(head + current_dir)

    ## colisión con muros
    if (new_head[1] < 1L || new_head[1] > n_rows ||
        new_head[2] < 1L || new_head[2] > n_cols) {
      game_over <- TRUE; break
    }
    ## colisión consigo mismo
    if (any(vapply(snake, same_cell, logical(1), b = new_head))) {
      game_over <- TRUE; break
    }

    ## avanza
    snake[[length(snake) + 1L]] <- new_head

    ## comer
    if (same_cell(new_head, food)) {
      score <- score + 1L
      food  <- place_food()
    } else {
      snake <- snake[-1L]
    }

    draw_scene()
    tcl("update")
    Sys.sleep(speed)
  }

  ## Fin de partida
  if (score > high_score) high_score <<- score

  msg <- sprintf(
    "¡Fin del juego!\nPuntuación: %d\nMejor puntuación: %d\n\n¿Jugar de nuevo?",
    score, high_score
  )
  resp <- tkmessageBox(type = "yesno", icon = "question",
                       title = "Game Over", message = msg)

  tkdestroy(canvas)

  if (as.character(resp) == "yes") {
    start_game()  # reinicia, conservando high_score
  } else {
    tkdestroy(win)
  }
}

# ---------------- FIN DEL SCRIPT --------------------------

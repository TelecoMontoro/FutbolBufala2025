
# ---------- fama.R ----------
# 🏅 Mòdul "Sala de la Fama" — premium: colors per premi, animacions i boletes automàtiques

`%||%` <- function(a, b) if (is.null(a)) b else a

tabFamaUI <- function(id, value = "fama") {
  ns <- NS(id)
  tabPanel(
    "fama", value = value,
    div(class = "fama-container",
        h2("🏅 Sala de la Fama"),
        uiOutput(ns("llista_fama"))
    )
  )
}

tabFamaServer <- function(id, avatar_for) {
  moduleServer(id, function(input, output, session) {
    
    # ---------- Helpers lectura ----------
    read_trophy <- function(path) {
      if (!file.exists(path)) return(NULL)
      df <- tryCatch(read.csv2(path, check.names = FALSE, stringsAsFactors = FALSE),
                     error = function(e) NULL)
      if (is.null(df) || !"id" %in% names(df)) return(NULL)
      df$id <- suppressWarnings(as.integer(df$id))
      for (c in setdiff(names(df), "id")) {
        df[[c]] <- suppressWarnings(as.integer(df[[c]]))
        df[[c]][is.na(df[[c]])] <- 0L
      }
      df
    }
    
    # accepta múltiples guanyadors (empats) → retorna (id, valor)
    top_trophy_multi <- function(df_trophy) {
      if (is.null(df_trophy)) return(NULL)
      num_cols <- setdiff(names(df_trophy), "id")
      if (!length(num_cols)) return(NULL)
      df_trophy$total <- rowSums(df_trophy[, num_cols, drop = FALSE], na.rm = TRUE)
      maxv <- max(df_trophy$total, na.rm = TRUE)
      top <- df_trophy[df_trophy$total == maxv, c("id", "total"), drop = FALSE]
      if (nrow(top) == 0) return(NULL)
      top
    }
    
    # ---------- Render ----------
    output$llista_fama <- renderUI({
      
      # Base jugadors (per foto/nom)
      df_jug <- tryCatch(carrega_jugadors("puntuacio.csv"), error = function(e) jugadors_base)
      
      # --- TROFEUS CLÀSSICS ---
      tp <- read_trophy("Trofeu_partit.csv")
      tg <- read_trophy("Trofeu_gol.csv")
      tr <- read_trophy("Trofeu_rata.csv")
      tc <- read_trophy("Trofeu_capita.csv")
      win_partit <- top_trophy_multi(tp)   # (id, total)
      win_gol    <- top_trophy_multi(tg)
      win_rata   <- top_trophy_multi(tr)
      win_capita <- top_trophy_multi(tc)
      
      # --- HISTÒRIC (gols) ---
      hist <- tryCatch(read.csv2("historic.csv", stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(hist) && "id" %in% names(hist)) {
        hist$id <- suppressWarnings(as.integer(hist$id))
        date_cols <- setdiff(names(hist), c("id"))
        if (length(date_cols)) {
          hist[date_cols] <- lapply(hist[date_cols], function(x) suppressWarnings(as.integer(x)))
        }
        
        # Màxim golejador (suma)
        hist$total_gols <- rowSums(hist[date_cols], na.rm = TRUE)
        max_gol <- max(hist$total_gols, na.rm = TRUE)
        win_max_golejador <- hist[hist$total_gols == max_gol, c("id", "total_gols"), drop = FALSE]
        if (!nrow(win_max_golejador)) win_max_golejador <- NULL
        
        # Més gols en un partit (màxim per fila)
        if (length(date_cols)) {
          hist$max_partit <- apply(hist[date_cols], 1, function(v) {
            v <- suppressWarnings(as.integer(v)); v[is.na(v)] <- 0L; max(v, na.rm = TRUE)
          })
        } else {
          hist$max_partit <- integer(nrow(hist))
        }
        max_pp <- max(hist$max_partit, na.rm = TRUE)
        per_partit <- hist[hist$max_partit == max_pp, c("id", "max_partit"), drop = FALSE]
        if (!nrow(per_partit)) per_partit <- NULL
        
      } else {
        win_max_golejador <- NULL
        per_partit <- NULL
      }
      
      # ---------- RATXES (Streaks) ----------
      if (file.exists("jugador_guanyaperdempata.csv")) {
        df_guanys <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE), error = function(e) NULL)
      } else {
        df_guanys <- NULL
      }
      
      streaks <- list(
        jugats = NULL,
        guanyats = NULL,
        perduts = NULL,
        empatats = NULL,
        no_jugats = NULL
      )
      
      if (!is.null(df_guanys) && "id" %in% names(df_guanys)) {
        df_guanys$id <- suppressWarnings(as.integer(df_guanys$id))
        date_cols <- setdiff(names(df_guanys), c("id", "nom", "cognoms"))
        
        # Funció auxiliar per calcular la ratxa més llarga d’un valor concret
        max_streak <- function(vec, target) {
          vec <- toupper(trimws(vec))
          if (!length(vec)) return(0L)
          longest <- 0L
          current <- 0L
          for (v in vec) {
            if (!is.na(v) && v == target) {
              current <- current + 1L
              longest <- max(longest, current)
            } else {
              current <- 0L
            }
          }
          longest
        }
        
        # Funció per calcular la ratxa més llarga de "no jugat"
        max_streak_noj <- function(vec) {
          vec <- toupper(trimws(vec))
          if (!length(vec)) return(0L)
          longest <- 0L
          current <- 0L
          for (v in vec) {
            if (is.na(v) || v == "" || !(v %in% c("G","E","P"))) {
              current <- current + 1L
              longest <- max(longest, current)
            } else {
              current <- 0L
            }
          }
          longest
        }
        
        # Calculem ratxes per jugador
        streak_df <- data.frame(
          id = df_guanys$id,
          ratxa_jugats = integer(nrow(df_guanys)),
          ratxa_guanyats = integer(nrow(df_guanys)),
          ratxa_empatats = integer(nrow(df_guanys)),
          ratxa_perduts = integer(nrow(df_guanys)),
          ratxa_nojugats = integer(nrow(df_guanys))
        )
        
        for (i in seq_len(nrow(df_guanys))) {
          vals <- as.character(unlist(df_guanys[i, date_cols]))
          streak_df$ratxa_guanyats[i] <- max_streak(vals, "G")
          streak_df$ratxa_empatats[i] <- max_streak(vals, "E")
          streak_df$ratxa_perduts[i]  <- max_streak(vals, "P")
          streak_df$ratxa_nojugats[i] <- max_streak_noj(vals)
          # jugats = qualsevol G/E/P consecutiu
          streak_df$ratxa_jugats[i] <- max_streak(ifelse(toupper(trimws(vals)) %in% c("G","E","P"), "J", NA), "J")
        }
        
        # Guanyadors per categoria
        max_id <- function(col) {
          maxv <- max(streak_df[[col]], na.rm = TRUE)
          out <- streak_df[streak_df[[col]] == maxv, c("id", col), drop = FALSE]
          if (nrow(out)) out else NULL
        }
        
        streaks$jugats    <- max_id("ratxa_jugats")
        streaks$guanyats  <- max_id("ratxa_guanyats")
        streaks$empatats  <- max_id("ratxa_empatats")
        streaks$perduts   <- max_id("ratxa_perduts")
        streaks$no_jugats <- max_id("ratxa_nojugats")
      }
      
      # --- GUANY / EMPAT / PERDUT / JUGATS / MENYS JUGATS ---
      guany <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE),
                        error = function(e) NULL)
      winners <- list(guany=NULL, empat=NULL, perdut=NULL, jugat=NULL, nojugat=NULL)
      if (!is.null(guany) && "id" %in% names(guany)) {
        guany$id <- suppressWarnings(as.integer(guany$id))
        
        # IMPORTANT: excloure nom/cognoms de les columnes de partits
        cols <- setdiff(names(guany), c("id","nom","cognoms"))
        
        count_letter <- function(x, letter) sum(toupper(trimws(x)) %in% letter, na.rm = TRUE)
        
        stats <- data.frame(
          id = guany$id,
          nom = guany$nom %||% "",
          guanyats = if (length(cols)) apply(guany[cols], 1, function(x) count_letter(x, "G")) else 0L,
          empatats = if (length(cols)) apply(guany[cols], 1, function(x) count_letter(x, "E")) else 0L,
          perduts  = if (length(cols)) apply(guany[cols], 1, function(x) count_letter(x, "P")) else 0L,
          jugats   = if (length(cols)) apply(guany[cols], 1, function(x) count_letter(x, c("G","E","P"))) else 0L
        )
        stats$no_jugats <- (length(cols)) - stats$jugats
        
        maxmin <- function(col, type = "max") {
          v <- if (type == "max") max(stats[[col]], na.rm = TRUE) else min(stats[[col]], na.rm = TRUE)
          out <- stats[stats[[col]] == v, c("id", col), drop = FALSE]
          names(out)[2] <- col
          out
        }
        winners$guany   <- maxmin("guanyats", "max")
        winners$empat   <- maxmin("empatats", "max")
        winners$perdut  <- maxmin("perduts",  "max")
        winners$jugat   <- maxmin("jugats",   "max")
        winners$nojugat <- maxmin("jugats",   "min")
      }
      
      # 🏅 Premi: Més vegades màxim golejador per partit
      win_max_golejador_partit <- NULL
      if (file.exists("historic.csv")) {
        histx <- tryCatch(read.csv2("historic.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        
        if (!is.null(histx) && "id" %in% names(histx)) {
          histx$id <- suppressWarnings(as.integer(histx$id))
          date_cols <- setdiff(names(histx), c("id"))
          
          histx[date_cols] <- lapply(histx[date_cols], function(x) suppressWarnings(as.numeric(x)))
          
          max_golejador_count <- setNames(rep(0, nrow(histx)), histx$id)
          
          for (col in date_cols) {
            gols_partit <- histx[[col]]
            if (all(is.na(gols_partit))) next
            max_gols <- max(gols_partit, na.rm = TRUE)
            if (!is.finite(max_gols) || max_gols == 0) next
            guanyadors <- histx$id[gols_partit == max_gols]
            max_golejador_count[as.character(guanyadors)] <- max_golejador_count[as.character(guanyadors)] + 1
          }
          
          df_max_gol <- data.frame(
            id = as.integer(names(max_golejador_count)),
            vegades = as.integer(max_golejador_count)
          )
          
          max_vegades <- max(df_max_gol$vegades, na.rm = TRUE)
          if (is.finite(max_vegades)) {
            win_max_golejador_partit <- df_max_gol[df_max_gol$vegades == max_vegades, , drop = FALSE]
          }
        }
      }
      
      # 🥅 Premi Millor Gol/Partit — càlcul precís i robust
      win_ratio <- NULL
      if (file.exists("historic.csv") && file.exists("jugador_guanyaperdempata.csv")) {
        
        # 1) historic
        hist <- tryCatch(read.csv2("historic.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(hist) && "id" %in% names(hist)) {
          hist$id <- suppressWarnings(as.integer(hist$id))
          date_cols <- setdiff(names(hist), c("id"))
          
          hist[date_cols] <- lapply(hist[date_cols], function(x) {
            x <- as.character(x); x[x == ""] <- NA
            suppressWarnings(as.numeric(x))
          })
          
          hist$total_gols <- rowSums(hist[date_cols], na.rm = TRUE)
          gols_df <- hist[, c("id", "total_gols"), drop = FALSE]
        } else {
          gols_df <- NULL
        }
        
        # 2) jugador_guanyaperdempata
        jug_df <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(jug_df) && "id" %in% names(jug_df)) {
          jug_df$id <- suppressWarnings(as.integer(jug_df$id))
          date_cols <- setdiff(names(jug_df), c("id","nom","cognoms"))
          
          for (col in date_cols) {
            jug_df[[col]] <- trimws(jug_df[[col]])
            jug_df[[col]][jug_df[[col]] == ""] <- NA
          }
          
          jug_df$jugats <- apply(jug_df[date_cols], 1, function(x) {
            vals <- toupper(x[!is.na(x)])
            sum(vals %in% c("G", "E", "P"))
          })
        } else {
          jug_df <- NULL
        }
        
        # 3) merge i ratio
        if (!is.null(gols_df) && !is.null(jug_df)) {
          ratio_df <- merge(gols_df, jug_df[, c("id", "jugats")], by = "id", all.x = TRUE)
          ratio_df$total_gols <- as.numeric(ratio_df$total_gols)
          ratio_df$jugats <- as.numeric(ratio_df$jugats)
          
          ratio_df <- ratio_df[!is.na(ratio_df$jugats) & ratio_df$jugats > 0, ]
          ratio_df$gols_per_partit <- round(ratio_df$total_gols / ratio_df$jugats, 2)
          
          if (nrow(ratio_df) > 0) {
            max_ratio <- max(ratio_df$gols_per_partit, na.rm = TRUE)
            win_ratio <- ratio_df[abs(ratio_df$gols_per_partit - max_ratio) < 1e-9,
                                  c("id", "gols_per_partit", "total_gols", "jugats"), drop = FALSE]
          }
        }
      }
      
      # 🥅 Premi Pitjor Gol/Partit — càlcul precís i robust
      win_ratio_bad <- NULL
      if (file.exists("historic.csv") && file.exists("jugador_guanyaperdempata.csv")) {
        
        # 1) historic
        hist2 <- tryCatch(read.csv2("historic.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(hist2) && "id" %in% names(hist2)) {
          hist2$id <- suppressWarnings(as.integer(hist2$id))
          date_cols <- setdiff(names(hist2), c("id"))
          
          hist2[date_cols] <- lapply(hist2[date_cols], function(x) {
            x <- as.character(x); x[x == ""] <- NA
            suppressWarnings(as.numeric(x))
          })
          
          hist2$total_gols <- rowSums(hist2[date_cols], na.rm = TRUE)
          gols_df2 <- hist2[, c("id", "total_gols"), drop = FALSE]
        } else {
          gols_df2 <- NULL
        }
        
        # 2) jugador_guanyaperdempata
        jug_df2 <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(jug_df2) && "id" %in% names(jug_df2)) {
          jug_df2$id <- suppressWarnings(as.integer(jug_df2$id))
          date_cols <- setdiff(names(jug_df2), c("id","nom","cognoms"))
          
          for (col in date_cols) {
            jug_df2[[col]] <- trimws(jug_df2[[col]])
            jug_df2[[col]][jug_df2[[col]] == ""] <- NA
          }
          
          jug_df2$jugats <- apply(jug_df2[date_cols], 1, function(x) {
            vals <- toupper(x[!is.na(x)])
            sum(vals %in% c("G", "E", "P"))
          })
        } else {
          jug_df2 <- NULL
        }
        
        # 3) merge i ratio
        if (!is.null(gols_df2) && !is.null(jug_df2)) {
          ratio_df2 <- merge(gols_df2, jug_df2[, c("id", "jugats")], by = "id", all.x = TRUE)
          ratio_df2$total_gols <- as.numeric(ratio_df2$total_gols)
          ratio_df2$jugats <- as.numeric(ratio_df2$jugats)
          
          ratio_df2 <- ratio_df2[!is.na(ratio_df2$jugats) & ratio_df2$jugats > 0, ]
          ratio_df2$gols_per_partit <- round(ratio_df2$total_gols / ratio_df2$jugats, 2)
          
          if (nrow(ratio_df2) > 0) {
            min_ratio <- min(ratio_df2$gols_per_partit, na.rm = TRUE)
            win_ratio_bad <- ratio_df2[abs(ratio_df2$gols_per_partit - min_ratio) < 1e-9,
                                       c("id", "gols_per_partit", "total_gols", "jugats"), drop = FALSE]
          }
        }
      }
      
      # ⚽ Premi Jugador amb menys gols (total històric)
      win_min_gols <- NULL
      if (file.exists("historic.csv")) {
        hist_min <- tryCatch(read.csv2("historic.csv", stringsAsFactors = FALSE), error = function(e) NULL)
        if (!is.null(hist_min) && "id" %in% names(hist_min)) {
          hist_min$id <- suppressWarnings(as.integer(hist_min$id))
          date_cols <- setdiff(names(hist_min), c("id"))
          
          hist_min[date_cols] <- lapply(hist_min[date_cols], function(x) {
            x <- as.character(x); x[x == ""] <- NA
            suppressWarnings(as.numeric(x))
          })
          
          hist_min$total_gols <- rowSums(hist_min[date_cols], na.rm = TRUE)
          min_gols <- min(hist_min$total_gols, na.rm = TRUE)
          if (is.finite(min_gols)) {
            win_min_gols <- hist_min[abs(hist_min$total_gols - min_gols) < 1e-9,
                                     c("id", "total_gols"), drop = FALSE]
          }
        }
      }
      
      # ---------- UI helpers ----------
      kind_class <- function(kind) {
        out <- switch(kind,
                      victories  = "kind-victories",
                      draws      = "kind-draws",
                      losses     = "kind-losses",
                      goals      = "kind-goals",
                      captain    = "kind-captain",
                      least      = "kind-least",
                      goals_bad  = "kind-losses",
                      less_goals = "kind-least",
                      "kind-default"
        )
        if (is.null(out)) "kind-default" else out
      }
      
      # Targeta automàtica: 1 guanyador → gran + glow; més d’1 → boletes
      # Si no hi ha record → retorna NULL (i no apareix)
      make_card_auto <- function(titol, emoji, df, tipus, kind = "default",
                                 text_single = NULL, text_multi_prefix = NULL,
                                 desc_fun = NULL) {
        
        if (is.null(df) || !nrow(df)) return(NULL)
        
        val_col <- names(df)[ncol(df)]
        
        # multi-guanyadors (empats)
        if (nrow(df) > 1) {
          quant <- as.integer(df[[val_col]][1] %||% 0L)
          inner <- lapply(seq_len(nrow(df)), function(i) {
            pid <- df$id[i]
            jug <- df_jug[df_jug$id == pid, , drop = FALSE]
            nomc <- if (nrow(jug)) paste(jug$nom, jug$cognoms) else paste("Jugador", pid)
            nom_inicial <- if (nrow(jug)) jug$nom else "?"
            div(class = "mini-winner",
                avatar_for(pid, nom_inicial),
                div(class = "mini-name", nomc))
          })
          return(
            div(class = paste("fama-card", kind_class(kind)),
                h3(sprintf("%s %s", emoji, titol)),
                div(class = "fama-total",
                    if (is.null(text_multi_prefix))
                      sprintf("%s: %d", tipus, quant)
                    else sprintf("%s %d", text_multi_prefix, quant)
                ),
                div(class = "mini-grid", inner)
            )
          )
        }
        
        # un sol guanyador
        pid <- df$id[1]
        val <- df[[val_col]][1]
        jug <- df_jug[df_jug$id == pid, , drop = FALSE]
        nomc <- if (nrow(jug)) paste(jug$nom, jug$cognoms) else paste("Jugador", pid)
        nom_inicial <- if (nrow(jug)) jug$nom else "?"
        
        desc <- if (!is.null(desc_fun) && is.function(desc_fun)) {
          desc_fun(df[1, , drop = FALSE])
        } else if (!is.null(text_single)) {
          # si text_single és un format, aplica'l; si és text final, deixa'l
          if (grepl("%", text_single, fixed = TRUE)) sprintf(text_single, as.integer(val %||% 0L)) else text_single
        } else {
          sprintf("%s: %s", tipus, as.character(val))
        }
        
        div(class = paste("fama-card winner-glow", kind_class(kind)),
            h3(sprintf("%s %s", emoji, titol)),
            div(class = "fama-avatar", avatar_for(pid, nom_inicial)),
            h4(nomc),
            div(class = "fama-total", desc)
        )
      }
      
      # ---------- Estils premium ----------
      styles <- tags$style(HTML("
        /* --------- TÍTOLS DE SECCIÓ --------- */
        .grid-title {
          grid-column: 1 / -1;
          text-align: center;
          font-size: 1.65rem;
          font-weight: 900;
          margin-top: 15px;
          margin-bottom: 5px;
          color: #1b1f28;
        }
        .grid-sep {
          grid-column: 1 / -1;
          text-align: center;
          font-size: 1.1rem;
          letter-spacing: 3px;
          opacity: .45;
          margin-bottom: 10px;
          user-select: none;
        }

        /* Animacions */
        @keyframes fadeSlideUp {
          from { opacity: 0; transform: translateY(12px); }
          to   { opacity: 1; transform: translateY(0); }
        }

        .fama-grid {
          display: grid;
          grid-template-columns: repeat(auto-fit, minmax(260px, 1fr));
          gap: 20px;
          margin-top: 20px;
        }
        .fama-card {
          background: #fff;
          border-radius: 18px;
          padding: 16px;
          text-align: center;
          box-shadow: 0 6px 16px rgba(0,0,0,.06);
          transition: transform .15s ease, box-shadow .15s ease;
          animation: fadeSlideUp .25s ease both;
        }
        .fama-card:hover {
          transform: translateY(-2px) scale(1.015);
          box-shadow: 0 10px 24px rgba(0,0,0,.10);
        }
        .winner-glow {
          box-shadow: 0 0 0 3px rgba(212,175,55,.22), 0 8px 24px rgba(212,175,55,.20);
        }
        .fama-card h3 {
          font-weight: 900; color: #1b3cff; margin-bottom: 8px; letter-spacing: .2px;
        }
        .fama-card h4 { font-weight: 800; margin-top: 6px; }
        .fama-avatar img, .fama-avatar {
          width: 110px; height: 110px;
          border-radius: 16px; object-fit: cover;
          margin: 10px auto;
          display:flex; align-items:center; justify-content:center;
          font-size: 48px; font-weight:900;
          background:#eef2ff; color:#3751ff;
          box-shadow: inset 0 0 0 2px rgba(255,255,255,.8), 0 6px 16px rgba(0,0,0,.10);
        }
        .fama-total { margin-top: 8px; font-weight: 900; color: #263238; }

        /* Boletes per empats */
        .mini-grid { display:flex; flex-wrap:wrap; justify-content:center; gap:12px; margin-top:10px; }
        .mini-winner { display:flex; flex-direction:column; align-items:center; width:76px; }
        .mini-winner img { width:54px; height:54px; border-radius:50%; object-fit:cover; box-shadow: 0 2px 8px rgba(0,0,0,.10); }
        .mini-name { font-size:0.8rem; font-weight:700; margin-top:6px; text-align:center; line-height:1.1; }

        /* Temes per categoria */
        .kind-victories { background: #d1f7c4; }
        .kind-draws     { background: #cce5ff; }
        .kind-losses    { background: #f8d7da; }
        .kind-goals     { background: #fff3cd; }
        .kind-captain   { background: #e6d4ff; }
        .kind-least     { background: #e2e3e5; }
        .kind-default   { background: #f4f6fa; }

        /* lleuger contrast dins targeta acolorida */
        .kind-victories h3, .kind-draws h3, .kind-losses h3, .kind-goals h3, .kind-captain h3, .kind-least h3 { color:#1b1f28; }
        .kind-victories .fama-total, .kind-draws .fama-total, .kind-losses .fama-total,
        .kind-goals .fama-total, .kind-captain .fama-total, .kind-least .fama-total { color:#1b1f28; }

        @media (max-width: 420px) {
          .mini-winner { width:72px; }
          .mini-winner img { width:50px; height:50px; }
        }
      "))
      
      # 👫 Premi Millor Dupla (parella amb més partits guanyats junts)
      best_dupla <- NULL
      if (file.exists("jugador_guanyaperdempata.csv")) {
        df_gp <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE),
                          error = function(e) NULL)
        if (!is.null(df_gp) && "id" %in% names(df_gp)) {
          df_gp$id <- suppressWarnings(as.integer(df_gp$id))
          date_cols <- setdiff(names(df_gp), c("id","nom","cognoms"))
          
          clean <- function(x) {
            x <- trimws(toupper(as.character(x)))
            x[x == ""] <- NA
            x
          }
          df_gp[date_cols] <- lapply(df_gp[date_cols], clean)
          
          jugadors <- df_gp$id
          n <- length(jugadors)
          
          dupla_stats <- data.frame(id1=integer(), id2=integer(), victories=integer())
          
          if (n >= 2 && length(date_cols)) {
            for (i in 1:(n-1)) {
              for (j in (i+1):n) {
                A <- df_gp[i, date_cols]
                B <- df_gp[j, date_cols]
                wins <- sum((A == "G") & (B == "G"), na.rm = TRUE)
                dupla_stats <- rbind(dupla_stats,
                                     data.frame(id1=jugadors[i], id2=jugadors[j], victories=wins))
              }
            }
            if (nrow(dupla_stats)) {
              maxv <- max(dupla_stats$victories, na.rm = TRUE)
              best_dupla <- dupla_stats[dupla_stats$victories == maxv, , drop = FALSE]
              if (!nrow(best_dupla) || !is.finite(maxv) || maxv == 0) best_dupla <- NULL
            }
          }
        }
      }
      
      # 👫 Premi Pitjor Dupla (parella amb més derrotes quan juguen junts)
      worst_dupla <- NULL
      if (file.exists("jugador_guanyaperdempata.csv")) {
        df_gp2 <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE),
                           error = function(e) NULL)
        if (!is.null(df_gp2) && "id" %in% names(df_gp2)) {
          df_gp2$id <- suppressWarnings(as.integer(df_gp2$id))
          date_cols <- setdiff(names(df_gp2), c("id","nom","cognoms"))
          
          clean2 <- function(x) {
            x <- trimws(toupper(as.character(x)))
            x[x == ""] <- NA
            x
          }
          df_gp2[date_cols] <- lapply(df_gp2[date_cols], clean2)
          
          jugadors <- df_gp2$id
          n <- length(jugadors)
          
          dupla_stats2 <- data.frame(id1=integer(), id2=integer(), losses=integer())
          
          if (n >= 2 && length(date_cols)) {
            for (i in 1:(n-1)) {
              for (j in (i+1):n) {
                A <- df_gp2[i, date_cols]
                B <- df_gp2[j, date_cols]
                loses <- sum((A == "P") & (B == "P"), na.rm = TRUE)
                dupla_stats2 <- rbind(dupla_stats2,
                                      data.frame(id1=jugadors[i], id2=jugadors[j], losses=loses))
              }
            }
            if (nrow(dupla_stats2)) {
              maxv <- max(dupla_stats2$losses, na.rm = TRUE)
              worst_dupla <- dupla_stats2[dupla_stats2$losses == maxv, , drop = FALSE]
              if (!nrow(worst_dupla) || !is.finite(maxv) || maxv == 0) worst_dupla <- NULL
            }
          }
        }
      }
      
      # Premis especials (dataframes) — els fem aquí per evitar errors d'avaluació
      df_mai_perdut <- NULL
      df_mai_guanyat <- NULL
      df_mai_empat <- NULL
      
      df_special <- tryCatch(read.csv2("jugador_guanyaperdempata.csv", stringsAsFactors = FALSE), error = function(e) NULL)
      if (!is.null(df_special) && "id" %in% names(df_special)) {
        df_special$id <- suppressWarnings(as.integer(df_special$id))
        date_cols <- setdiff(names(df_special), c("id","nom","cognoms"))
        
        perduts <- if (length(date_cols)) apply(df_special[date_cols], 1, function(x) sum(toupper(trimws(x)) == "P", na.rm = TRUE)) else rep(0, nrow(df_special))
        guanyats <- if (length(date_cols)) apply(df_special[date_cols], 1, function(x) sum(toupper(trimws(x)) == "G", na.rm = TRUE)) else rep(0, nrow(df_special))
        empatats <- if (length(date_cols)) apply(df_special[date_cols], 1, function(x) sum(toupper(trimws(x)) == "E", na.rm = TRUE)) else rep(0, nrow(df_special))
        jugats  <- if (length(date_cols)) apply(df_special[date_cols], 1, function(x) sum(toupper(trimws(x)) %in% c("G","E","P"), na.rm = TRUE)) else rep(0, nrow(df_special))
        
        ids_mai_perdut <- df_special$id[perduts == 0 & jugats > 0]
        if (length(ids_mai_perdut)) df_mai_perdut <- data.frame(id = ids_mai_perdut, total = rep(0L, length(ids_mai_perdut)))
        
        ids_mai_guanyat <- df_special$id[guanyats == 0 & jugats > 0]
        if (length(ids_mai_guanyat)) df_mai_guanyat <- data.frame(id = ids_mai_guanyat, total = rep(0L, length(ids_mai_guanyat)))
        
        ids_mai_empat <- df_special$id[empatats == 0 & jugats > 0]
        if (length(ids_mai_empat)) df_mai_empat <- data.frame(id = ids_mai_empat, total = rep(0L, length(ids_mai_empat)))
      }
      
      # EDAT (assegura que el valor final és "edat")
      df_jove <- NULL
      df_veter <- NULL
      if (!is.null(df_jug) && nrow(df_jug) && "data_naixement" %in% names(df_jug)) {
        tmp <- df_jug
        tmp$data_naixement <- as.Date(tmp$data_naixement, format="%d/%m/%Y")
        tmp <- tmp[!is.na(tmp$data_naixement), , drop = FALSE]
        
        if (nrow(tmp)) {
          youngest_date <- max(tmp$data_naixement, na.rm = TRUE)
          youngest <- tmp[tmp$data_naixement == youngest_date, , drop = FALSE]
          youngest$edat <- as.integer(floor(as.numeric(difftime(Sys.Date(), youngest$data_naixement, units="days")) / 365.25))
          df_jove <- youngest[, c("id","edat"), drop = FALSE]
          
          oldest_date <- min(tmp$data_naixement, na.rm = TRUE)
          oldest <- tmp[tmp$data_naixement == oldest_date, , drop = FALSE]
          oldest$edat <- as.integer(floor(as.numeric(difftime(Sys.Date(), oldest$data_naixement, units="days")) / 365.25))
          df_veter <- oldest[, c("id","edat"), drop = FALSE]
        }
      }
      
      # ---------- Render final ----------
      cards <- Filter(Negate(is.null), list(
        
        # =====================================================
        # 🥇 1. RÈCORDS HISTÒRICS
        # =====================================================
        div(class="grid-title", "🥇 RÈCORDS HISTÒRICS"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Màxim golejador", "🥇", win_max_golejador, "Gols totals",
                       kind="goals", text_single = "%d gols", text_multi_prefix = "Empat a gols totals:"),
        
        make_card_auto("Rècord de gols en un partit", "⚡", per_partit, "Rècord",
                       kind="goals", text_single = "%d gols en un sol partit", text_multi_prefix = "Empat al rècord amb"),
        
        make_card_auto("Més vegades màxim golejador per partit", "🔥", win_max_golejador_partit,
                       "Vegades com a màxim golejador", kind="goals",
                       text_single = "%d vegades el màxim golejador del partit",
                       text_multi_prefix = "Empat a:"),
        
        make_card_auto("Millor Gol/Partit", "🥅", win_ratio, "Mitjana", kind = "goals",
                       text_multi_prefix = "Empat en gols per partit:",
                       desc_fun = function(row) {
                         sprintf("Mitjana de %.2f gols per partit (%.0f gols en %.0f partits)",
                                 as.numeric(row$gols_per_partit), as.numeric(row$total_gols), as.numeric(row$jugats))
                       }),
        
        make_card_auto("Pitjor Gol/Partit", "🥅", win_ratio_bad, "Mitjana", kind = "goals_bad",
                       text_multi_prefix = "Empat en pitjor rati:",
                       desc_fun = function(row) {
                         sprintf("Mitjana de %.2f gols per partit (%.0f gols en %.0f partits)",
                                 as.numeric(row$gols_per_partit), as.numeric(row$total_gols), as.numeric(row$jugats))
                       }),
        
        make_card_auto("Jugador amb menys gols", "⚽❌", win_min_gols, "Gols totals",
                       kind = "less_goals",
                       text_single = "%d gols",
                       text_multi_prefix = "Empat en menys gols totals:"),
        
        # =====================================================
        # 🏆 2. TROFEUS CLÀSSICS
        # =====================================================
        div(class="grid-title", "🏆 TROFEUS CLÀSSICS"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Jugador del partit", "🏆", win_partit, "Victòries", kind="victories"),
        make_card_auto("Gol del partit", "⭐", win_gol, "Gols destacats", kind="goals"),
        make_card_auto("Trofeu Rata", "🐀", win_rata, "Rata", kind="losses"),
        make_card_auto("Trofeu Capità", "🅒", win_capita, "Capità", kind="captain"),
        
        # =====================================================
        # 👯‍♂️ 3. DUPLES
        # =====================================================
        div(class="grid-title", "👯‍♂️ DUPLES"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("La Millor Dupla", "👯‍♂️",
                       if (is.null(best_dupla)) NULL else data.frame(id = c(best_dupla$id1, best_dupla$id2),
                                                                     total = best_dupla$victories[1]),
                       "Victòries junts", kind = "victories",
                       text_single = "%d victòries junts", text_multi_prefix = "Empat a millor dupla:"),
        
        make_card_auto("La Pitjor Dupla", "💀👯‍♂️",
                       if (is.null(worst_dupla)) NULL else data.frame(id = c(worst_dupla$id1, worst_dupla$id2),
                                                                      total = worst_dupla$losses[1]),
                       "Derrotes junts", kind = "losses",
                       text_single = "%d derrotes junts", text_multi_prefix = "Empat a pitjor dupla:"),
        
        # =====================================================
        # 📊 4. GLOBALS
        # =====================================================
        div(class="grid-title", "📊 GLOBALS"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Jugador amb més victòries", "🏆", winners$guany, "Victòries",
                       kind="victories", text_single = "%d victòries", text_multi_prefix = "Empat a"),
        
        make_card_auto("Jugador amb més empats", "🤝", winners$empat, "Empats",
                       kind="draws", text_single = "%d empats", text_multi_prefix = "Empat a"),
        
        make_card_auto("Jugador amb més derrotes", "💀", winners$perdut, "Derrotes",
                       kind="losses", text_single = "%d derrotes", text_multi_prefix = "Empat a"),
        
        make_card_auto("Jugador amb més partits jugats", "⏱️", winners$jugat, "Partits",
                       kind="captain", text_single = "%d partits", text_multi_prefix = "Empat a"),
        
        make_card_auto("Jugador amb menys partits jugats", "😴", winners$nojugat, "Partits",
                       kind="least", text_single = "Només %d partits", text_multi_prefix = "Empat amb"),
        
        # =====================================================
        # 🔥 5. RATXES
        # =====================================================
        div(class="grid-title", "🔥 RATXES"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Ratxa més llarga sense fallar", "📅", streaks$jugats,
                       "Partits seguits jugant", kind="victories",
                       text_single = "%d partits seguits sense fallar",
                       text_multi_prefix = "Empat en ratxa de partits jugats:"),
        
        make_card_auto("Ratxa més victòries seguides", "🔥", streaks$guanyats,
                       "Victòries seguides", kind="victories",
                       text_single = "%d victòries seguides",
                       text_multi_prefix = "Empat en ratxa de victòries:"),
        
        make_card_auto("Ratxa més derrotes seguides", "💀", streaks$perduts,
                       "Derrotes seguides", kind="losses",
                       text_single = "%d derrotes seguides",
                       text_multi_prefix = "Empat en ratxa de derrotes:"),
        
        make_card_auto("Ratxa més empats seguits", "🤝", streaks$empatats,
                       "Empats seguits", kind="draws",
                       text_single = "%d empats seguits",
                       text_multi_prefix = "Empat en ratxa d'empats:"),
        
        make_card_auto("Ratxa més partits sense venir", "🚫", streaks$no_jugats,
                       "Partits seguits sense jugar", kind="least",
                       text_single = "%d partits sense venir seguits",
                       text_multi_prefix = "Empat en ratxa de partits sense venir:"),
        
        # =====================================================
        # 🧩 6. PREMIS ESPECIALS
        # =====================================================
        div(class="grid-title", "🧩 PREMIS ESPECIALS"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Mai ha perdut un partit", "🛡️", df_mai_perdut,
                       "Condició", kind = "victories",
                       text_single = "No ha perdut mai un partit!", text_multi_prefix = "Empat: tots sense derrotes"),
        
        make_card_auto("Mai ha guanyat un partit", "❌", df_mai_guanyat,
                       "Condició", kind = "losses",
                       text_single = "No ha guanyat mai un partit!", text_multi_prefix = "Empat: tots sense victòries"),
        
        make_card_auto("Mai ha empatat un partit", "🤝🚫", df_mai_empat,
                       "Condició", kind = "draws",
                       text_single = "No ha empatat mai un partit!", text_multi_prefix = "Empat: tots sense empats"),
        
        # =====================================================
        # 👶 7. EDAT
        # =====================================================
        div(class="grid-title", "👶 EDAT"),
        div(class="grid-sep", "✦ ✦ ✦"),
        
        make_card_auto("Jugador més jove", "👶", df_jove, "Edat", kind="goals",
                       text_single = "%d anys", text_multi_prefix = "Empat en joventut:"),
        
        make_card_auto("Jugador més veterà", "👴", df_veter, "Edat", kind="least",
                       text_single = "%d anys", text_multi_prefix = "Empat en veterania:")
      ))
      
      div(
        styles,
        div(class = "fama-grid", cards)
      )
    })
  })
}









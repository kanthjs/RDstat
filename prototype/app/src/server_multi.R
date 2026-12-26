  # ---- "All traits" tab of the Compare treatments screen: the analysis of the last run, repeated for other responses ----
  # the data and settings of the last run (not the live controls), so that the table belongs to the results shown
  mt_columns <- NULL   # the columns of the data the choice of traits was made for
  output$mt_picker <- renderUI({
    ok(); d <- run_data(); s <- run_settings(); req(d, s)
    ch <- trait_choices(d, s)
    # keep the user's choice from run to run while the columns are the same; other data start from the defaults
    cur <- if (identical(mt_columns, names(d))) intersect(isolate(input$mt_traits), ch)
    mt_columns <<- names(d)
    selectizeInput("mt_traits", "Traits (numeric columns) to analyse", ch, multiple = TRUE, width = "100%",
                   selected = if (length(cur)) cur else trait_defaults(d, ch, isolate(input$resp)), options = list(plugins = list("remove_button")))
  })
  mt_fits <- reactive({
    d <- run_data(); s <- run_settings(); req(d, s)
    ys <- intersect(input$mt_traits, trait_choices(d, s)); req(length(ys) > 0)
    base <- rlang::hash(list(d, s))
    # each trait is kept in the cache, so adding one trait analyses only that one
    withProgress(message = "Analysing traits", value = 0, lapply(setNames(ys, ys), function(y) {
      incProgress(1 / length(ys), detail = y)
      key <- paste0("mt", rlang::hash(list(base, y)))
      r <- star_cache$get(key)
      if (cachem::is.key_missing(r)) { r <- fit_design(d, y, s); star_cache$set(key, r) }
      r
    }))
  })
  mt_tables <- reactive(multi_trait_tables(mt_fits()))
  mt_title <- function(f) paste("Means of", f, "for each trait")
  output$mt_results <- renderUI({
    if (!isTRUE(input$go_aov > 0)) return(NULL)   # the hint above the tabs says what to do
    ok()
    if (!length(input$mt_traits)) return(div(class = "alert alert-info", "โปรดเลือกอย่างน้อย 1 ลักษณะ"))
    mt <- mt_tables(); s <- run_settings()
    tagList(
      if (aov_mode() != "anova") div(class = "alert alert-warning small", icon("circle-info"), " ",
        "ตารางนี้ใช้ ANOVA แบบมาตรฐานเท่านั้น ไม่ได้ใช้วิธีที่เลือกไว้ในแท็บ Results",
        div(class = "text-muted", lang = "en", sprintf("This table is from the standard ANOVA, not from %s chosen for the Results tab.", method_names[[aov_mode()]]))),
      if (length(mt$errors)) div(class = "alert alert-warning small", strong("ลักษณะที่วิเคราะห์ไม่ได้ (not analysed):"),
        tags$ul(class = "mb-0", lapply(names(mt$errors), function(y) tags$li(strong(y), ": ", msg_ui(mt$errors[[y]]))))),
      if (length(mt$traits)) tagList(
        if (length(mt$interaction)) div(class = "alert alert-info small", icon("circle-info"), " ",
          sprintf("ปฏิสัมพันธ์มีนัยสำคัญใน: %s ให้ดูค่าเฉลี่ยรายชุดกรรมวิธีในตารางล่าง ถ้าต้องการตัวอักษรเปรียบเทียบภายในแต่ละระดับ ให้เลือกลักษณะนั้นเป็น Response variable แล้วกด Run", paste(mt$interaction, collapse = ", "))),
        lapply(seq_along(mt$tables), function(i) result_card(mt_title(names(mt$tables)[i]), html_table(mt$tables[[i]]), copy = paste0("cp_mt", i), copy_label = "Copy table")),
        if (!is.null(mt$cells)) result_card(paste("Cell means of each trait:", paste(names(mt$tables), collapse = " x ")), html_table(mt$cells), copy = "cp_mt_cells", copy_label = "Copy table"),
        p(class = "text-muted small", multi_trait_note(mt, s)),
        if (length(mt$notes)) tags$details(class = "help-box", tags$summary(sprintf("ตรวจข้อมูล (Data checks): %d ลักษณะ", length(mt$notes))),
          div(class = "help-body", lapply(names(mt$notes), function(y) tagList(strong(y), tags$ul(lapply(mt$notes[[y]], function(n) tags$li(msg_ui(n)))))))),
        downloadButton("dl_mt_xlsx", "Download Excel (.xlsx), all traits")))
  })
  for (i in 1:2) local({
    k <- i
    copy_button(paste0("cp_mt", k), "Table of all traits", function() {
      mt <- mt_tables(); paste(c(mt_title(names(mt$tables)[k]), tsv(mt$tables[[k]]), multi_trait_note(mt, run_settings())), collapse = "\n") })
  })
  copy_button("cp_mt_cells", "Cell means", function() tsv(mt_tables()$cells))
  mt_sheets <- reactive({
    mt <- mt_tables(); s <- run_settings(); req(length(mt$traits) > 0)
    one <- function(f) { x <- mt$tables[[f]]; names(x)[1] <- "Level"; data.frame(Factor = f, x, check.names = FALSE, stringsAsFactors = FALSE) }
    sheets <- list(`Table for report` = do.call(rbind, lapply(names(mt$tables), one)), Means = mt$means_long, `F tests` = mt$f_tests)
    if (!is.null(mt$cells)) sheets$`Cell means` <- mt$cells
    if (length(mt$errors)) sheets$`Not analysed` <- data.frame(Trait = names(mt$errors), Reason = unname(mt$errors), stringsAsFactors = FALSE)
    notes <- unlist(lapply(names(mt$notes), function(y) paste0(y, ": ", mt$notes[[y]])))
    sheets$Info <- data.frame(Item = c("App version", "Design", "Traits", "Transformation", "Treatment factor(s)", "Block", "Alpha", "Notes", "Data checks"),
                              Value = c(version_label(), design_names[[s$design]], paste(mt$traits, collapse = ", "), if (s$transform == "none") "none" else transforms[[s$transform]]$label,
                                        paste(names(mt$tables), collapse = ", "), s$blk %||% "-", format(s$alpha), multi_trait_note(mt, s), if (length(notes)) paste(notes, collapse = " | ") else "none"),
                              stringsAsFactors = FALSE)
    sheets
  })
  output$dl_mt_xlsx <- downloadHandler("rdstat_all_traits.xlsx", function(file) writexl::write_xlsx(mt_sheets(), file))

#' Volcano page
#'
#' @description
#' Two groups defined by levels of a metadata column (within the cohort),
#' compared drug by drug with [plot_volcano()]. Clicking a drug shows its
#' distribution in both groups.
#'
#' @param id Module id
#' @param cohort Reactive returning the filtered feature table
#' @param meta Reactive returning the dataset version row
#' @noRd
mod_volcano_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    fillable = TRUE,
    sidebar = bslib::sidebar(
      title = "Volcano",
      width = 300,
      shiny::selectInput(ns("var"), "Compare by", choices = meta_choices()),
      shiny::selectizeInput(
        ns("group1"),
        "Group 1",
        choices = NULL,
        multiple = TRUE,
        options = list(plugins = list("remove_button"))
      ),
      shiny::selectizeInput(
        ns("group2"),
        "Group 2",
        choices = NULL,
        multiple = TRUE,
        options = list(plugins = list("remove_button"))
      ),
      shiny::uiOutput(ns("group_info")),
      shiny::selectInput(ns("metric"), "Metric", choices = metric_choices()),
      bslib::accordion(
        open = FALSE,
        bslib::accordion_panel(
          "Test settings",
          icon = bsicons::bs_icon("sliders"),
          shiny::radioButtons(
            ns("test"),
            "Test",
            choices = c(
              "Welch t-test" = "t.test",
              "Wilcoxon rank sum" = "wilcox.test"
            )
          ),
          shiny::radioButtons(
            ns("unit"),
            "Unit of analysis",
            choices = c(
              "Sample" = "sample",
              "Patient (median of samples)" = "patient"
            )
          ),
          shiny::selectInput(
            ns("padj"),
            "p-value adjustment",
            choices = c(
              "FDR (Benjamini-Hochberg)" = "fdr",
              "Bonferroni" = "bonferroni",
              "None" = "none"
            )
          ),
          shiny::numericInput(
            ns("sig"),
            "Significance level",
            0.05,
            min = 0.001,
            max = 0.5,
            step = 0.01
          ),
          shiny::numericInput(
            ns("fc"),
            "Minimum |effect|",
            0.1,
            min = 0,
            step = 0.05
          )
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(7, 5),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(
          class = "d-flex justify-content-between align-items-center",
          shiny::textOutput(ns("title"), inline = TRUE),
          download_buttons(ns, table = TRUE)
        ),
        bslib::card_body(
          ggiraph::girafeOutput(ns("plot"), height = "100%"),
          min_height = 420
        ),
        bslib::card_footer(
          class = "small text-body-secondary",
          "Click a drug to inspect its distribution."
        )
      ),
      bslib::card(
        full_screen = TRUE,
        bslib::card_header(shiny::textOutput(ns("drug_title"), inline = TRUE)),
        bslib::card_body(
          ggiraph::girafeOutput(ns("drug_plot"), height = "100%"),
          min_height = 420
        )
      )
    ),
    bslib::card(
      bslib::card_header("Differential response per drug"),
      DT::DTOutput(ns("stats"))
    )
  )
}

mod_volcano_server <- function(id, cohort, meta) {
  shiny::moduleServer(id, function(input, output, session) {
    levels_present <- shiny::reactive(levels(droplevels(cohort()[[input$var]])))

    shiny::observe({
      lv <- levels_present()
      keep1 <- intersect(shiny::isolate(input$group1), lv)
      keep2 <- intersect(shiny::isolate(input$group2), lv)
      shiny::updateSelectizeInput(
        session,
        "group1",
        choices = lv,
        selected = if (length(keep1)) keep1 else lv[1]
      )
      shiny::updateSelectizeInput(
        session,
        "group2",
        choices = lv,
        selected = if (length(keep2)) keep2 else lv[2]
      )
    }) |>
      shiny::bindEvent(levels_present())

    groups <- shiny::reactive({
      shiny::validate(
        shiny::need(length(input$group1) > 0, "Select the levels of group 1."),
        shiny::need(length(input$group2) > 0, "Select the levels of group 2."),
        shiny::need(
          length(intersect(input$group1, input$group2)) == 0,
          "Groups 1 and 2 must not share levels."
        )
      )
      list(
        var = input$var,
        g1 = input$group1,
        g2 = input$group2,
        label1 = paste(input$group1, collapse = " + "),
        label2 = paste(input$group2, collapse = " + ")
      )
    })

    output$group_info <- shiny::renderUI({
      g <- groups()
      s <- sample_table(cohort())
      n1 <- sum(s[[g$var]] %in% g$g1)
      n2 <- sum(s[[g$var]] %in% g$g2)
      shiny::p(
        class = "small text-body-secondary",
        sprintf("%d vs %d samples", n1, n2)
      )
    })

    stats <- shiny::reactive({
      g <- groups()
      var <- rlang::sym(g$var)
      differential_response(
        cohort(),
        .group1 = !!var %in% !!g$g1,
        .group2 = !!var %in% !!g$g2,
        metric = !!rlang::sym(input$metric),
        test = input$test,
        padj_method = input$padj,
        unit = input$unit,
        sig_level = input$sig,
        log2fc_level = input$fc
      )
    }) |>
      shiny::bindCache(
        meta()$pin_version,
        cohort()$sid,
        groups(),
        input$metric,
        input$test,
        input$padj,
        input$unit,
        input$sig,
        input$fc
      )

    title <- shiny::reactive({
      g <- groups()
      sprintf("%s vs %s", g$label1, g$label2)
    })
    output$title <- shiny::renderText(title())

    plot <- shiny::reactive({
      shiny::validate(shiny::need(
        nrow(stats()) > 0,
        "No drug could be tested for these groups."
      ))
      plot_volcano(
        cohort(),
        stats = stats(),
        unit = input$unit,
        padj_method = input$padj,
        sig_level = input$sig,
        log2fc_level = input$fc,
        title = title()
      )
    })

    output$plot <- ggiraph::renderGirafe(as_girafe(
      plot(),
      width = 6.5,
      height = 4.6,
      selection = "single"
    ))

    selected_drug <- shiny::reactive({
      sel <- input$plot_selected
      if (length(sel) == 1 && sel %in% stats()$drug_name) {
        sel
      } else {
        stats()$drug_name[1]
      }
    })

    output$drug_title <- shiny::renderText(sprintf(
      "%s by group",
      selected_drug()
    ))

    output$drug_plot <- ggiraph::renderGirafe({
      g <- groups()
      drug <- selected_drug()
      data <- cohort() |>
        dplyr::filter(.data$drug_name == drug) |>
        dplyr::mutate(
          group = dplyr::case_when(
            .data[[g$var]] %in% g$g1 ~ g$label1,
            .data[[g$var]] %in% g$g2 ~ g$label2
          ),
          group = factor(.data$group, levels = c(g$label1, g$label2))
        ) |>
        dplyr::filter(!is.na(.data$group))
      p <- plot_distribution(
        data,
        x = group,
        metric = !!rlang::sym(input$metric),
        color_fill = group,
        palette = c("#C25539", "#694A82"),
        comparisons = "all",
        test = input$test,
        unit = input$unit,
        padj_method = "none"
      ) +
        ggplot2::theme(legend.position = "none")
      as_girafe(p, width = 3.6, height = 4.6)
    })

    output$stats <- DT::renderDT({
      stats() |>
        dplyr::select(
          Drug = "drug_name",
          n1 = "n1",
          n2 = "n2",
          `Mean 1` = "mean1",
          `Mean 2` = "mean2",
          Effect = "effect",
          p = "p_value",
          `adj. p` = "adj_p_value",
          Call = "sensitivity"
        ) |>
        stats_table()
    })

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "volcano",
      table = stats,
      width = 7.5,
      height = 5.5
    )
  })
}

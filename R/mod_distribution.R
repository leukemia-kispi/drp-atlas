#' Distribution page
#'
#' @description
#' [plot_distribution()] in two modes: several drugs across the cohort, or
#' drugs compared between groups of samples with significance brackets
#' ([compare_groups()]). The number of drugs shown is limited to the `n` most
#' sensitive/resistant drugs (across drugs) or the `n` drugs with the
#' strongest group difference (between groups).
#'
#' @param id Module id
#' @param cohort Reactive returning the filtered feature table
#' @param meta Reactive returning the dataset version row
#' @noRd
mod_distribution_ui <- function(id) {
  ns <- shiny::NS(id)
  drugs_only <- function(...) {
    shiny::conditionalPanel("input.mode == 'drugs'", ns = ns, ...)
  }
  groups_only <- function(...) {
    shiny::conditionalPanel("input.mode == 'groups'", ns = ns, ...)
  }
  bslib::layout_sidebar(
    fillable = TRUE,
    border = FALSE,
    bg = "transparent",
    fg = "#1d1d1f",
    class = "page-layout",
    sidebar = bslib::sidebar(
      width = 300,
      class = "page-sidebar",
      segmented_input(
        ns("mode"),
        c("Drugs" = "drugs", "Groups" = "groups")
      ),
      shiny::selectizeInput(
        ns("processes"),
        "Biological process",
        choices = NULL,
        multiple = TRUE,
        options = list(
          placeholder = "All processes",
          plugins = list("remove_button")
        )
      ),
      shiny::div(
        class = "label-row",
        shiny::tags$label(
          class = "control-label",
          `for` = ns("drugs"),
          "Drugs"
        ),
        shiny::div(
          class = "label-actions",
          shiny::actionLink(ns("drugs_all"), "All"),
          shiny::actionLink(ns("drugs_clear"), "Clear")
        )
      ),
      shiny::selectizeInput(
        ns("drugs"),
        label = NULL,
        choices = NULL,
        multiple = TRUE,
        options = list(
          placeholder = "Search drugs",
          plugins = list("remove_button")
        )
      ),
      drugs_only(
        shiny::sliderInput(
          ns("n_drugs"),
          "Show at most",
          min = 1,
          max = 60,
          value = 30,
          step = 1,
          post = " drugs"
        ),
        shiny::selectInput(
          ns("sort_by"),
          "Sort by",
          choices = list(
            `Median of` = metric_choices(),
            Name = c("Drug name" = "drug_name")
          )
        ),
        shiny::conditionalPanel(
          "input.sort_by != 'drug_name'",
          ns = ns,
          shiny::tags$label(class = "control-label", "Median over"),
          segmented_input(
            ns("sort_samples"),
            c("Cohort" = "cohort", "Selected" = "highlighted")
          )
        ),
        segmented_input(
          ns("order"),
          c("Ascending" = "asc", "Descending" = "desc")
        ),
        shiny::p(
          class = "help-text",
          "The first n drugs in this order are shown. \"Selected\" uses the samples under Highlight samples."
        )
      ),
      groups_only(
        shiny::sliderInput(
          ns("n_groups"),
          "Show at most",
          min = 1,
          max = 12,
          value = 6,
          step = 1,
          post = " drugs"
        ),
        shiny::p(
          class = "help-text",
          "Drugs with the strongest group difference (smallest adjusted p-value)."
        )
      ),
      shiny::selectInput(ns("metric"), "Metric", choices = metric_choices()),
      groups_only(
        shiny::selectInput(ns("x"), "Group by", choices = meta_choices()),
        shiny::selectInput(
          ns("comparisons"),
          "Comparisons",
          choices = c(
            "Significant pairs" = "all",
            "Versus reference" = "reference",
            "None" = "none"
          )
        ),
        shiny::conditionalPanel(
          "input.comparisons == 'reference'",
          ns = ns,
          shiny::selectInput(ns("reference"), "Reference group", choices = NULL)
        )
      ),
      shiny::selectInput(
        ns("color"),
        "Color by",
        choices = color_choices(none = "None"),
        selected = "rank_norm_logAUC"
      ),
      shiny::selectInput(
        ns("palette"),
        "Palette",
        choices = palette_choices(),
        selected = "orange_violet"
      ),
      shiny::selectizeInput(
        ns("highlight"),
        "Highlight samples",
        choices = NULL,
        multiple = TRUE,
        options = list(
          placeholder = "Search samples",
          plugins = list("remove_button")
        )
      ),
      shiny::conditionalPanel(
        "input.highlight && input.highlight.length > 0",
        ns = ns,
        shiny::div(
          class = "group-builder",
          shiny::selectInput(
            ns("highlight_color"),
            "Highlighted samples: color by",
            choices = color_choices(none = "Same as Color by")
          ),
          shiny::selectInput(
            ns("highlight_palette"),
            "Highlighted samples: palette",
            choices = palette_choices()
          )
        )
      ),
      bslib::accordion(
        open = FALSE,
        class = "options-accordion",
        bslib::accordion_panel(
          "Options",
          icon = bsicons::bs_icon("sliders"),
          bslib::input_switch(ns("labels"), "Label highlighted samples", TRUE),
          bslib::input_switch(ns("boxplot"), "Box plot", TRUE),
          shiny::numericInput(
            ns("min_n"),
            "Minimum samples per drug",
            value = 10,
            min = 1,
            step = 1
          ),
          groups_only(
            bslib::input_switch(
              ns("show_ns"),
              "Also show non-significant pairs",
              FALSE
            ),
            shiny::radioButtons(
              ns("test"),
              "Test",
              choices = test_choices()
            ),
            shiny::radioButtons(
              ns("unit"),
              "Unit of analysis",
              choices = unit_choices()
            ),
            shiny::selectInput(
              ns("padj"),
              "p-value adjustment",
              choices = padj_choices()
            )
          ),
          figure_inputs(ns)
        )
      )
    ),
    bslib::card(
      full_screen = TRUE,
      bslib::card_header(
        class = "d-flex justify-content-between align-items-start gap-3",
        shiny::div(
          shiny::textOutput(ns("title"), inline = TRUE),
          shiny::uiOutput(ns("summary"))
        ),
        download_buttons(ns, table = TRUE)
      ),
      bslib::card_body(
        ggiraph::girafeOutput(ns("plot"), height = "100%"),
        min_height = 420
      )
    ),
    groups_only(
      bslib::accordion(
        open = FALSE,
        class = "stats-accordion",
        bslib::accordion_panel(
          "Group comparisons per drug",
          icon = bsicons::bs_icon("table"),
          DT::DTOutput(ns("stats"))
        )
      )
    )
  )
}

mod_distribution_server <- function(id, cohort, meta) {
  shiny::moduleServer(id, function(input, output, session) {
    # drugs of the cohort, restricted to the selected biological processes
    drug_levels <- shiny::reactive({
      d <- cohort()
      if (length(input$processes)) {
        d <- dplyr::filter(d, .data$biological_processes %in% input$processes)
      }
      levels(droplevels(d$drug_name))
    })

    # choices depend on the cohort; keep the current selection where possible
    shiny::observe({
      f <- cohort()
      drugs <- drug_levels()
      current <- shiny::isolate(input$drugs)
      selected <- if (length(current)) {
        intersect(current, drugs)
      } else {
        drugs # default: all drugs, limited by "Show at most"
      }
      shiny::updateSelectizeInput(
        session,
        "drugs",
        choices = drugs,
        selected = selected,
        server = TRUE
      )
      processes <- levels(droplevels(f$biological_processes))
      shiny::updateSelectizeInput(
        session,
        "processes",
        choices = processes,
        selected = intersect(shiny::isolate(input$processes), processes)
      )
      shiny::updateSelectizeInput(
        session,
        "highlight",
        choices = sample_choices(f),
        selected = intersect(
          shiny::isolate(input$highlight),
          as.character(f$sid)
        ),
        server = TRUE
      )
    }) |>
      shiny::bindEvent(cohort())

    shiny::observe({
      shiny::updateSelectizeInput(
        session,
        "drugs",
        choices = drug_levels(),
        selected = drug_levels(),
        server = TRUE
      )
    }) |>
      shiny::bindEvent(
        input$drugs_all,
        input$processes,
        ignoreNULL = FALSE,
        ignoreInit = TRUE
      )

    # the palette follows "Color by": named palette, else continuous/discrete
    palette <- follow_input(
      input,
      "palette",
      trigger = shiny::reactive(input$color),
      value = \() default_palette(input$color),
      update = \(v) shiny::updateSelectInput(session, "palette", selected = v)
    )
    highlight_palette_input <- follow_input(
      input,
      "highlight_palette",
      trigger = shiny::reactive(input$highlight_color),
      value = \() default_palette(input$highlight_color),
      update = \(v) {
        shiny::updateSelectInput(session, "highlight_palette", selected = v)
      }
    )

    shiny::observe({
      shiny::updateSelectizeInput(
        session,
        "drugs",
        choices = drug_levels(),
        selected = character(),
        server = TRUE
      )
    }) |>
      shiny::bindEvent(input$drugs_clear)

    # the slider spans all drugs of the cohort; the plot shows
    # min(n, number of selected drugs)
    shiny::observe({
      shiny::updateSliderInput(
        session,
        "n_drugs",
        max = max(length(drug_levels()), 1)
      )
    }) |>
      shiny::bindEvent(drug_levels())

    shiny::observe({
      shiny::req(input$x)
      lv <- levels(droplevels(cohort()[[input$x]]))
      # keep the reference group if the new cohort still has it
      current <- shiny::isolate(input$reference)
      shiny::updateSelectInput(
        session,
        "reference",
        choices = lv,
        selected = if (isTRUE(current %in% lv)) current else lv[1]
      )
    }) |>
      shiny::bindEvent(cohort(), input$x)

    # sorting follows the metric unless drugs are sorted by name
    sort_by <- follow_input(
      input,
      "sort_by",
      trigger = shiny::reactive(input$metric),
      value = \() if (!identical(sort_by(), "drug_name")) input$metric,
      update = \(v) shiny::updateSelectInput(session, "sort_by", selected = v)
    )

    group_mode <- shiny::reactive(input$mode == "groups")

    # median over the highlighted samples only if there are any
    sort_samples <- shiny::reactive({
      if (
        identical(input$sort_samples, "highlighted") && length(input$highlight)
      ) {
        "highlighted"
      } else {
        "cohort"
      }
    })

    comparisons <- shiny::reactive({
      if (!group_mode() || input$comparisons == "none") {
        return(NULL)
      }
      if (input$comparisons == "all") {
        return("all")
      }
      shiny::req(input$reference)
      lv <- levels(droplevels(cohort()[[input$x]]))
      purrr::map(setdiff(lv, input$reference), \(l) c(input$reference, l))
    })

    selection <- shiny::reactive({
      shiny::validate(
        shiny::need(nrow(cohort()) > 0, "No samples match the cohort filters."),
        shiny::need(length(input$drugs) > 0, "Select at least one drug.")
      )
      d <- cohort() |> dplyr::filter(.data$drug_name %in% input$drugs)
      # drugs tested in few samples are not shown
      min_n <- input$min_n
      if (
        is.numeric(min_n) && length(min_n) == 1 && !is.na(min_n) && min_n > 1
      ) {
        eligible <- d |>
          dplyr::filter(!is.na(.data[[input$metric]])) |>
          dplyr::count(.data$drug_name) |>
          dplyr::filter(.data$n >= min_n) |>
          dplyr::pull(.data$drug_name)
        shiny::validate(shiny::need(
          length(eligible) > 0,
          sprintf("No selected drug was tested in at least %d samples.", min_n)
        ))
        d <- dplyr::filter(d, .data$drug_name %in% eligible)
      }
      d
    })

    n_eligible <- shiny::reactive(dplyr::n_distinct(selection()$drug_name))

    # group comparisons of all selected drugs
    stats_all <- shiny::reactive({
      cmp <- comparisons()
      if (is.null(cmp)) {
        return(NULL)
      }
      compare_groups(
        selection(),
        x = !!rlang::sym(input$x),
        metric = !!rlang::sym(input$metric),
        comparisons = if (identical(cmp, "all")) NULL else cmp,
        test = input$test,
        unit = input$unit,
        padj_method = input$padj
      )
    }) |>
      shiny::bindCache(
        meta()$pin_version,
        cohort()$sid,
        input$drugs,
        input$min_n,
        input$x,
        input$metric,
        comparisons(),
        input$test,
        input$unit,
        input$padj
      )

    # drugs shown between groups: strongest difference first
    group_drugs <- shiny::reactive({
      n <- input$n_groups %||% 6
      s <- stats_all()
      if (is.null(s) || nrow(s) == 0) {
        return(utils::head(input$drugs, n))
      }
      s |>
        dplyr::group_by(.data$drug_name) |>
        dplyr::summarise(
          p = suppressWarnings(min(.data$adj_p_value, na.rm = TRUE))
        ) |>
        dplyr::arrange(.data$p) |>
        dplyr::pull(.data$drug_name) |>
        utils::head(n)
    })

    stats <- shiny::reactive({
      s <- stats_all()
      if (is.null(s)) {
        return(NULL)
      }
      dplyr::filter(s, .data$drug_name %in% group_drugs())
    })

    n_shown <- shiny::reactive({
      if (group_mode()) {
        length(group_drugs())
      } else {
        min(n_eligible(), input$n_drugs %||% 30)
      }
    })

    # highlighted samples: own color mapping, or follow "Color by"
    highlight_fill <- shiny::reactive({
      if (nzchar(input$highlight_color %||% "")) {
        rlang::sym(input$highlight_color)
      }
    })
    highlight_palette <- shiny::reactive({
      if (nzchar(input$highlight_color %||% "")) highlight_palette_input()
    })

    plot <- shiny::reactive({
      highlight <- as.integer(input$highlight)
      color <- if (nzchar(input$color)) {
        rlang::sym(input$color)
      } else if (group_mode()) {
        rlang::sym(input$x)
      }
      if (group_mode()) {
        plot_distribution(
          selection() |> dplyr::filter(.data$drug_name %in% group_drugs()),
          .point_mask = sid %in% !!highlight,
          x = !!rlang::sym(input$x),
          metric = !!rlang::sym(input$metric),
          color_fill = !!color,
          palette = palette(),
          highlight_fill = !!highlight_fill(),
          highlight_palette = highlight_palette(),
          selected_labels = !!(if (isTRUE(input$labels)) TRUE),
          add_boxplot = input$boxplot,
          stats = stats(),
          hide_ns = !isTRUE(input$show_ns),
          panel_height = panel_height(fig()$height, length(group_drugs())),
          base_size = fig()$font,
          base_family = fig()$family
        )
      } else {
        plot_distribution(
          selection(),
          .point_mask = sid %in% !!highlight,
          metric = !!rlang::sym(input$metric),
          color_fill = !!color,
          palette = palette(),
          highlight_fill = !!highlight_fill(),
          highlight_palette = highlight_palette(),
          selected_labels = !!(if (isTRUE(input$labels)) TRUE),
          add_boxplot = input$boxplot,
          add_line = length(highlight) > 0,
          sort_by = !!rlang::sym(sort_by() %||% input$metric),
          n_levels = n_shown(),
          decreasing = identical(input$order, "desc"),
          sort_samples = sort_samples(),
          base_size = fig()$font,
          base_family = fig()$family
        )
      }
    })

    plot_size <- shiny::reactive({
      n <- n_shown()
      if (group_mode()) {
        # up to three drugs per row, about 7 x 4 in for six panels
        list(
          width = 2 * min(n, 3) + 1,
          height = 2 * ceiling(n / 3),
          font = 10
        )
      } else {
        # 8 x 3 in up to ~30 drugs, wider beyond so labels do not overlap
        list(width = min(max(8, 0.25 * n), 16), height = 3, font = 10)
      }
    })
    fig <- figure_size(input, plot_size)

    output$title <- shiny::renderText(quiet({
      if (group_mode()) {
        sprintf(
          "%s by %s",
          column_label(input$metric),
          tolower(column_label(input$x))
        )
      } else {
        by <- sort_by() %||% input$metric
        sprintf(
          "%s \u00b7 %d drugs by %s, %s",
          column_label(input$metric),
          n_shown(),
          if (by == "drug_name") {
            "name"
          } else {
            paste(
              c(
                "median",
                column_label(by),
                if (sort_samples() == "highlighted") "of selected samples"
              ),
              collapse = " "
            )
          },
          if (identical(input$order, "desc")) "descending" else "ascending"
        )
      }
    }))

    output$plot <- ggiraph::renderGirafe({
      size <- fig()
      # publication theme on screen, as in the downloads
      as_girafe(plot(), width = size$width, height = size$height)
    })

    output$summary <- shiny::renderUI(quiet({
      d <- selection()
      kpis <- list(
        Samples = dplyr::n_distinct(d$sid),
        Patients = dplyr::n_distinct(d$pid),
        Drugs = list(
          n_shown(),
          sprintf(
            "of %d with \u2265 %s samples, %d selected",
            n_eligible(),
            input$min_n %||% 1,
            length(input$drugs)
          )
        )
      )
      s <- stats_all()
      if (group_mode() && !is.null(s) && nrow(s) > 0) {
        kpis$Significant <- list(
          sum(s$adj_p_value < 0.05, na.rm = TRUE),
          sprintf("of %d comparisons", nrow(s))
        )
      }
      rlang::exec(kpi_line, !!!kpis)
    }))

    output$stats <- DT::renderDT(quiet({
      s <- stats_all()
      shiny::validate(shiny::need(
        !is.null(s) && nrow(s) > 0,
        "No comparisons."
      ))
      center <- center_label(s$statistic[1])
      s |>
        add_drug_annotations(cohort()) |>
        dplyr::relocate("biological_processes", .after = "drug_name") |>
        dplyr::arrange(.data$adj_p_value) |>
        dplyr::select(-"statistic") |>
        dplyr::rename(
          Drug = "drug_name",
          Process = "biological_processes",
          `Group 1` = "group1",
          `Group 2` = "group2",
          "{center} 1" := "center1",
          "{center} 2" := "center2",
          p = "p_value",
          `adj. p` = "adj_p_value",
          ` ` = "p_signif"
        ) |>
        stats_table()
    }))

    # CSV: the comparisons in the group view, else the plotted values
    export <- shiny::reactive({
      s <- stats_all()
      if (group_mode() && !is.null(s) && nrow(s) > 0) {
        center <- s$statistic[1]
        return(
          s |>
            dplyr::select(-"statistic") |>
            dplyr::rename(
              "{center}1" := "center1",
              "{center}2" := "center2"
            ) |>
            add_drug_annotations(cohort()) |>
            dplyr::mutate(
              biological_processes = dplyr::na_if(
                as.character(.data$biological_processes),
                NA_LEVEL
              ),
              feature = input$x,
              metric = input$metric,
              .after = "drug_name"
            ) |>
            dplyr::relocate("biological_processes", .after = "drug_name") |>
            dplyr::arrange(.data$adj_p_value)
        )
      }
      drugs <- levels(plot()$data$drug_name) %||% group_drugs()
      selection() |>
        dplyr::filter(.data$drug_name %in% drugs) |>
        dplyr::arrange(
          match(.data$drug_name, drugs),
          .data[[input$metric]]
        ) |>
        export_features(highlight = as.integer(input$highlight))
    })

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "distribution",
      table = export,
      size = fig
    )
  })
}

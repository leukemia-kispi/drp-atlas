#' Volcano page
#'
#' @description
#' Two groups of samples, each defined by any combination of metadata
#' features (levels within a feature are combined with OR, features with
#' AND), compared drug by drug with [plot_volcano()]. Clicking a drug shows
#' its distribution in both groups.
#'
#' @param id Module id
#' @param cohort Reactive returning the filtered feature table
#' @param meta Reactive returning the dataset version row
#' @param debounce_ms Delay before a changed group definition is applied (0
#'   disables)
#' @noRd
mod_volcano_ui <- function(id) {
  ns <- shiny::NS(id)
  bslib::layout_sidebar(
    fillable = TRUE,
    border = FALSE,
    bg = "transparent",
    fg = "#1d1d1f",
    class = "page-layout",
    sidebar = bslib::sidebar(
      width = 300,
      class = "page-sidebar",
      group_builder_ui(ns, "g1", "Group 1", "#C25539"),
      group_builder_ui(ns, "g2", "Group 2", "#694A82"),
      shiny::selectInput(ns("metric"), "Metric", choices = metric_choices()),
      bslib::accordion(
        open = FALSE,
        class = "options-accordion",
        bslib::accordion_panel(
          "Options",
          icon = bsicons::bs_icon("sliders"),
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
          ),
          figure_inputs(ns)
        )
      )
    ),
    bslib::layout_columns(
      col_widths = c(8, 4),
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
        ),
        bslib::card_footer("Click a drug to inspect its distribution.")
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
    bslib::accordion(
      open = FALSE,
      class = "stats-accordion",
      bslib::accordion_panel(
        "Group 1 vs group 2 per drug",
        icon = bsicons::bs_icon("table"),
        DT::DTOutput(ns("stats"))
      )
    )
  )
}


#' Inputs defining one group: one multi-select per metadata feature
#' @noRd
group_builder_ui <- function(ns, prefix, title, color) {
  shiny::div(
    class = "group-builder",
    shiny::div(
      class = "group-title",
      shiny::span(class = "group-dot", style = sprintf("background:%s", color)),
      title,
      shiny::textOutput(ns(paste0(prefix, "_n")), inline = TRUE)
    ),
    purrr::map(META_COLUMNS, \(col) {
      shiny::selectizeInput(
        ns(paste0(prefix, "_", col)),
        META_LABELS[[col]],
        choices = NULL,
        multiple = TRUE,
        options = list(placeholder = "Any", plugins = list("remove_button"))
      )
    })
  )
}


#' Samples matching a group definition
#'
#' @param samples Result of [sample_table()]
#' @param criteria Named list of selected levels per metadata column; empty
#'   entries match any level
#' @return Integer vector of sample ids
#' @noRd
group_samples <- function(samples, criteria) {
  keep <- rep(TRUE, nrow(samples))
  for (col in names(criteria)) {
    if (length(criteria[[col]]) > 0) {
      keep <- keep & samples[[col]] %in% criteria[[col]]
    }
  }
  samples$sid[keep]
}


#' Short label of a group definition, e.g. "T-ALL, 1st relapse"
#' @noRd
group_label <- function(criteria) {
  parts <- purrr::compact(purrr::map(criteria, \(x) {
    if (length(x)) paste(x, collapse = " + ")
  }))
  if (length(parts) == 0) "All samples" else paste(parts, collapse = " \u00b7 ")
}


mod_volcano_server <- function(id, cohort, meta, debounce_ms = 400) {
  shiny::moduleServer(id, function(input, output, session) {
    samples <- shiny::reactive(sample_table(cohort()))

    # choices follow the cohort; keep current selections, default to the
    # two most frequent diagnoses
    shiny::observe({
      s <- samples()
      for (prefix in c("g1", "g2")) {
        for (col in META_COLUMNS) {
          id <- paste0(prefix, "_", col)
          lv <- levels(droplevels(s[[col]]))
          current <- intersect(shiny::isolate(input[[id]]), lv)
          if (is.null(shiny::isolate(input[[id]])) && col == "diagnosis") {
            current <- lv[if (prefix == "g1") 1 else 2]
          }
          shiny::updateSelectizeInput(
            session,
            id,
            choices = lv,
            selected = current
          )
        }
      }
    }) |>
      shiny::bindEvent(samples())

    criteria <- function(prefix) {
      stats::setNames(
        purrr::map(META_COLUMNS, \(col) input[[paste0(prefix, "_", col)]]),
        META_COLUMNS
      )
    }

    # a group is often built from several values: compare once the
    # selection pauses, not after every value
    definitions <- shiny::reactive(list(
      g1 = criteria("g1"),
      g2 = criteria("g2")
    ))
    if (debounce_ms > 0) {
      definitions <- shiny::debounce(definitions, debounce_ms)
    }

    groups <- shiny::reactive({
      c1 <- definitions()$g1
      c2 <- definitions()$g2
      shiny::validate(
        shiny::need(
          any(lengths(c1) > 0),
          "Define group 1 with at least one feature."
        ),
        shiny::need(
          any(lengths(c2) > 0),
          "Define group 2 with at least one feature."
        ),
        shiny::need(!identical(c1, c2), "Groups 1 and 2 are identical.")
      )
      s <- samples()
      sids1 <- group_samples(s, c1)
      # samples matching both definitions stay in group 1
      sids2 <- setdiff(group_samples(s, c2), sids1)
      shiny::validate(
        shiny::need(length(sids1) >= 2, "Group 1 has fewer than 2 samples."),
        shiny::need(
          length(sids2) >= 2,
          "Group 2 has fewer than 2 samples (after removing samples in group 1)."
        )
      )
      list(
        sids1 = sids1,
        sids2 = sids2,
        overlap = length(intersect(sids1, group_samples(s, c2))),
        label1 = group_label(c1),
        label2 = group_label(c2)
      )
    })

    output$g1_n <- shiny::renderText({
      sprintf("%d samples", length(group_samples(samples(), criteria("g1"))))
    })
    output$g2_n <- shiny::renderText({
      sprintf("%d samples", length(group_samples(samples(), criteria("g2"))))
    })

    stats <- shiny::reactive({
      g <- groups()
      differential_response(
        cohort(),
        .group1 = sid %in% !!g$sids1,
        .group2 = sid %in% !!g$sids2,
        metric = !!rlang::sym(input$metric),
        test = input$test,
        padj_method = input$padj,
        unit = input$unit,
        sig_level = input$sig,
        log2fc_level = input$fc
      ) |>
        add_drug_annotations(cohort())
    }) |>
      shiny::bindCache(
        meta()$pin_version,
        groups()$sids1,
        groups()$sids2,
        input$metric,
        input$test,
        input$padj,
        input$unit,
        input$sig,
        input$fc
      )

    output$summary <- shiny::renderUI({
      g <- quiet(groups())
      st <- quiet(stats())
      kpi_line(
        `Group 1` = list(
          length(g$sids1),
          if (g$overlap > 0) {
            sprintf("samples, %d shared", g$overlap)
          } else {
            "samples"
          }
        ),
        `Group 2` = list(length(g$sids2), "samples"),
        `Drugs tested` = nrow(st),
        `More sensitive` = sum(st$sensitivity == "more sensitive"),
        `Less sensitive` = sum(st$sensitivity == "less sensitive")
      )
    })

    title <- shiny::reactive({
      g <- groups()
      sprintf("%s vs %s", g$label1, g$label2)
    })
    output$title <- shiny::renderText(quiet(title()))

    plot <- shiny::reactive({
      shiny::validate(shiny::need(
        nrow(stats()) > 0,
        "No drug could be tested for these groups."
      ))
      plot_volcano(
        base_size = fig()$font,
        base_family = fig()$family,
        cohort(),
        stats = stats(),
        unit = input$unit,
        padj_method = input$padj,
        sig_level = input$sig,
        log2fc_level = input$fc,
        title = title()
      )
    })

    fig <- figure_size(input, shiny::reactive(list(width = 6, height = 4)))

    output$plot <- ggiraph::renderGirafe(as_girafe(
      plot() + theme_app(),
      width = fig()$width,
      height = fig()$height,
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
      quiet(selected_drug())
    ))

    output$drug_plot <- ggiraph::renderGirafe({
      g <- quiet(groups())
      drug <- quiet(selected_drug())
      labels <- c("Group 1", "Group 2")
      data <- cohort() |>
        dplyr::filter(.data$drug_name == drug) |>
        dplyr::mutate(
          group = dplyr::case_when(
            .data$sid %in% g$sids1 ~ labels[1],
            .data$sid %in% g$sids2 ~ labels[2]
          ),
          group = factor(.data$group, levels = labels)
        ) |>
        dplyr::filter(!is.na(.data$group))
      # the bracket shows the drug's test from the table, adjusted p included
      row <- quiet(stats())
      row <- row[row$drug_name == drug, ]
      panel_stats <- tibble::tibble(
        drug_name = drug,
        group1 = labels[1],
        group2 = labels[2],
        n1 = row$n1,
        n2 = row$n2,
        p_value = row$p_value,
        adj_p_value = row$adj_p_value,
        p_signif = signif_stars(row$adj_p_value)
      )
      p <- plot_distribution(
        data,
        x = group,
        metric = !!rlang::sym(input$metric),
        color_fill = group,
        palette = c("#C25539", "#694A82"),
        stats = panel_stats,
        panel_height = panel_height(4, 1),
        base_family = fig()$family
      ) +
        theme_app() +
        ggplot2::theme(legend.position = "none")
      as_girafe(p, width = 3, height = 4)
    })

    output$stats <- DT::renderDT({
      st <- quiet(stats())
      center <- center_label(st$statistic[1])
      st |>
        dplyr::mutate(p_signif = signif_stars(.data$adj_p_value)) |>
        dplyr::select(
          Drug = "drug_name",
          Process = "biological_processes",
          n1 = "n1",
          n2 = "n2",
          "{center} 1" := "center1",
          "{center} 2" := "center2",
          Effect = "effect",
          p = "p_value",
          `adj. p` = "adj_p_value",
          ` ` = "p_signif",
          Call = "sensitivity"
        ) |>
        stats_table()
    })

    # CSV: drpr column names, the summaries and effect named after their type
    export <- shiny::reactive({
      st <- stats()
      g <- groups()
      center <- st$statistic[1]
      effect <- if (st$effect_type[1] == "log2FC") {
        "log2fc"
      } else {
        paste0(center, "_diff")
      }
      st |>
        dplyr::transmute(
          .data$drug_name,
          biological_processes = dplyr::na_if(
            as.character(.data$biological_processes),
            NA_LEVEL
          ),
          metric = input$metric,
          group1 = g$label1,
          group2 = g$label2,
          .data$n1,
          .data$n2,
          "{center}1" := .data$center1,
          "{center}2" := .data$center2,
          "{effect}" := .data$effect,
          .data$p_value,
          .data$adj_p_value,
          sensitivity = as.character(.data$sensitivity)
        )
    })

    register_downloads(
      output,
      plot = plot,
      meta = meta,
      prefix = "volcano",
      table = export,
      size = fig
    )
  })
}

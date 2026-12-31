################################################################################
##
## [ PROJ ] < Teacher Match SEM >
## [ FILE ] < diagrams.R >
## [ AUTH ] < Jeffrey Yo >
## [ INIT ] < 12/30/26 >
##
################################################################################

#Goal: This file draws the path diagrams in the article from the saved results.
#Ovals are latent factors and boxes are measured variables. Load
#R/report_helpers.R first.

################################################################################

## -----------------------------------------------------------------------------
## Part 1 - Drawing Helpers
## -----------------------------------------------------------------------------

line_color <- "#263445"
quiet_color <- "#8fa3ba"
fill_color <- "#eff2f5"

indicator_names <- c(expect = "Expectations", efficacy = "Self-efficacy",
                     respons = "Collective responsibility", identity = "Identity",
                     utility = "Utility", selfeff = "Self-efficacy", interest = "Interest",
                     belonging = "School belonging", school_engage = "School engagement",
                     homework = "Homework")
name_indicator <- function(x) unname(indicator_names[sub("^(math|sci)_", "", x)])

#format a standardized coefficient, such as .82
fmt_std <- function(x) sub("0\\.", ".", fmt_num(x))

#outline of each oval, for geom_polygon
oval_outline <- function(nodes) {
  angle <- seq(0, 2 * pi, length.out = 61)
  bind_rows(lapply(seq_len(nrow(nodes)), function(i) {
    tibble(panel = nodes$panel[i], id = paste(nodes$panel[i], nodes$node[i]),
           x = nodes$x[i] + nodes$w[i] / 2 * cos(angle),
           y = nodes$y[i] + nodes$h[i] / 2 * sin(angle))
  }))
}

#draw ovals, boxes, and their labels
draw_nodes <- function(nodes) {
  ovals <- nodes[nodes$latent, ]
  boxes <- nodes[!nodes$latent, ]
  list(
    geom_polygon(data = oval_outline(ovals), aes(x, y, group = id),
                 fill = fill_color, colour = line_color),
    geom_rect(data = boxes, aes(xmin = x - w / 2, xmax = x + w / 2,
                                ymin = y - h / 2, ymax = y + h / 2),
              fill = "white", colour = line_color),
    geom_text(data = nodes, aes(x, y, label = label), size = 3.5, lineheight = 0.95))
}

theme_diagram <- function() {
  theme_void(base_size = 12) +
    theme(strip.text = element_text(face = "bold", hjust = 0, margin = margin(b = 6)),
          panel.spacing = unit(1.5, "lines"), plot.margin = margin(4, 4, 4, 4))
}

## -----------------------------------------------------------------------------
## Part 2 - Measurement Model
## -----------------------------------------------------------------------------

#draw the factors and their indicators for the two models of one type
#("teacher" or "student")
plot_measurement <- function(type) {
  models <- paste0(type, c("_math", "_science"))
  factor_names <- c(teacher = "Teacher\nfactors", perceptions = "Perceptions",
                    engagement = "Engagement")

  #stack the indicators, with a gap between factors
  indicators <- loadings %>%
    filter(model %in% models) %>%
    group_by(model) %>%
    mutate(y = -(row_number() + 0.6 * (match(factor, unique(factor)) - 1))) %>%
    ungroup() %>%
    mutate(panel = name_model(model), node = indicator, label = sub("Collective ", "Collective\n", name_indicator(indicator)),
           x = 5.1, w = 2.3, h = 0.7, latent = FALSE)
  factors <- indicators %>%
    group_by(panel, factor) %>%
    summarise(y = mean(y), .groups = "drop") %>%
    mutate(node = factor, label = unname(factor_names[factor]),
           x = 1.6, w = 1.75, h = 1.1, latent = TRUE)

  #arrows from each factor to its indicators
  arrows <- indicators %>%
    left_join(factors %>% select(panel, factor, y_factor = y), by = c("panel", "factor")) %>%
    mutate(xstart = 1.6 + 1.75 / 2, xend = x - w / 2,
           #place each number partway along its arrow
           xlab = xstart + 0.66 * (xend - xstart),
           ylab = y_factor + 0.66 * (y - y_factor))

  plot <- ggplot() +
    geom_segment(data = arrows, aes(xstart, y_factor, xend = xend, yend = y),
                 colour = "grey45", arrow = arrow(length = unit(0.15, "cm"), type = "closed")) +
    geom_label(data = arrows, aes(xlab, ylab, label = fmt_std(loading)), size = 3.3,
               label.size = 0, label.padding = unit(0.1, "lines"))

  if (type == "student") {
    #curve between the factors, and between the utility and interest errors
    curves <- correlations %>%
      filter(model %in% models) %>%
      mutate(panel = name_model(model))
    between <- curves %>% filter(lhs == "perceptions")
    errors <- curves %>% filter(lhs != "perceptions")
    y1 <- factors$y[factors$factor == "perceptions"][1]
    y2 <- factors$y[factors$factor == "engagement"][1]
    u <- indicators$y[grepl("utility", indicators$node)][1]
    v <- indicators$y[grepl("interest", indicators$node)][1]
    both <- arrow(length = unit(0.15, "cm"), type = "closed", ends = "both")
    plot <- plot +
      geom_curve(data = between, aes(x = 0.85, xend = 0.85), y = y1 - 0.3, yend = y2 + 0.3,
                 curvature = 0.35, colour = "grey45", arrow = both) +
      geom_label(data = between, aes(label = fmt_std(correlation)), x = 0.33,
                 y = (y1 + y2) / 2, size = 3.3, label.size = 0) +
      geom_curve(data = errors, aes(x = 6.25, xend = 6.25), y = u, yend = v,
                 curvature = -0.35, colour = "grey45", arrow = both) +
      geom_label(data = errors, aes(label = fmt_std(correlation)), x = 6.62,
                 y = (u + v) / 2, size = 3.3, label.size = 0)
  }

  columns <- c("panel", "node", "label", "x", "y", "w", "h", "latent")
  plot +
    draw_nodes(bind_rows(indicators[columns], factors[columns])) +
    facet_wrap(~panel) +
    coord_cartesian(xlim = c(if (type == "student") 0 else 0.6, 6.9), clip = "off") +
    theme_diagram()
}

## -----------------------------------------------------------------------------
## Part 3 - Structural Model
## -----------------------------------------------------------------------------

#draw the four structural models with standardized coefficients
plot_structural <- function(which_version = "weighted") {
  nodes <- bind_rows(lapply(names(model_names), function(m) {
    subject <- if (grepl("math", m)) "Math" else "Science"
    ends <- tibble(node = c("match", "gpa"), x = c(1, 7), y = 0,
                   label = c("Same-race\nteacher", paste0(subject, "\nGPA")),
                   w = 1.5, h = 0.9, latent = FALSE)
    mediators <- if (startsWith(m, "teacher")) {
      tibble(node = "m1", x = 4, y = 1.5, label = "Teacher\nfactors")
    } else {
      tibble(node = c("m1", "m2"), x = 4, y = c(1.5, -1.5),
             label = c("Perceptions", "Engagement"))
    }
    bind_rows(ends, mutate(mediators, w = 1.9, h = 0.95, latent = TRUE)) %>%
      mutate(model = m)
  })) %>%
    mutate(panel = name_model(model))

  #where each path starts and ends, and where its number goes
  routes <- tibble(
    param = c("direct", "a1", "b1", "a2", "b2"),
    x = c(1.75, 1.45, 4.85, 1.45, 4.85), y = c(0, 0.45, 1.28, -0.45, -1.28),
    xend = c(6.25, 3.15, 6.55, 3.15, 6.55), yend = c(0, 1.28, 0.45, -1.28, -0.45),
    xlab = c(4, 1.95, 6.05, 1.95, 6.05), ylab = c(0.25, 1.12, 1.12, -1.12, -1.12))
  paths <- sem %>%
    filter(version == which_version, param %in% routes$param) %>%
    left_join(routes, by = "param") %>%
    mutate(panel = name_model(model),
           significant = factor(ifelse(p < .05, "p < .05", "Not significant"),
                                c("p < .05", "Not significant")),
           label = paste0(fmt_std(std), ifelse(p < .01, "**", ifelse(p < .05, "*", ""))))

  ggplot() +
    geom_segment(data = paths, aes(x, y, xend = xend, yend = yend, colour = significant,
                                   linetype = significant),
                 arrow = arrow(length = unit(0.18, "cm"), type = "closed")) +
    geom_text(data = paths, aes(xlab, ylab, label = label), size = 3.6) +
    draw_nodes(nodes) +
    facet_wrap(~panel, ncol = 2) +
    scale_colour_manual(values = c("p < .05" = line_color, "Not significant" = quiet_color)) +
    scale_linetype_manual(values = c("p < .05" = "solid", "Not significant" = "dashed")) +
    labs(colour = NULL, linetype = NULL) +
    coord_cartesian(xlim = c(0.1, 7.9), ylim = c(-2.05, 2.05)) +
    theme_diagram() +
    theme(legend.position = "top", legend.justification = "left")
}

## -----------------------------------------------------------------------------
## END SCRIPT
## -----------------------------------------------------------------------------

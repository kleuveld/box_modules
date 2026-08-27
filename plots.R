# add options('box.path' = "C:/path/to/parent/") to ~/.Rprofile and
# call this file with: box::use(box_modules/plots)

stacked_bar_plot <- function(df, fill, by, textsize = 20, 
                             legendposition = "bottom", legendrows = 2,
                             labs = NULL) {

  # takes a dataframe and two categorical variables (fill and by)
  # outputs a plot stacked bar chart, where:
  # the by variables will be on the y-axis
  # the x-axis will be counts of the fill variable
  # the plot will include counts of the fill variables
  # to include counts of the by variable, use count_label

  # import packages
  box::use(r/core[...])  
  box::use(dplyr[...])
  box::use(ggplot2[...])
  #box::use(extrafont[...])
  
  # outputs a stacked bar chart
  df %>%
    ggplot(aes(y = {{ by }}, fill = {{ fill }})) +
    geom_bar(position = position_fill(reverse = TRUE)) +
    geom_text(stat = "count", 
              aes(label = after_stat(count)), 
              position = position_fill(vjust = 0.5, reverse = TRUE), 
              color = "white") +
    scale_x_continuous(labels = scales::percent_format()) +
    theme(text = element_text(size = textsize)) +
    theme(legend.position=legendposition) +
    guides(fill = guide_legend(nrow = legendrows, title.position="top", title.hjust = 0.5)) +
    labs(title = "", fill = "", x = "", y = "") +
    labs(!!!labs)
  
}

.generate_colors <- function(df, fill, by){
  # this function creates a vector of colors aligned so that
  # geom_text will be black where needed, and white otherwise.
  # this for accessibility reasons.

  # currently only used in stacked_bar_plot_wur()

  # import packages
  box::use(r/core[...])  
  box::use(dplyr[...])


      
  # map the colors to the values of fill
  colors <-
     df %>%
     distinct( {{ fill }} ) %>%
     mutate(
       position = row_number( {{ fill }} ),
       # the second and third color of the palette require black
       text_color = if_else(position %in% 2:3, "black", "white") 
     ) %>%
     ungroup()  
 
 # Then, map the fill/color combinations to each of the cells 
 # (unique combinations of fill and by),
 # making sure they have the same order geom_text
 df %>%
   distinct({{ by }}, {{fill}}) %>%
   arrange({{by}} , {{fill}}) %>%
   left_join(colors, by = join_by( {{fill}} == {{fill}})) %>%
   pull(text_color)
}

# stacked_bar_plot_wur <- function(df, fill, by, textsize = 20, 
#                                  legendposition = "bottom",
#                                  legendrows = 2,
#                                  labs = NULL, 
#                                  count_size = 2,
#                                  count_color = .generate_colors({{df}},{{fill}},{{by}})) {

#   # This function creates a stacked bar chart in WUR house style
#   # takes a dataframe and two categorical variables (fill and by)
#   # outputs a plot stacked bar chart, where:
#   # the by variables will be on the y-axis
#   # the x-axis will be counts of the fill variable
#   # the plot will include counts of the fill variables
#   # to include counts of the by variable, use count_label

#   # import packages
#   box::use(r/core[...])  
#   box::use(dplyr[...])
#   box::use(ggplot2[...])
#   box::use(extrafont[...])
#   box::use(ggthemewur[...])

#   # import verdana
#   if (!"Verdana" %in% fonts()){
#     font_import(pattern = "Verdana", prompt = FALSE)
#   }

#   # register it
#     loadfonts(device = "win", quiet = TRUE)
#     loadfonts(device = "pdf", quiet = TRUE)  # For PDF output support, if needed
#     loadfonts(device = "postscript", quiet = TRUE)  # For PDF device support
  
 
#   df %>%
#     # plot
#     ggplot(aes(y = {{ by }}, fill = {{ fill }})) +
#      geom_bar(position = position_fill(reverse = TRUE)) +
#      theme_wur() +
#      scale_fill_wur_discrete() +
     
#      geom_text(stat = "count", 
#                aes(label = after_stat(count)), 
#                position = position_fill(vjust = 0.5, reverse = TRUE),
#                color = count_color ,
#                size = count_size, family = "Verdana"
               
#      ) +
#      scale_color_identity() +
#      scale_x_continuous(labels = scales::percent_format()) +
#      theme(text = element_text(size = textsize)) +
#      theme(legend.position=legendposition) +
#      guides(fill = guide_legend(nrow = legendrows, 
#                                 title.position="top", 
#                                 title.hjust = 0.5)) +
#      labs(title = "", fill = "", x = "", y = "") +
#      labs(!!!labs)

#  }


box::use(
  gg = ggplot2,
  rlang[as_name, as_label, list2]
)

palette_wur_primary <- c(
  "#FBF6E5",
  "#97C600",
  "#002B47",
  "#004D00"
)

palette_wur_secondary <- c(
  "#008A00",
  "#88C9E4",
  "#F47C00",
  "#661118",
  "#EECF00",
  "#FFAAAE"
)

wur_theme <- function() {
  gg$theme(
    text = gg$element_text(family = "Verdana", colour = palette_wur_primary[3]),
    plot.title.position = "plot",
    plot.title = gg$element_text(face = "bold"),
    panel.background = gg$element_rect(fill = palette_wur_primary[1], colour = NA),
    strip.background = gg$element_rect(fill = palette_wur_primary[1], colour = NA)
  )
}

pal_wur <- function(n) {
  rep(palette_wur_secondary, length.out = n)
}

scale_colour_wur <- function(...) {
  gg$discrete_scale(
    aesthetics = "colour",
    palette = pal_wur,
    ...
  )
}

get_labels <- function() {
  structure(list(), class = "auto_axis_labels")
}

label_or_name <- function(data, aes_quosure) {
  nm <- tryCatch(as_name(aes_quosure), error = function(e) NULL)
  if (!is.null(nm) && nm %in% names(data)) {
    lab <- attr(data[[nm]], "label", exact = TRUE)
    if (!is.null(lab) && nzchar(lab)) return(lab)
    return(nm)
  }
  as_label(aes_quosure)
}

ggplot_add.auto_axis_labels <- function(object, plot, object_name) {
  data <- plot$data
  if (is.null(data)) return(plot)

  get_aes <- function(aes_name) {
    if (!is.null(plot$mapping[[aes_name]])) return(plot$mapping[[aes_name]])
    for (ly in plot$layers) {
      if (!is.null(ly$mapping[[aes_name]])) return(ly$mapping[[aes_name]])
    }
    NULL
  }

  x_map <- get_aes("x")
  y_map <- get_aes("y")
  colour_map <- get_aes("colour")
  fill_map <- get_aes("fill")

  auto_x <- if (!is.null(x_map)) label_or_name(data, x_map) else gg$waiver()
  auto_y <- if (!is.null(y_map)) label_or_name(data, y_map) else gg$waiver()
  auto_colour <- if (!is.null(colour_map)) label_or_name(data, colour_map) else gg$waiver()
  auto_fill <- if (!is.null(fill_map)) label_or_name(data, fill_map) else gg$waiver()

  current <- plot$labels
  x_final <- if (!is.null(current$x)) current$x else auto_x
  y_final <- if (!is.null(current$y)) current$y else auto_y
  colour_final <- if (!is.null(current$colour)) current$colour else auto_colour
  fill_final <- if (!is.null(current$fill)) current$fill else auto_fill

  plot + gg$labs(
    x = x_final,
    y = y_final,
    colour = colour_final,
    fill = fill_final
  )
}



# Ensure S3 dispatch works from module namespace
registerS3method(
  "ggplot_add",
  "auto_axis_labels",
  ggplot_add.auto_axis_labels,
  envir = asNamespace("ggplot2")
)

box::export(
  stacked_bar_plot,
  stacked_bar_plot_wur,
  palette_wur_primary,
  palette_wur_secondary,
  wur_theme,
  scale_colour_wur,
  get_labels
)
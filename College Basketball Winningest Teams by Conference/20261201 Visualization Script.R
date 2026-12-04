# visualization to show the win-loss differential of various schools by conference
# added a for loop to cycle through each currently active conference during the 2025-2026 season 

library(ggplot2)
library(ggrepel)
library(showtext)
library(ggtext)
library(tidyverse)
library(ggpattern)
library(scales)
library(glue)

final_cbb <- read_rds('~/cleaned_cbb.rds')

latest_conferences <- final_cbb |>
  filter(season == max(season)) |>
  distinct(conference) |>
  arrange(conference) |>
  pull(conference)

for(v in latest_conferences){
  conference_selected <- v
  
  conference_selected_cbb_schools <- final_cbb |>
    filter(conference == conference_selected) |>
    filter(season == max(season)) |>
    pull(school_name)
  
  conference_selected_cbb <- final_cbb |>
    filter(school_name %in% conference_selected_cbb_schools)
  
  hatch_label <- paste('Before joining', conference_selected)
  
  hatch_key <- conference_selected_cbb |>
    slice(1) |>
    mutate(win_loss_diff = NA_real_,
           key_label = hatch_label)
  
  final_plot <- ggplot() +
    geom_bar(
      data = conference_selected_cbb |> filter(is.na(conference_titles)),
      mapping = aes(
        x = season,
        y = win_loss_diff
      ),
      color = 'white',
      fill = 'gray70',
      stat = 'identity',
      position = 'identity'
    ) +
    geom_bar(
      data = conference_selected_cbb |> filter(!is.na(conference_titles)),
      mapping = aes(
        x = season,
        y = win_loss_diff,
        fill = conference_titles
      ),
      color = 'white',
      stat = 'identity',
      position = 'identity'
    ) +
    scale_fill_manual(
      name = 'Conference titles won: ',
      values = c('Reg. Season' = '#fed976',
                 'Tournament'  = '#fc4e2a',
                 'Both'        = '#800026',
                 setNames('gray70', hatch_label)),
      limits = c('Reg. Season', 'Tournament', 'Both', hatch_label)
    ) +
    geom_bar_pattern(
      data = conference_selected_cbb |> filter(conference != conference_selected),
      mapping = aes(
        x = season,
        y = win_loss_diff
      ),
      #fill = 'gray70',
      stat = 'identity',
      position = 'identity',
      fill = NA,
      pattern_color = "white",
      pattern_fill = "white",
      pattern_angle = 135,
      pattern_density = 0.25,
      pattern_spacing = 0.025,
      pattern_key_scale_factor = 0.45,
      alpha = 0.35
    ) +
    geom_bar_pattern(
      data = hatch_key,
      mapping = aes(x = season, y = win_loss_diff, fill = key_label),
      stat = 'identity',
      position = 'identity',
      pattern_color = 'white',
      pattern_fill = 'white',
      pattern_angle = 135,
      pattern_density = 0.25,
      pattern_spacing = 0.025,
      pattern_key_scale_factor = 0.5,
      na.rm = TRUE,
      show.legend = TRUE
    ) +
    geom_bar(
      data = conference_selected_cbb |> filter(!is.na(conference_titles)),
      mapping = aes(
        x = season,
        y = win_loss_diff,
        #fill = conference_titles
      ),
      fill = NA,
      color = 'black',
      stat = 'identity',
      position = 'identity'
    ) +
    geom_hline(
      yintercept = 0,
      color= 'black'
    ) +
    facet_wrap(~school_name,
               scales = 'free_x',
               ncol = 4) +
    scale_y_continuous(
      labels = label_number(style_positive = "plus"),
      sec.axis = dup_axis(name = NULL),
      expand = expansion(mult = c(0.05, 0.05))
    ) +
    guides(
      fill = guide_legend(
        override.aes = list(pattern = c('none', 'none', 'none', 'stripe'))
      )
    ) +
    scale_x_continuous(
      limits = c(NA, 2027),
      breaks = seq(2000, 2020, by = 10)
    ) +
    coord_cartesian(xlim = c(1996, 2026 + 3), clip = 'off') +
    labs(
      title = glue("<b><span style='font-family:noto;font-size:36pt'>30 Years of MCBB Conference Titles in the {v}</span></b>"),
      subtitle = "<span style='font-family:noto;font-size:20pt'>Wins minus Losses and Conference Titles by School and Season, 1997-2026</span>",
      caption = 'Data: College-Basketball Reference | Visualization by Alex Elfering | Inspired by "History of the NFL" by Matt Chambers',
      y = ''
    ) +
    theme(legend.position = "top",
          axis.text.x = element_text(size = 9, color = 'gray50', family = 'ibm'),
          axis.text.y = element_text(size = 9, color = 'gray50', family = 'ibm'),
          #axis.text.y = element_blank(),
          axis.title.y.left = element_text(
            angle = 0,
            vjust = 0.5,
            hjust = 1,
            family = 'noto',
            size = 10,
            color = 'black',
            margin = margin(r = 8)
          ),
          axis.title.x = element_blank(),
          legend.title = element_text(size = 10, face = 'bold', color = 'black', family = 'noto'),
          legend.text = element_text(size = 9, color = 'black', family = 'noto'),
          plot.subtitle = ggtext::element_textbox_simple(lineheight = 1.2, margin = margin(t = 5, b = 15)),
          plot.title = ggtext::element_textbox_simple(lineheight = 1.2, margin = margin(b = 5)),        
          plot.caption = ggtext::element_textbox_simple(family = 'noto', size = 10, color = 'gray40',hjust = 0, margin = margin(t = 15)),
          plot.caption.position = 'plot',
          plot.margin = margin(r = 1, t = 1, b = 1, l = 1),
          plot.title.position = "plot",
          axis.line = element_blank(), axis.ticks = element_blank(),
          panel.background = element_blank(), panel.grid.minor = element_blank(),
          panel.grid.major = element_blank(),
          panel.grid.major.y = element_line(color = 'gray92', linetype = 'solid'),
          #panel.spacing = 5,
          strip.background = element_blank(),
          strip.text = element_markdown(family = 'noto', size = 10, face = 'bold'),
          panel.spacing = unit(1.5, "lines")
    )
  
  # since the Big Ten is the largest plot, I want the smaller charts to have the same size as the Big Ten charts
  n_cols        <- 4
  ref_rows      <- 5      
  ref_height    <- 18     
  header_height <- 2.2    
  row_height    <- (ref_height - header_height) / ref_rows
  
  n_rows      <- ceiling(length(conference_selected_cbb_schools) / n_cols)
  plot_height <- header_height + n_rows * row_height
  
  ggsave(plot = final_plot, glue('~/GitHub/Sports/College Basketball Winningest Teams by Conference/{v} conference titles won by cbb school.png'),width = 24, height = plot_height)
}
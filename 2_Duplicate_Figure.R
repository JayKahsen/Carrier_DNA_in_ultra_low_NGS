rm(list = ls())

get_script_dir <- function() {
  source_files <- vapply(sys.frames(), function(frame) {
    if (is.null(frame$ofile)) "" else as.character(frame$ofile)[1]
  }, character(1))
  source_files <- source_files[nzchar(source_files)]
  if (length(source_files)) return(dirname(normalizePath(tail(source_files, 1))))
  cmd_args <- commandArgs(trailingOnly = FALSE)
  file_arg <- grep("^--file=", cmd_args, value = TRUE)
  if (length(file_arg) > 0) {
    return(dirname(normalizePath(sub("^--file=", "", file_arg[1]))))
  }
  if (requireNamespace("rstudioapi", quietly = TRUE) && rstudioapi::isAvailable()) {
    return(dirname(normalizePath(rstudioapi::getSourceEditorContext()$path)))
  }
  getwd()
}

source(file.path(get_script_dir(), "_globalStuff.R"))

################################################################################
message("20 # SETUP")
################################################################################

#==============================================================================#
message("30 # Script description")
#==============================================================================#

script_title = "Zymo duplicates"
script_description = '
Creates the duplicate-rate plot used for the Zymo carrier-DNA analysis.
Loads duplicate metadata, fits the log-input regression,
and writes the Figure 5 duplicate outputs.
'

#==============================================================================#
message("60 # Plot settings")
#==============================================================================#

plot_height = 6.2
plot_width = 8.2
point_size = 3
point_width = 0.2
annotation_text_size = 5

if (!file.exists(wrangled_data_rds)) {
  stop("Missing wrangled data RDS. Run run_first_wrangle_data.R first.")
}

df2=readRDS(wrangled_data_rds)

#==============================================================================#
message("100 # Prepare duplicate analysis data")
#==============================================================================#

meta_new = df2 %>%
  select(sample_id, axis_name, facet_name, replicate_number) %>%
  mutate(
    sample_id_2 = sample_id,
    axis_name_2 = axis_name,
    facet_name_2 = facet_name,
    replicate_number_2 = replicate_number
  ) %>%
  select(sample_id_2, axis_name_2, facet_name_2, replicate_number_2) %>%
  distinct()

df_duplicates = read_excel("data_tables/Low input manuscript table of Duplicates.xlsx", sheet = "R Data") %>%
  mutate(axis_name = paste0(input_picograms, " pg")) %>%
  mutate(axis_name = factor(axis_name, levels = c("0.05 pg", "0.5 pg", "5 pg", "50 pg"))) %>%
  mutate(facet_name = "duplicates") %>%
  mutate(input_log10 = log10(input_picograms)) %>%
  mutate(sample_id_2 = sub("^2799-", "", sample_id)) %>%
  mutate(sample_id_2 = case_when(
    sample_id_2 == "2-L-50-04" ~ "2-L-5-04",
    sample_id_2 == "2-L-50-05" ~ "2-L-5-05",
    sample_id_2 == "2-L-50-06" ~ "2-L-5-06",
    TRUE ~ sample_id_2
  )) %>%
  left_join(meta_new) %>%
  mutate(facet_name_2 = factor(facet_name_2, levels = order_vector))

#==============================================================================#
message("180 # Fit duplicate regression")
#==============================================================================#

df_models = df_duplicates %>%
  group_by(facet_name) %>%
  group_modify(~ tibble(
    model_type = c("linear", "log10"),
    model = list(
      lm(percent_dups ~ input_picograms, data = .x),
      lm(percent_dups ~ input_log10, data = .x)
    )
  ))

df_annotate = df_models %>%
  mutate(
    tidy_model = map(model, tidy),
    glance_model = map(model, glance)
  ) %>%
  unnest(glance_model) %>%
  mutate(
    intercept = map_dbl(tidy_model, ~ .x$estimate[.x$term == "(Intercept)"]),
    slope = map2_dbl(tidy_model, model_type, ~ {
      if (.y == "linear") .x$estimate[.x$term == "input_picograms"]
      else .x$estimate[.x$term == "input_log10"]
    }),
    eq_label = ifelse(
      model_type == "linear",
      paste0("y == ", round(slope, 1), " * x + ", round(intercept, 1)),
      paste0("y == ", round(slope, 1), " * log[10](x) + ", round(intercept, 1))
    ),
    r2_label = paste0("R^2 == ", signif(r.squared, 2))
  )

################################################################################
plot_title <- "Duplicates"
message(paste("240 #", plot_title))
################################################################################

plot_duplicates = ggplot(df_duplicates, aes(x = input_picograms, y = percent_dups, fill = axis_name)) +
  facet_grid2(~facet_name, labeller = labeller(.cols = palette_label)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(shape = 21, size = point_size, width = point_width, height = 0) +
  geom_smooth(
    data = df_duplicates,
    aes(x = input_picograms, y = percent_dups, group = 1),
    method = "lm",
    color = palette_blue[5],
    fill = palette_blue[3],
    alpha = 0.3,
    inherit.aes = FALSE
  ) +
  geom_text(
    data = df_annotate %>% filter(model_type == "log10"),
    aes(x = 50, y = Inf, label = eq_label),
    parse = TRUE,
    inherit.aes = FALSE,
    hjust = 1,
    vjust = 1.2,
    color = palette_blue[5],
    size = annotation_text_size
  ) +
  geom_text(
    data = df_annotate %>% filter(model_type == "log10"),
    aes(x = 50, y = Inf, label = r2_label),
    parse = TRUE,
    inherit.aes = FALSE,
    hjust = 1,
    vjust = 2.5,
    color = palette_blue[5],
    size = annotation_text_size
  ) +
  scale_x_log10(breaks = c(.05, .5, 5, 50)) +
  labs(
    fill = "",
    y = "% Duplicates",
    x = "Input (picograms)"
  ) +
  theme_common +
  theme(
    legend.position = "right",
    plot.margin = margin(r = 25, l = 25)
  )

plot_duplicates = gPlot(plot_duplicates) + labs(y = "% Duplicates")

ggsave(paste0(output_plot, "Figure_5_duplicates_log.svg"), plot_duplicates, device = svglite::svglite, height = plot_height, width = plot_width)
ggsave(paste0(output_plot, "Figure_5_duplicates_log.png"), plot_duplicates, height = plot_height, width = plot_width, dpi = dpi_value)

################################################################################
message(paste("320 # FINISHED", script_title))
################################################################################

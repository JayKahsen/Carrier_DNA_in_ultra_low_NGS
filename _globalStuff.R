################################################################################
message("20 # SETUP")
################################################################################

#==============================================================================#
message("30 # Script description")
#==============================================================================#

script_title <- "global"
script_description <- "
Shared setup for the Carrier_DNA_NGS analysis scripts.
Loads helper functions, required packages,
shared plotting orders, palettes, and common ggplot styling.
"

#==============================================================================#
message("40 # Session settings")
#==============================================================================#

set.seed(20240725)
options(scipen = 999)

#==============================================================================#
message("60 # Working directory + helper file")
#==============================================================================#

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

wd <- get_script_dir()
project_folder <- basename(wd)
setwd(wd)
source(file.path(wd, "helperJ.R"))

#==============================================================================#
message("80 # Required libraries")
#==============================================================================#

required_libraries <- c(
  "tidyverse",
  "broom",
  "gridExtra",
  "ggh4x",
  "openxlsx",
  "readxl",
  "scales",
  "patchwork"
)

invisible(lapply(required_libraries, function(pkg) {
  if (!require(pkg, character.only = TRUE)) {
    install.packages(pkg)
    library(pkg, character.only = TRUE)
  }
}))

message("Libraries loaded.")


#==============================================================================#
message("160 # Output folders")
#==============================================================================#

set_output()
wrangled_data_rds=file.path(output_data,'run_first_wrangle_data_df2.rds')
wrangled_data_xlsx=file.path(output_plot,'run_first_wrangle_data_df2.xlsx')

dpi_value=600
#==============================================================================#
message("180 # Plot orders")
#==============================================================================#

axis_name_order=c( '0.05 pg','0.5 pg','5 pg','50 pg','0.05 pg ATCC','0.5 pg ATCC','5 pg ATCC','50 pg ATCC','3L:1Z','5L:1Z','10L:1Z','3','5','10','NTC 2','NTC 3')
experiment_order=c( 'lambda_only','zymo_only','lambda_zymo_input','lambda_zymo_input2','lambda_zymo_input3','lambda_zymo_3_1_input','lambda_zymo_ratios','ntc','lambda_atcc_input')
read_type_order=c('lambda_reads','zymo_reads','atcc_reads')
facet_name_order=c( 'lambda_only','zymo_only','lambda_zymo_input','lambda_zymo_input2','lambda_zymo_input3','lambda_zymo_3_1_input','lambda_zymo_ratios','ntc','lambda_atcc_input' )
label_order=c('lambda_reads','zymo_reads','atcc_reads','mean_on_target_counts','mean_total_counts','pcr_cycles','lambda_to')

order_vector=c(experiment_order,axis_name_order,read_type_order,'standard')
assign_palette(order_vector)

custom_name=''

#==============================================================================#
message("220 # Palettes")
#==============================================================================#

background_color <- 'white'

palette_color <- c( 
  'general_background'='background_color',
  'plot_outline'='background_color',
  
  'lambda_to'=palette_purple[4],
  'pcr_cycles'=palette_gold[5],
  'mean_total_counts'='#ACA095',#"#BBBBBB"
#  'mean_on_target_counts'='gray80',

  'mean_on_target_counts'=palette_gray[2],
  'standard'=palette_gray[1],#'#BBBBBB'
  
  'lambda_reads'=palette_purple[2],
  'zymo_reads'=palette_green[2],
  'atcc_reads'=palette_blue[2],
  
  '0.05 pg' = palette_green[2],
  '0.5 pg' = palette_green[3],
  '5 pg' = palette_green[4],
  '50 pg' = palette_green[5],
  
  '0.05 pg ATCC' = palette_blue[2],
  '0.5 pg ATCC' = palette_blue[3],
  '5 pg ATCC' = palette_blue[4],
  '50 pg ATCC' = palette_blue[5],
  
  '3L:1Z' = palette_purple[2],
  '5L:1Z' = palette_purple[3],
  '10L:1Z' = palette_purple[4],
  
  '3' = palette_purple[2],
  '5' = palette_purple[3],
  '10' = palette_purple[4],
  
  'NTC 2' = palette_red[2],
  'NTC 3' = palette_red[3],
  
  'lambda_only' = palette_purple[3],
  'zymo_only' = palette_green[3],
  'lambda_zymo_input' = palette_green[3],
  'lambda_zymo_input2' = palette_green[3],
  'lambda_zymo_input3' = palette_green[3],
  'lambda_zymo_3_1_input' = palette_purple[3],
  'lambda_zymo_ratios' = palette_purple[3],
  'ntc' = palette_red[3],
  'lambda_atcc_input' = palette_blue[3],
  
  palette_helper_color)

qnvPrint(order_vector)

palette_label <- c(
  'general_background'='Background',
  'plot_outline'='Plot Outline',
  
  'lambda_to'='Lambda:Zymo',
  'pcr_cycles'='Mean PCR Cycles',
  'mean_total_counts'='Mean Total Reads',
  'mean_on_target_counts'='Mean On Target Reads',
  'ATCC Detection Percentage'='ATCC Mock Community',
  'Zymo Detection Percentage'='Zymo Mock Community',
  'standard'='Expected',
  
  'lambda_reads'='Lambda Reads',
  'zymo_reads'='Zymo Reads',
  'atcc_reads'='ATCC Reads',
  
  '0.05 pg'='0.05 pg',
  '0.5 pg'='0.5 pg',
  '5 pg'='5 pg',
  '50 pg'='50 pg',
  
  '0.05 pg ATCC'='0.05 pg',
  '0.5 pg ATCC'='0.5 pg',
  '5 pg ATCC'='5 pg',
  '50 pg ATCC'='50 pg',
  
  '3L:1Z'='3',
  '5L:1Z'='5',
  '10L:1Z'='10',
  
  '3'='3',
  '5'='5',
  '10'='10',
  
  'NTC 2'='NTC(A)',
  'NTC 3'='NTC(B)',
  
  'lambda_only'='Lambda Only',
  'zymo_only'='Zymo Only',
  'lambda_zymo_input'='Lambda and Zymo',
  'lambda_zymo_input2'='Lambda:Zymo (1:1) (A)',
  'lambda_zymo_input3'='Lambda:Zymo (1:1) (B)',
  'lambda_zymo_3_1_input'='Lambda:Zymo (3:1)',
  'lambda_zymo_ratios'='Lambda:Zymo 50 pg',
  'ntc'='NTC',
  'lambda_atcc_input'='Lambda:ATCC 1:1',
  'duplicates'='Duplicates',
  
  palette_helper_label)


#==============================================================================#
message("300 # Theme + plotting helper")
#==============================================================================#

panel_background_color <- "white"
grid_major_color <- "grey90"
grid_minor_color <- "grey95"
strip_background_color <- "slateblue4"
strip_text_color <- "white"

axis_line_color <- "black"
axis_tick_color <- "black"
legend_key_color <- background_color
rel_text=1.4

theme_common <- theme(
  plot.background = element_rect(fill = background_color),
  plot.title = element_text(size = rel(1.4), face = "bold", hjust = 0.5),
  plot.subtitle = element_text(size = rel(1.4), hjust = 0.5),
  legend.background = element_rect(fill = background_color),
  legend.key = element_rect(fill = legend_key_color),
  legend.title = element_text(size = rel(1.4), face = "bold"),
  legend.text = element_text(size = rel(1.4)),
  axis.title.y = element_text(face = 'bold', size =  rel(1.4)),
  axis.title.x = element_text( face = 'bold',size = rel(1.4)),
  axis.text = element_text(size = rel(1.38),face = 'bold',color='black'),
  axis.ticks = element_line(color = 'black'),
  strip.text = element_text(face = 'bold', size = rel(1.4),color=strip_text_color),
  strip.background = element_rect(fill = strip_background_color),
  plot.caption = element_text(hjust = 0.5)
  
)

theme_plot<-theme(
  plot.background = element_rect(fill = palette_color['general_background'], color = palette_color['plot_outline'], linewidth = 2)
)

gPlot <- function(p) {
  p=p+
    scale_color_manual(values = palette_color,labels=palette_label)+
    scale_fill_manual(values = palette_color,labels=palette_label)+
    labs(
      title = '',
      y = "",
      fill='',
      color = '' )+
    theme_common
  print(p)
  return(p)
}

################################################################################
message("380 # FINISHED global")
################################################################################


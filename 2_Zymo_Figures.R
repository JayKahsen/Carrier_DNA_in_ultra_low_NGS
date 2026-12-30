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

script_title='Zymo'
script_description='
Carrier-DNA analysis for the Lambda + Zymo comparison set.
Loads the mapped ATCC and Zymo tables, builds the shared working data frame,
and writes the Zymo-focused figure outputs.
'

#==============================================================================#
message("60 # Plot settings")
#==============================================================================#

label_size=4
test_alpha=1
right_margin_size=30
left_margin_size=50
rel_text=.8
community_set=c('Lambda','Zymo')
community_name='Zymo_'

if (!file.exists(wrangled_data_rds)) {
  stop("Missing wrangled data RDS. Run run_first_wrangle_data.R first.")
}

df2=readRDS(wrangled_data_rds)

df_plot=df2 %>% 
  mutate(axis_name=factor(axis_name,levels=order_vector)) %>% 
  mutate(facet_name=factor(facet_name,levels=order_vector)) %>% 
  mutate(experiment=factor(experiment,levels=order_vector)) %>% 
  select(run_number,facet_name,axis_name,everything()) %>% 
  select(sample_id,axis_name,facet_name,experiment,ratio_lza,replicate_number,reference,ideal_score,percent_reference_detected,community_percent,
         expected_LZ,ratio_LZ,expected_LA,ratio_LA,percent_unmapped,percent_off_target_mapping_reads,percent_lambda,percent_zymo,
         percent_atcc,percent_other,total_counts,total_mapped_counts,detection_ratio,community,lambda,zymo,atcc,
         lambda_reads,zymo_reads,atcc_reads,iconPCR.Cycles,pcr_cycles,percent_on_target,percent_on_target_of_mapped,everything())

################################################################################
plot_title <- 'Ideal Scores'
message(paste('454 #', plot_title))
################################################################################

df_plot1=df_plot%>%
  filter(community %in% community_set) %>% 
  mutate(title=plot_title)%>%
  select(title,facet_name,axis_name,ideal_score) %>% 
  filter(ideal_score>0) %>% 
  distinct()

################################################################################
results <- summary_brackets(
  df = df_plot1,
  axis_column = "axis_name",
  value_column = "ideal_score",
  facet_columns = 'facet_name',
  adj_y_max_columns=NULL,
  testing_col= "axis_name",
  test_type = NULL,
  adjust_method = "BH",
  dodge_width = 0.8,
  width = 0.8,
  log = FALSE,
  space_adj = .5,
  bracket_space_adj=.3,
  tip_adj = 1.3,
  run_tests = TRUE,
  clear_ns_ANOVA=TRUE,
  clear_ns_message=FALSE,
  sample_id='sample_id',
)

df_summary  <- results$summary
df_segments <- results$segments
df_tests    <- results$tests %>% 
  mutate(
    sig_label     = sub("^W_BH\\(1\\)=", "", sig_label),
    p_value_label = sub("^W_BH\\(1\\)=", "", p_value_label)
  ) %>%
  select(sig_label,p_value_label,everything())

test_alpha=.5

p=ggplot(df_plot1, aes(x = axis_name,  fill = facet_name)) +
  geom_point(aes(y = ideal_score,),position = position_jitter(width = 0.2),size=3,alpha=test_alpha,shape=21) +
  facet_grid2(title~facet_name,
              labeller = labeller(.cols = palette_label),
              scales='free',space='free') +
  labs(
    x = "",
    y = "Ideal Score"
  )+  
theme(
    axis.text.y = element_text(size = rel(.7),face = 'bold'),
  plot.margin = margin(r=right_margin_size, l=left_margin_size),
    legend.position='none'
  )+
  ggtitle(plot_title)+
  geom_segment(
    data = df_segments,
    aes(x = x, xend = xend, y = y, yend = yend),
    inherit.aes = FALSE
  ) +
  geom_text(
    data = df_tests,
    aes(
      x = label_position,
      y = label_value ,
      label = sig_label
    ),
    inherit.aes = FALSE,
    size = label_size,vjust=-.5
  )+
  geom_text(
    data = df_tests,
    aes(
      x = label_position,
      y = label_value ,
      label = p_value_label
    ),
    inherit.aes = FALSE,
    size = label_size,vjust=1.5
  )+
  geom_errorbar(
    data = df_summary,
    aes(
      x = axis_name,
      ymin = mean_minus_sd,
      ymax = mean_plus_sd,
    ),
    position = position_dodge(width = 0.8),
    width = 0.1, size = 1, inherit.aes = FALSE, alpha = 0.5
  )+
  geom_errorbar(  # Mean segment
    data = df_summary,
    aes(
      x = axis_name,
      ymin = mean_value,
      ymax = mean_value,
    ),
    position = position_dodge(width = 0.8),
    width = 0.4, size = 1.5, inherit.aes = FALSE, alpha = 0.3
  )+
  scale_x_discrete(labels = palette_label)+
scale_y_continuous(limits = c(0, NA))

plot_Ideal=gPlot(p)

message('564 # Build final detection panel')

################################################################################
plot_title <- 'Detection Percentage'
message(paste('569 #', plot_title))
################################################################################

df_plot2=df_plot%>%
  select(sample_id,facet_name,axis_name,reference,reference_label,community_percent,percent_reference_detected,detection_ratio,community)%>%
  mutate(title=paste(community,plot_title))%>%
  filter(!is.na(community_percent)) %>% 
  mutate(axis_name=factor(axis_name,levels=rev(order_vector))) %>% 
  ungroup()

df_summary <- df_plot2 %>%
  group_by(title,facet_name,axis_name,reference,reference_label,community) %>%
  summarise(
    min_detection = min(percent_reference_detected, na.rm = TRUE),
    max_detection = max(percent_reference_detected, na.rm = TRUE),
    mean_detection = mean(percent_reference_detected, na.rm = TRUE),
    sd_detection = sd(percent_reference_detected, na.rm = TRUE),
    mean_width = mean(detection_ratio, na.rm = TRUE),
    sd_width = sd(detection_ratio, na.rm = TRUE),
    standard=mean(community_percent),
    .groups = 'drop'
  ) %>%
  mutate(
    ymin = mean_detection - sd_detection,
    ymax = mean_detection + sd_detection,
    xmin = mean_width - sd_width,
    xmax = mean_width + sd_width
  )%>%
  mutate(standard_color='standard')%>%
  mutate(axis_name=factor(axis_name,levels=rev(order_vector))) %>% 
  ungroup()

################################################################################
selected_community='Zymo'
qPrint(selected_community)
################################################################################

dodge_width=.8

# compare observed detection percentages against the expected standard bar
p=ggplot(df_summary %>% filter(community==selected_community)) +
  guides(fill = guide_legend(reverse = TRUE, nrow = 1),
         color = guide_legend(reverse = TRUE, nrow = 1))+
  facet_grid2(title~facet_name,
              labeller = labeller(.rows = palette_label,
                                  .cols = palette_label
                                  ),
              scales='free'
  ) +
  geom_col(
    aes(x = standard, y = reference_label, color = standard_color, fill = standard_color),
    position = position_dodge(width = dodge_width),width=.9,alpha=test_alpha
  ) +
  
  geom_col(
    aes(x = mean_detection, y = reference_label, fill = axis_name),
    position = position_dodge(width = dodge_width),width=.7,alpha=test_alpha
  ) +
  geom_errorbarh(
    aes(xmin = ymin, xmax = ymax, y = reference_label, color = axis_name),
    position = position_dodge(width = dodge_width),
    height = 0.4,linewidth=1
  ) +
  coord_cartesian(xlim = c(0.125, NA)) +
  labs(
    x = "Mapping Percentage",
    y = ""
  )+
  theme(  axis.text.x = element_text(size = rel(rel_text),face = 'bold'),
          axis.text.y = element_text(size = rel(rel_text),face = 'bold.italic'),
          legend.position = "bottom", legend.box = "horizontal")+
  ggtitle(plot_title)
plot_DetectionA=gPlot(p)

################################################################################
selected_community='Zymo'
qPrint(selected_community)
################################################################################

dodge_width=.8

################################################################################
plot_title <- 'Read Depth'
message(paste('719 #', plot_title))
################################################################################

label_order=c('lambda_reads','zymo_reads','mean_on_target_counts','mean_total_counts','atcc_reads','pcr_cycles','lambda_to')

# summarize read depth and on-target totals for the patched bar-chart panel
df_plot4A=df_plot%>%
  filter(community %in% community_set) %>% 
  select(sample_id,facet_name,axis_name,lambda_reads,zymo_reads,atcc_reads,experimental_ratio_label,lambda,zymo,atcc,
         total_counts,total_mapped_counts,pcr_cycles,on_target_counts)%>%
  group_by(facet_name,axis_name) %>%
  mutate(
    mean_total_counts = mean(total_counts, na.rm = TRUE),
    mean_total_mapped_counts = mean(total_mapped_counts, na.rm = TRUE),
    mean_on_target_counts = mean(on_target_counts, na.rm = TRUE),
    mean_pcr_cycles = mean(pcr_cycles, na.rm = TRUE)
  ) %>%
  ungroup() %>% 
  distinct()

df_mean_counts=df_plot4A %>% 
  pivot_longer(cols = c(mean_total_counts,mean_on_target_counts),names_to = 'count_type',values_to = 'counts')%>%
  select(facet_name,axis_name,count_type,counts) %>% 
  mutate(count_type=factor(count_type,levels=label_order)) %>% 
  distinct()

df_plot4=df_plot4A %>% 
  pivot_longer(cols = c(lambda_reads,zymo_reads,atcc_reads),names_to = 'read_type',values_to = 'reads')%>%
  group_by(facet_name,axis_name,read_type) %>%
  mutate(
    mean_type_reads_ = mean(reads, na.rm = TRUE),
    sd_type_reads = sd(reads, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(pcr_cycle_label=round(mean_pcr_cycles,0)) %>% 
  mutate(title=plot_title)%>%
  mutate(read_type=factor(read_type,levels=label_order)) %>% 
  filter((zymo>0 & read_type=='zymo_reads') | (atcc>0 & read_type=='atcc_reads') | (lambda>0 & read_type=='lambda_reads')) %>% 
  select(title,facet_name,axis_name,pcr_cycles,mean_pcr_cycles,pcr_cycle_label,everything()) %>% 
  ungroup()

df_annotate=df_plot4 %>% 
  group_by(title,facet_name,axis_name) %>%
  distinct(experimental_ratio_label,mean_pcr_cycles,mean_total_counts,mean_total_mapped_counts,mean_on_target_counts,lambda,zymo,atcc) %>% 
  mutate(to_label=case_when(
   lambda>0 & zymo>0 ~'Z',
   lambda>0 & atcc>0  ~'A',
    TRUE~NA
  )) %>% 
   mutate(lambda_to_label=ifelse(is.na(to_label),NA,paste0(experimental_ratio_label))) %>% 
  ungroup() %>% 
  mutate(color_label='pcr_cycles') %>% 
  mutate(color_label2='lambda_to') %>% 
  mutate(max_mean_pcr_cycles=max(mean_pcr_cycles)) %>% 
  mutate(color_label=factor(color_label,levels=label_order)) %>% 
  mutate(color_label2=factor(color_label2,levels=label_order)) %>% 
  mutate(cycle_position=mean_pcr_cycles * 1000000 / max_mean_pcr_cycles) %>% 
  mutate(cycle_label_position=case_when(
    facet_name=='lambda_only' & axis_name=='5 pg'~1000000,
    facet_name=='lambda_only' & axis_name=='50 pg'~500000,
    facet_name=='zymo_only' & axis_name=='5 pg'~1000000,
    facet_name=='lambda_zymo_3_1_input' & axis_name=='50 pg'~1000000,
    TRUE~cycle_position
  ))

df_summary <- df_plot4 %>%
  group_by(title,facet_name,axis_name,read_type) %>%
  summarise(
    mean_reads = mean(reads, na.rm = TRUE),
    mean_total_counts = mean(mean_total_counts, na.rm = TRUE),
    mean_total_mapped_counts = mean(mean_total_mapped_counts, na.rm = TRUE),
    mean_on_target_counts = mean(mean_on_target_counts, na.rm = TRUE),
    mean_pcr_cycles = mean(mean_pcr_cycles, na.rm = TRUE),
    sd_reads = sd(reads, na.rm = TRUE),
    .groups = 'drop'
  ) %>%
  mutate(
    ymin = mean_reads - sd_reads,
    ymax = mean_reads + sd_reads
  )%>%
  mutate(read_type=factor(read_type,levels = label_order))%>%
  ungroup() %>% 
  filter(mean_reads>0)

dodge_width=.8

p=ggplot(df_summary) +
  geom_col(
    aes(x = axis_name, y = mean_reads, fill = read_type),
    position = position_dodge(width = dodge_width),width=.7,alpha=test_alpha,color='black'
  )+
  facet_grid2(title~facet_name,
              labeller = labeller(.cols = palette_label),
              scales='free',space='free') +
  geom_col(data=df_mean_counts,
           aes(x = axis_name, y = counts,fill=count_type),
           position = "identity"
  )+
  scale_x_discrete(labels = palette_label)+
  geom_col(
    aes(x = axis_name, y = mean_reads, fill = read_type),
    position = position_dodge(width = dodge_width),width=.7,alpha=test_alpha,color='black'
  )+
  geom_errorbar(data = df_summary,
                aes(x=axis_name,ymin = ymin, ymax = ymax,group=read_type),
                position = position_dodge(width = dodge_width),
                width = 0.2,linewidth=1.2,color='black'
  ) +
  geom_text(data=df_annotate,aes(x=axis_name,y=Inf,label=lambda_to_label,color=color_label2),vjust=3.5,fontface='bold',show.legend = FALSE)+
  geom_text(data=df_annotate,aes(x=axis_name,y=Inf,label=paste(round(mean_pcr_cycles,1))
                                 ,color=color_label),vjust=1.5,fontface='bold',show.legend = FALSE)+
  labs(
    x = "",
    y = "Total Reads",
    color='',
    fill=''
  )+
  theme(  axis.text.x = element_text(size = rel(rel_text),face = 'bold'),
          axis.text.y = element_text(size = rel(rel_text),face = 'bold'),
          plot.margin = margin(r=right_margin_size, l=left_margin_size),
          legend.position = "bottom", legend.box = "horizontal")+
  guides(
    color = guide_legend(override.aes = list(shape = NA,label='#', size = 6,fontface='bold',
                                             vjust=.5),order = 1),
         fill = guide_legend(override.aes = list(alpha = 1),order = 2))+
  scale_y_continuous(
    labels = comma,
    expand = expansion(mult = c(0, 0.06))
  )+
  ggtitle(plot_title)

plot_Reads=gPlot(p)+scale_fill_manual(breaks = label_order,values=palette_color[label_order],labels=palette_label[label_order])

annot_text_size=4
v_just=1

# build the small text annotation panel that is inset over the read-depth plot
annot_text <- ggplot() +
  annotate("text", x = 1, y = 1,
           label = "Mean PCR Cycles-", fontface = "bold", size = annot_text_size, color = palette_color['pcr_cycles'],
           hjust = 1,vjust=-v_just) +
  annotate("text", x = 1, y = 1,
           label = "Lambda:Zymo-", fontface = "bold", size = annot_text_size, color = palette_color['lambda_to'],
           hjust = 1,vjust=v_just) +
  theme_void()

top_value=.912;left_value=-.0129;bottom_adj=.1;right_adj=.2
plot_Reads=plot_Reads+ theme(legend.text = element_text(size = rel(1.4)))
plot_Reads_final <- plot_Reads +
  inset_element(annot_text,
                left = left_value, bottom = top_value-bottom_adj, right = left_value+right_adj, top = top_value,
                align_to = "full")

plot_DetectionA_final=plot_DetectionA+
  theme(plot.margin = margin(r=right_margin_size, l=left_margin_size),
        axis.title.x = element_text(margin = margin(t = 10)))

output_plot_width = 18.6
output_plot_height = output_plot_width / 3

# save the manuscript-facing individual figure outputs
ggsave(paste0(output_plot, "Figure_1 ", community_name, "Reads.svg"), plot_Reads_final, height = output_plot_height, width = output_plot_width, device = svglite::svglite)
ggsave(paste0(output_plot, "Figure_4 ", community_name, "Ideal.svg"), plot_Ideal, height = output_plot_height, width = output_plot_width, device = svglite::svglite)
ggsave(paste0(output_plot, "Figure_3 ", community_name, "Standard.svg"), plot_DetectionA_final, height = output_plot_height, width = output_plot_height * 4, device = svglite::svglite)

ggsave(paste0(output_plot, "Figure_1 ", community_name, "Reads.png"), plot_Reads_final, height = output_plot_height, width = output_plot_width, dpi = dpi_value)
ggsave(paste0(output_plot, "Figure_4 ", community_name, "Ideal.png"), plot_Ideal, height = output_plot_height, width = output_plot_width, dpi = dpi_value)
ggsave(paste0(output_plot, "Figure_3 ", community_name, "Standard.png"), plot_DetectionA_final, height = output_plot_height, width = output_plot_height * 4, dpi = dpi_value)

################################################################################
message("980 # Summary figure")
################################################################################

annot_text_size=4
v_just=.5
y_1=.92
y_2=y_1-.028
x_value=.0522

annot_text <- ggplot() +
  annotate("text", x = x_value, y = y_1,
           label = "Mean PCR Cycles-", fontface = "bold", size = annot_text_size, color = palette_color['pcr_cycles'],
           hjust = 1,vjust=v_just) +
  annotate("text", x = x_value, y = y_2,
           label = "Lambda:Zymo-", fontface = "bold", size = annot_text_size, color = palette_color['lambda_to'],
           hjust = 1,vjust=v_just) +

  # temporary alignment guide
  # geom_hline(yintercept=seq(.88, 1, by = .002),color='white',linewidth=.03)+
  # geom_hline(yintercept=seq(.88, 1, by = .01),linewidth=.01)+
  # geom_vline(xintercept=seq(.0, .2, by = .002),color='white',linewidth=.03)+
  # geom_vline(xintercept=seq(.0, .2, by = .01),linewidth=.01)+

  coord_cartesian(xlim = c(0, 1), ylim = c(0, 1), expand = FALSE) +
  theme_void()

# add the summary-specific annotation layer onto the read plot
plot_Reads_summary <- plot_Reads +
  inset_element(annot_text,
                left = 0, bottom = 0, right = 1, top = 1,
                align_to = "full")

row1 <- wrap_elements(plot_Reads_summary)
row2 <- wrap_elements(plot_DetectionA_final)
row4 <- wrap_elements(plot_Ideal)

final_layout <- free(row1) / free(row2) / free(row4)

tag_final_layout = add_tags(
  final_layout,
  tags = c("A", "B", "C"),
  y_values = c(.9778, .6412, 0.3122),
  x_values = .073,
  shape_values = 21,
  shape_size_values = 16,
  grid = FALSE
)

# save the consolidated review figure that combines the Zymo panels
ggsave(paste0(output_plot,community_name, "summary.pdf"), tag_final_layout, height = 30, width = 32, device = cairo_pdf)

################################################################################
message(paste("1050 # FINISHED", script_title))
################################################################################


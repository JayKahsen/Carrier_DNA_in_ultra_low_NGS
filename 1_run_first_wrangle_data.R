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

script_title = "run first wrangle data"
script_description = '
Builds the shared Carrier DNA analysis objects used by the plotting scripts.
Loads mapping and reference tables, standardizes sample metadata,
and creates the shared df2 working data frame.
Saves that object to output_data as an .rds file for the plotting scripts.
'

################################################################################
message("100 # LOAD SHARED DATA OBJECTS")
################################################################################

qLoad('data_tables/mapping_ATCC.csv') 

mapping_ATCC=mapping_ATCC %>% 
  mutate(mapping_community='ATCC') %>% 
  rename(other_atcc=OTHER) %>% 
  mutate(iconPCR.Cycles=as.character(iconPCR.Cycles))

qLoad('data_tables/mapping_Zymo.csv')

mapping_Zymo=mapping_Zymo %>% 
  mutate(mapping_community='Zymo')%>% 
  rename(other_zymo=OTHER)

qLoad('data_tables/reference_weights_Zymo_ATCC.csv')

# sample groups define the experiment labels applied later in df2
lambda_only=c('2-L-05-10','2-L-05-11','2-L-05-12','2-L-5-07','2-L-5-08','2-L-5-09','2-L-5-04','2-L-5-05','2-L-5-06')
zymo_only=c('2-Z-05-19','2-Z-05-20','2-Z-05-21','2-Z-5-16','2-Z-5-17','2-Z-5-18','2-Z-5-13','2-Z-5-14','2-Z-5-15')

lambda_zymo_input=c('2-Z1L1-05-28','2-Z1L1-05-29','2-Z1L1-05-30','2-Z1L1-5-25',
                    '2-Z1L1-5-26','2-Z1L1-5-27','2-Z1L1-50-22','2-Z1L1-50-23','2-Z1L1-50-24',
                    '3-L1Z1-005-10','3-L1Z1-005-11','3-L1Z1-005-12','3-L1Z1-05-07','3-L1Z1-05-08',
                    '3-L1Z1-05-09','3-L1Z1-5-04','3-L1Z1-5-05','3-L1Z1-5-06','3-L1Z1-50-01',
                    '3-L1Z1-50-02','3-L1Z1-50-03')

lambda_zymo_input2=c('2-Z1L1-05-28','2-Z1L1-05-29','2-Z1L1-05-30','2-Z1L1-5-25',
                     '2-Z1L1-5-26','2-Z1L1-5-27','2-Z1L1-50-22','2-Z1L1-50-23','2-Z1L1-50-24')

lambda_zymo_input3=c('3-L1Z1-005-10','3-L1Z1-005-11','3-L1Z1-005-12','3-L1Z1-05-07','3-L1Z1-05-08',
                     '3-L1Z1-05-09','3-L1Z1-5-04','3-L1Z1-5-05','3-L1Z1-5-06','3-L1Z1-50-01',
                     '3-L1Z1-50-02','3-L1Z1-50-03')

lambda_zymo_3_1_input=c('2-Z1L3-05-37','2-Z1L3-05-38','2-Z1L3-05-39','2-Z1L3-5-34',
                        '2-Z1L3-5-35','2-Z1L3-5-36','2-Z1L3-50-31','2-Z1L3-50-32','2-Z1L3-50-33')

lambda_zymo_ratios=c('3-L3Z1-25','3-L3Z1-26','3-L3Z1-27','3-L5Z1-28','3-L5Z1-29',
                     '3-L5Z1-30','3-L10Z1-31','3-L10Z1-32','3-L10Z1-33')

lambda_atcc_input=c('3-L1A1-005-22','3-L1A1-005-23','3-L1A1-005-24','3-L1A1-05-19',
                    '3-L1A1-05-20','3-L1A1-05-21','3-L1A1-5-16','3-L1A1-5-17','3-L1A1-5-18',
                    '3-L1A1-50-13','3-L1A1-50-14','3-L1A1-50-15')

ntc=c('2-NTC-01','2-NTC-02','2-NTC-03','3-NCT-34','3-NCT-35','3-NCT-36')

lambda_reference=c("Lambda_NEB_zymo", "Lambda_NEB_atcc")

zymo_reference=c('Bacillus_B354_CP118021_CP118022','Enterococcus.faecalis.B.537',
                 'Escherichia_coli_B.1109_CP117971_CP117972','Lactobacillus.fermentum.B.1840',
                 'Listeria.monocytogenes.B.33116','Pseudomonas_aeruginosa_B.3509_CP117974.CP117975',
                 'Salmonella_enterica_B.4212_CP117976_CP117977_CP117978',
                 'Staphylococcus_aureus_B.41012_CP117979',
                 'FUNG..Cryptococcus_neoformans_strain_Y.2534_JAQZRY010000001',
                 'FUNG.Saccharomyces_cerevisiae_strain_Y.567_JAQZRZ010000000')

atcc_reference=c('Fusarium_keratoplasticum_ATCC_36031','Malassezia_globosa_ATCC_MYA_4612',
                 'Penicillium_chrysogenum_ATCC_10106','Saccharomyces_cerevisiae_ATCC_201390',
                 'Trichophyton_interdigitale_ATCC_9533','Aspergillus_fumigatus_ATCC_MYA_4609',
                 'Candida_albicans_ATCC_10231','Candida_glabrata_ATCC_2001',
                 'Cryptococcus_neoformans_var_grubii_ATCC_208821','Cutaneotrichosporon_dermatis_ATCC_204094')
other_reference=c('other_zymo','other_atcc')

pico50=c('2-L-5-04','2-L-5-05','2-L-5-06','2-Z-5-13','2-Z-5-14','2-Z-5-15')

# combine and parse the two mapping tables into one normalized metadata frame
df_mapping <- bind_rows(mapping_Zymo, mapping_ATCC) %>%
  filter(sample_id != "") %>%
  mutate(sample_id_parsed = sample_id) %>%  # duplicate column
  tidyr::extract(
    col = sample_id_parsed,
    into = c("run_number", "sample", "picograms", "replicate_number"),
    regex = "^([0-9]+)-([A-Za-z0-9]+)-(?:(\\d+)-)?(\\d+)$"
  ) %>% 
  mutate(
    zymo = case_when(
      str_detect(sample, "Z[0-9]+") ~ as.numeric(str_extract(sample, "(?<=Z)[0-9]+")),
      str_detect(sample, "Z") ~ 1,
      TRUE ~ 0
    ),
    lambda = case_when(
      str_detect(sample, "L[0-9]+") ~ as.numeric(str_extract(sample, "(?<=L)[0-9]+")),
      str_detect(sample, "L") ~ 1,
      TRUE ~ 0
    ),
    atcc = case_when(
      str_detect(sample, "A[0-9]+") ~ as.numeric(str_extract(sample, "(?<=A)[0-9]+")),
      str_detect(sample, "A") ~ 1,
      TRUE ~ 0
    )
  ) %>% 
  mutate(sample = ifelse(sample=='NCT','NTC',sample)) %>% 
  mutate(picograms = ifelse(grepl("^0[^\\.]", picograms), paste0("0.", sub("^0", "", picograms)), picograms)) %>% 
  mutate(picograms = case_when(
    sample == "NTC" ~ "0",
    sample_id %in% pico50 ~ "50",
    sample_id %in% lambda_zymo_ratios ~ "50",
    picograms==''~ "5",
    TRUE ~ picograms
  )) %>% 
  select(sample_id,run_number,sample,picograms,replicate_number,lambda,zymo,atcc,mapping_community,everything())

# reference weights provide expected community composition for scoring
df_reference_weights <- reference_weights_Zymo_ATCC %>%
  mutate(reference = gsub("-", ".", reference)) %>%
  mutate(reference = gsub(" ", ".", reference)) %>%
  mutate(reference = gsub(":", ".", reference)) %>%
  mutate(reference_label = case_when(
    reference == 'Lambda_NEB' ~ 'Lambda_NEB',
    reference == 'Bacillus_B354_CP118021_CP118022' ~ 'Bacillus',
    reference == 'Escherichia_coli_B.1109_CP117971_CP117972' ~ 'Escherichia coli',
    reference == 'Pseudomonas_aeruginosa_B.3509_CP117974.CP117975' ~ 'Pseudomonas aeruginosa',
    reference == 'Salmonella_enterica_B.4212_CP117976_CP117977_CP117978' ~ 'Salmonella enterica',
    reference == 'Staphylococcus_aureus_B.41012_CP117979' ~ 'Staphylococcus aureus',
    reference == 'FUNG.Saccharomyces_cerevisiae_strain_Y.567_JAQZRZ010000000' ~ 'Saccharomyces cerevisiae',
    reference == 'FUNG..Cryptococcus_neoformans_strain_Y.2534_JAQZRY010000001' ~ 'Cryptococcus neoformans',
    reference == 'Listeria.monocytogenes.B.33116' ~ 'Listeria monocytogenes',
    reference == 'Lactobacillus.fermentum.B.1840' ~ 'Lactobacillus fermentum',
    reference == 'Enterococcus.faecalis.B.537' ~ 'Enterococcus faecalis',
    reference == "Fusarium_keratoplasticum_ATCC_36031" ~ 'Fusarium keratoplasticum',             
    reference == "Malassezia_globosa_ATCC_MYA_4612" ~ 'Malassezia globosa',            
    reference == "Penicillium_chrysogenum_ATCC_10106" ~ 'Penicillium chrysogenum',       
    reference == "Saccharomyces_cerevisiae_ATCC_201390" ~ 'Saccharomyces cerevisiae',    
    reference == "Trichophyton_interdigitale_ATCC_9533" ~ 'Trichophyton interdigitale',   
    reference == "Aspergillus_fumigatus_ATCC_MYA_4609" ~ 'Aspergillus fumigatus',             
    reference == "Candida_albicans_ATCC_10231" ~ 'Candida albicans',                     
    reference == "Candida_glabrata_ATCC_2001" ~ 'Candida glabrata',                    
    reference == "Cryptococcus_neoformans_var_grubii_ATCC_208821" ~ 'Cryptococcus neoformans',       
    reference == "Cutaneotrichosporon_dermatis_ATCC_204094" ~ 'Cutaneotrichosporon dermatis',
    reference == 'Other' ~ 'Other',
    TRUE ~ 'NA'
  )) %>%
  mutate(community_percent = case_when(
    reference == 'Bacillus_B354_CP118021_CP118022' ~ 12, 
    reference == 'Escherichia_coli_B.1109_CP117971_CP117972' ~ 12, 
    reference == 'Pseudomonas_aeruginosa_B.3509_CP117974.CP117975' ~ 12, 
    reference == 'Salmonella_enterica_B.4212_CP117976_CP117977_CP117978' ~ 12, 
    reference == 'Staphylococcus_aureus_B.41012_CP117979' ~ 12, 
    reference == 'FUNG.Saccharomyces_cerevisiae_strain_Y.567_JAQZRZ010000000' ~ 2, 
    reference == 'FUNG..Cryptococcus_neoformans_strain_Y.2534_JAQZRY010000001' ~ 2, 
    reference == 'Listeria.monocytogenes.B.33116' ~ 12, 
    reference == 'Lactobacillus.fermentum.B.1840' ~ 12, 
    reference == 'Enterococcus.faecalis.B.537' ~ 12, 
    reference == "Fusarium_keratoplasticum_ATCC_36031" ~ 10,             
    reference == "Malassezia_globosa_ATCC_MYA_4612" ~ 10,      
    reference == "Penicillium_chrysogenum_ATCC_10106" ~ 10,      
    reference == "Saccharomyces_cerevisiae_ATCC_201390" ~ 10,   
    reference == "Trichophyton_interdigitale_ATCC_9533" ~ 10,   
    reference == "Aspergillus_fumigatus_ATCC_MYA_4609" ~ 10,             
    reference == "Candida_albicans_ATCC_10231" ~ 10,                    
    reference == "Candida_glabrata_ATCC_2001" ~ 10,                    
    reference == "Cryptococcus_neoformans_var_grubii_ATCC_208821" ~ 10,       
    reference == "Cutaneotrichosporon_dermatis_ATCC_204094" ~ 10,   
    TRUE ~ NA_real_
  )) %>%
  mutate(is_Zymo = community == "Zymo" & !is.na(community_percent)) %>%
  mutate(is_ATCC = community == "ATCC" & !is.na(community_percent)) %>%
  ungroup()

atcc_vector=df_reference_weights %>%
  filter(community=='ATCC') %>% 
  pull(reference)

zymo_vector=df_reference_weights %>%
  filter(community=='Zymo') %>% 
  pull(reference)

# pivot the raw and weighted measurements into one shared long-format structure
df1=df_mapping%>%
  pivot_longer(
    cols = any_of(c(zymo_vector,atcc_vector)),
    names_to = "reference",
    values_to = "value"
  )

df1_raw <- df1 %>%
  filter(data_type == "raw") %>%
  rename(raw=value) %>% 
  select(-data_type) %>%
  mutate(across(everything(), ~ ifelse(. == "", NA, .))) %>%
  select(where(~ !all(is.na(.))))

df1_weighted=df1 %>% 
  filter(data_type=='weighted') %>% 
  rename(weighted=value) %>% 
  select(-data_type) %>% 
  mutate(across(everything(), ~ ifelse(. == "", NA, .))) %>%
  select(where(~ !all(is.na(.))))

overlapping_names=intersect(names(df1_raw),names(df1_weighted))
overlapping_names=overlapping_names[overlapping_names!= "sample_id"]
overlapping_names=overlapping_names[overlapping_names!= "reference"]

# build the shared analysis object consumed by the plotting scripts
df2=df1_raw %>% 
  left_join(df1_weighted %>% select(-any_of(overlapping_names))) %>% 
  mutate(ratio_lza=paste0(lambda,'L:',zymo,'Z:',atcc,'A')) %>% 
  mutate(experiment=case_when(
    sample_id %in% lambda_only~'lambda_only',
    sample_id %in%zymo_only~'zymo_only',
    sample_id %in%lambda_zymo_input~'lambda_zymo_input',
    sample_id %in% lambda_zymo_3_1_input~'lambda_zymo_3_1_input',
    sample_id %in%lambda_zymo_ratios~'lambda_zymo_ratios',
    sample_id %in% lambda_atcc_input~'lambda_atcc_input',
    sample_id %in% ntc~'ntc'
  )) %>% 
  filter(!is.na(raw) | !is.na(weighted)) %>% 
  mutate(lambda_reads = case_when(
    reference %in% lambda_reference ~ raw,
    TRUE ~ NA_real_
  )) %>% 
  filter(!sample_id=='3-L1Z1-005-12') %>% 
  group_by(sample_id) %>% 
  mutate(
    total_mapped_counts = sum(raw, na.rm = TRUE),
    lambda_reads = sum(raw[reference %in% lambda_reference], na.rm = TRUE),
    zymo_reads = sum(raw[reference %in% zymo_reference], na.rm = TRUE),
    atcc_reads = sum(raw[reference %in% atcc_reference], na.rm = TRUE),
    other_counts = sum(raw[reference %in% other_reference], na.rm = TRUE),
    lambda_weighted = sum(weighted[reference %in% lambda_reference], na.rm = TRUE),
    zymo_weighted = sum(weighted[reference %in% zymo_reference], na.rm = TRUE),
    atcc_weighted = sum(weighted[reference %in% atcc_reference], na.rm = TRUE),
    ratio_LZ=round(lambda_reads/zymo_reads,2),
    ratio_LA=round(lambda_reads/atcc_reads,2)
  ) %>% 
  ungroup() %>% 
  mutate(
    percent_lambda=round(lambda_reads/total_mapped_counts/.01,1),
    percent_zymo=round(zymo_reads/total_mapped_counts/.01,1),
    percent_atcc=round(atcc_reads/total_mapped_counts/.01,1),
    percent_other=round(other_counts/total_mapped_counts/.01,1)
  ) %>% 
  mutate(lambda_weighted = ifelse(reference %in% lambda_reference, lambda_weighted, NA)) %>% 
  mutate(zymo_weighted = ifelse(reference %in% zymo_reference, zymo_weighted, NA)) %>% 
  mutate(atcc_weighted = ifelse(reference %in% atcc_reference, atcc_weighted, NA)) %>% 
  mutate(across(c(lambda, atcc, zymo), as.numeric)) %>%
  mutate(expected_LZ = as.character(lambda / zymo)) %>% 
  mutate(expected_LA = as.character(lambda / atcc)) %>% 
  mutate(total_counts=Total.Reads) %>% 
  mutate(on_target_counts =
           if_else(lambda > 0, lambda_reads, 0) +
           if_else(zymo > 0, zymo_reads, 0) +
           if_else(atcc > 0, atcc_reads, 0)
  ) %>% 
  mutate(off_target_counts=total_counts-on_target_counts) %>% 
  mutate(off_target_mapped_counts=total_mapped_counts-on_target_counts) %>% 
  mutate(unmapped_counts=total_counts-total_mapped_counts) %>% 
  mutate(percent_off_target_mapping_reads=round(off_target_mapped_counts/total_mapped_counts/.01),2) %>% 
  mutate(percent_unmapped=round(unmapped_counts/total_counts/.01),2) %>%
  mutate(percent_on_target=round(on_target_counts)/total_counts/.01,2) %>%
  mutate(percent_on_target_of_mapped=round(on_target_counts/total_mapped_counts/.01),2) %>%
  
  mutate(lambda_reference_percent=weighted/lambda_weighted/.01) %>% 
  mutate(zymo_reference_percent=weighted/zymo_weighted/.01) %>% 
  mutate(atcc_reference_percent=weighted/atcc_weighted/.01) %>% 
  
  left_join(df_reference_weights) %>% 
  mutate(zymo_expected_difference=abs(zymo_reference_percent-community_percent)) %>%
  mutate(atcc_expected_difference=abs(atcc_reference_percent-community_percent)) %>%
  
  group_by(sample_id) %>% 
  mutate(zymo_ideal_score = round(sum(zymo_expected_difference, na.rm = TRUE),2)) %>% 
  mutate(atcc_ideal_score = round(sum(atcc_expected_difference, na.rm = TRUE),2)) %>% 
  ungroup() %>% 
  mutate(ideal_score=ifelse(community=='ATCC',atcc_ideal_score,zymo_ideal_score)) %>% 
  mutate(percent_reference_detected=ifelse(community=='ATCC',atcc_reference_percent,zymo_reference_percent)) %>% 
  mutate(group_name=paste(experiment,ratio_lza,picograms,sep='_')) %>% 
  
  mutate(axis_name=case_when(
    group_name=='lambda_only_1L:0Z:0A_0.5'~'0.5 pg',
    group_name=='lambda_only_1L:0Z:0A_5'~'5 pg',
    group_name=='lambda_only_1L:0Z:0A_50'~'50 pg',
    group_name=='zymo_only_0L:1Z:0A_0.5'~'0.5 pg',
    group_name== 'zymo_only_0L:1Z:0A_5'~'5 pg',
    group_name=='zymo_only_0L:1Z:0A_50'~'50 pg',
    group_name=='lambda_zymo_input_1L:1Z:0A_0.5'~'0.5 pg',
    group_name=='lambda_zymo_input_1L:1Z:0A_5'~'5 pg',
    group_name=='lambda_zymo_input_1L:1Z:0A_50'~'50 pg',
    group_name=='lambda_zymo_input_1L:1Z:0A_0.05'~'0.05 pg',
    group_name=='lambda_zymo_3_1_input_3L:1Z:0A_0.5'~'0.5 pg',
    group_name=='lambda_zymo_3_1_input_3L:1Z:0A_5'~'5 pg',
    group_name=='lambda_zymo_3_1_input_3L:1Z:0A_50'~'50 pg',
    group_name== 'lambda_zymo_ratios_3L:1Z:0A_50'~'3',
    group_name=='lambda_zymo_ratios_5L:1Z:0A_50'~'5',
    group_name=='lambda_zymo_ratios_10L:1Z:0A_50'~'10',
    group_name=='ntc_0L:0Z:0A_0' & run_number=='2'~'NTC 2',
    group_name=='ntc_0L:0Z:0A_0' & run_number=='3'~'NTC 3',
    group_name=='lambda_atcc_input_1L:0Z:1A_0.05'~'0.05 pg',
    group_name== 'lambda_atcc_input_1L:0Z:1A_0.5'~'0.5 pg',
    group_name=='lambda_atcc_input_1L:0Z:1A_5'~'5 pg',
    group_name=='lambda_atcc_input_1L:0Z:1A_50'~'50 pg' 
  )) %>% 
  mutate(experiment=case_when(
    sample_id %in% lambda_only~'lambda_only',
    sample_id %in%zymo_only~'zymo_only',
    sample_id %in%lambda_zymo_input2~'lambda_zymo_input2',
    sample_id %in%lambda_zymo_input3~'lambda_zymo_input3',
    sample_id %in% lambda_zymo_3_1_input~'lambda_zymo_3_1_input',
    sample_id %in%lambda_zymo_ratios~'lambda_zymo_ratios',
    sample_id %in% lambda_atcc_input~'lambda_atcc_input',
    sample_id %in% ntc~'ntc'
  )) %>% 
  mutate(facet_name=experiment) %>% 
  mutate(detection_ratio=percent_reference_detected/community_percent) %>% 
  filter(iconPCR.Cycles != 'FAIL') %>% 
  
  mutate(pcr_cycles=as.numeric(iconPCR.Cycles)) %>% 
  mutate(relative_pcr_cyles=pcr_cycles/max(pcr_cycles)/.01) %>%
  mutate(lambda_zymo_expected_ratio=lambda/zymo,
         lambda_atcc_expected_ratio=lambda/atcc,
         lambda_zymo_experimental_ratio=lambda_reads/zymo_reads,
         lambda_atcc_experimental_ratio=lambda_reads/atcc_reads,
  ) %>% 
  mutate(experimental_ratio=ifelse(community=='ATCC',lambda_atcc_experimental_ratio,lambda_zymo_experimental_ratio)) %>% 
  group_by(facet_name,axis_name) %>% 
  mutate(
    experimental_ratio_label = case_when(
      facet_name %in% c('lambda_only') ~ '1',
      facet_name %in% c('zymo_only') ~ '0',
      facet_name == 'ntc' ~ 'NA',
      TRUE ~ paste(round(mean(experimental_ratio,na.rm = TRUE),2))
    )
  ) %>% 
  ungroup() %>% 
  mutate(axis_name=ifelse(community=='ATCC',paste(axis_name,'ATCC'),axis_name)) %>% 
  select(sample_id,experiment,axis_name,community,picograms,ratio_lza,replicate_number,reference,reference_label,raw,weighted,zymo_weighted,rev(everything()))  

# save both an analysis-ready object and a readable spreadsheet export
saveRDS(df2, wrangled_data_rds)
write_formatted_xlsx(df2, wrangled_data_xlsx, sheet_name = "df2")

################################################################################
message("440 # FINISHED shared data objects")
################################################################################

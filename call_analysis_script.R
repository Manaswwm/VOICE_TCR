#### analyzing the calls with v3 score of Adaptive's dataset ####
#### please note - the COVID-specific assignments are based on Adaptive's behind-the-curtain ML model ####
#### but in-short : this is based on the breadth of the TCR repertoire ####

##importing libraries
library(ggplot2)
library(tidyverse)
library(readxl)

##importing the sample info
sampleinfo = read.delim("../input_files/sampleinfo.txt", header = TRUE, sep = "\t")

##importing call file from Adaptive
call_info = read_xlsx("../input_files/ErasmusMC-00132800_R-01_overview.xlsx")

#splitting ID and timepoint
call_info$ID = unlist(lapply(1:nrow(call_info), function(x){str_remove(str_extract(call_info$sample_name[x], pattern = "V.*-"), pattern = "-")}))
call_info$TP = unlist(lapply(1:nrow(call_info), function(x){str_remove(str_extract(call_info$sample_name[x], pattern = "T.*_"), pattern = "_")}))

#making the breadth metric - productive rearrangement/total rearragement - from slide 40 of Adaptive
call_info$breadth = call_info$productive_rearrangements/call_info$total_rearrangements

#subsetting
call_info = call_info %>% select(ID, TP, final_call_v3, final_call_spike, final_call_nonspike,
                                   covid_score_v3, covid_score_spike, covid_score_nonspike, breadth)

#merging with the sampleinfo
call_info = merge(call_info, sampleinfo[,c(1,5,6)], by = "ID")

### plotting the score for spike calls across cohorts ###
## the negative calls (falling below threshold) will not be shown in the plot ##

#declaring a universal theme
uni_theme = theme_bw() + theme(axis.text = element_text(size = 14), axis.title = element_text(size = 16),
                               plot.title = element_text(hjust = 0.5, size = 18), legend.position = "none")

#making a subet of the score
spike_call_subset = call_info %>% select(ID, TP, final_call_spike, covid_score_spike, cohort, breakthrough_infect)

#changing cohort names
spike_call_subset$cohort[spike_call_subset$cohort == "B: Treated with Immunotherapy"] = "IT"
spike_call_subset$cohort[spike_call_subset$cohort == "C: Treated with Chemotherapy"] = "CT"
spike_call_subset$cohort[spike_call_subset$cohort == "A: Individuals without cancer"] = "R01 Control"

#changing spike score to zero for those below the call threshold
spike_call_subset$covid_score_spike[!spike_call_subset$final_call_spike == "POSITIVE"] = 0

### making the boxplot of score per group ###

#line plot of the changes in covid scores
covid_score_plot = ggplot(spike_call_subset, aes(x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), y = covid_score_spike, color = cohort)) +
  geom_point(size = 1.5, alpha = 0.5) +
  geom_line(aes(group = ID), color = "gray60", alpha = 0.8) + xlab("Timepoints")+ylab("Spike score")+
  scale_color_manual(values = c("CT"= "#fb5607", "IT"= "#ffbe0b", "R01 Control"= "#4C230A"))+
  geom_boxplot(aes(group = TP), width = 0.7, alpha = 0.5, position = position_dodge(width = 0.6)) +
  facet_wrap(~factor(cohort, c("CT", "IT", "R01 Control"))) + ggtitle("Spike")+
  theme_bw() + theme(axis.text = element_text(size = 14), axis.title = element_text(size = 16), 
                     legend.position = "none",
                     plot.title = element_text(hjust = 0.5, size = 18),
                     strip.text.x = element_text(size = 14, colour = "black"))

#saving
ggsave(filename = "../outputs/covid_score_plots/spike/comb_lineplot.jpeg", plot = covid_score_plot, width = 8, height = 8, dpi = 300)

# #CT
# ct_spike_call_plot = ggplot(data = spike_call_subset[spike_call_subset$cohort == "CT",], 
#        aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
#            color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
#   scale_size_area(max_size = 10)+
#   geom_point(aes(size = covid_score_spike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Chemotherapy - Spike Scores")+
#   scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
#   uni_theme
# 
# #saving
# ggsave(filename = "../outputs/covid_score_plots/spike/CT.jpeg", plot = ct_spike_call_plot, width = 8, height = 12, dpi = 300)
# 
# #IT
# it_spike_call_plot = ggplot(data = spike_call_subset[spike_call_subset$cohort == "IT",], 
#                             aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
#                                 color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
#   scale_size_area(max_size = 10)+
#   geom_point(aes(size = covid_score_spike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Immunotherapy - Spike Scores")+
#   scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
#   uni_theme
# 
# #saving
# ggsave(filename = "../outputs/covid_score_plots/spike/IT.jpeg", plot = it_spike_call_plot, width = 8, height = 12, dpi = 300)
# 
# #HC
# hc_spike_call_plot = ggplot(data = spike_call_subset[spike_call_subset$cohort == "R01 Control",], 
#                             aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
#                                 color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
#   scale_size_area(max_size = 10)+
#   geom_point(aes(size = covid_score_spike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Control - Spike Scores")+
#   scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
#   uni_theme
# 
# #saving
# ggsave(filename = "../outputs/covid_score_plots/spike/control.jpeg", plot = hc_spike_call_plot, width = 8, height = 12, dpi = 300)


### plotting the score for non-spike calls across cohorts ###
## the negative calls (falling below threshold) will not be shown in the plot ##

#making a subet of the score
nonspike_call_subset = call_info %>% select(ID, TP, final_call_nonspike, covid_score_nonspike, cohort, breakthrough_infect)

#changing cohort names
nonspike_call_subset$cohort[nonspike_call_subset$cohort == "B: Treated with Immunotherapy"] = "IT"
nonspike_call_subset$cohort[nonspike_call_subset$cohort == "C: Treated with Chemotherapy"] = "CT"
nonspike_call_subset$cohort[nonspike_call_subset$cohort == "A: Individuals without cancer"] = "R01 Control"

#changing spike score to zero for those below the call threshold
nonspike_call_subset$covid_score_nonspike[!nonspike_call_subset$final_call_nonspike == "POSITIVE"] = 0

#changing breakthrough infection labels
nonspike_call_subset$breakthrough_infect[nonspike_call_subset$breakthrough_infect == "Breakthrough inf."] = "BT infection"
nonspike_call_subset$breakthrough_infect[nonspike_call_subset$breakthrough_infect == "No breakthrough inf."] = "No infection"

### making the boxplot of score per group ###

#line plot of the changes in covid scores
nonspike_score_plot = ggplot(nonspike_call_subset, aes(x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), y = covid_score_nonspike, color = cohort)) +
  geom_point(size = 1.5, alpha = 0.5) +
  geom_line(aes(group = ID), color = "gray60", alpha = 0.8) + xlab("Timepoints")+ylab("Non-spike score")+
  scale_color_manual(values = c("CT"= "#fb5607", "IT"= "#ffbe0b", "R01 Control"= "#4C230A"))+
  geom_boxplot(aes(group = TP), width = 0.7, alpha = 0.5, position = position_dodge(width = 0.6)) +
  facet_grid(rows = vars(breakthrough_infect), cols = vars(factor(cohort, levels = c("CT", "IT", "R01 Control")))) + ggtitle("COVID ")+
  theme_bw() + theme(axis.text = element_text(size = 14), axis.title = element_text(size = 16), 
                     legend.position = "none",
                     plot.title = element_text(hjust = 0.5, size = 18),
                     strip.text.x = element_text(size = 14, colour = "black"),
                     strip.text.y = element_text(size = 14, colour = "black"))

#saving
ggsave(filename = "../outputs/covid_score_plots/spike/comb_lineplot_nonspike.jpeg", plot = nonspike_score_plot, width = 8, height = 8, dpi = 300)


#CT
ct_nonspike_call_plot = ggplot(data = nonspike_call_subset[nonspike_call_subset$cohort == "CT",], 
                            aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_area(max_size = 10)+facet_wrap(~breakthrough_infect)+
  geom_point(aes(size = covid_score_nonspike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Chemotherapy - Non-Spike Scores")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme

#saving
ggsave(filename = "../outputs/covid_score_plots/nonspike/CT.jpeg", plot = ct_nonspike_call_plot, width = 8, height = 10, dpi = 300)

#IT
it_nonspike_call_plot = ggplot(data = nonspike_call_subset[nonspike_call_subset$cohort == "IT",], 
                            aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_area(max_size = 10)+facet_wrap(~breakthrough_infect)+
  geom_point(aes(size = covid_score_nonspike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Immunotherapy - Non-Spike Scores")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme

#saving
ggsave(filename = "../outputs/covid_score_plots/nonspike/IT.jpeg", plot = it_nonspike_call_plot, width = 8, height = 10, dpi = 300)

#HC
hc_nonspike_call_plot = ggplot(data = nonspike_call_subset[nonspike_call_subset$cohort == "R01 Control",], 
                            aes(y = ID, x = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                color = factor(TP, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_area(max_size = 10)+facet_wrap(~breakthrough_infect)+
  geom_point(aes(size = covid_score_nonspike)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Control - Non-Spike Scores")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme

#saving
ggsave(filename = "../outputs/covid_score_plots/nonspike/control.jpeg", plot = hc_nonspike_call_plot, width = 8, height = 10, dpi = 300)

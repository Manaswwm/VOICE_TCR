#### exploring the T cell sequencing outputs from Adaptive - clonality check ####

#importing relevant libraries
library(tidyverse)
library(ggplot2)
library(readxl)

#importing the metainformation associated with the participants
sampleinfo = read.delim("../input_files/sampleinfo.txt", header = TRUE, sep = "\t")

#importing the dataset metainformation -- ALL are TCRB sequences
metainfo_tcrb = read.delim("../input_files/sample_overview_0820.tsv")

## what the columns mean - 
## productive templates - templates that were able to produce a functional protein
## total_rearrangements - VDJ combinations detected
## productive rearrangements - VDJ combinations that were converted to a functional protein (?)
## simpson clonality - how many "clones" exist in the sample --> 0 - completely even sample (all are unique), 1 - monoclonal sample
## so; productive_simpson_clonality - the clonality measure of the productive samples only (?)

#splitting sample ID and timepoint from the first column
metainfo_tcrb$ID = unlist(lapply(1:nrow(metainfo_tcrb), function(x){strsplit(metainfo_tcrb$sample_name[x], "-")[[1]][1]}))
metainfo_tcrb$timepoint = unlist(lapply(1:nrow(metainfo_tcrb), function(x){str_remove(strsplit(metainfo_tcrb$sample_name[x], "-")[[1]][2], "_.*")}))

#rearranging and keeping only certain columns
metainfo_tcrb = metainfo_tcrb[,c(13,14,seq(2,8,by=1))]

#subsetting to get the clonality information
clonality_df = metainfo_tcrb[,c(1,2,8)]

#pivoting wider
#clonality_df = clonality_df %>% pivot_wider(names_from = timepoint, values_from = productive_simpson_clonality)

#adding cohort
clonality_df = merge(clonality_df, sampleinfo[,c("ID", "cohort")], by = "ID")

#changing the simpson clonality name
colnames(clonality_df)[3] = "simpson_stat"

#rounding to 2
clonality_df$simpson_stat = round(clonality_df$simpson_stat, 2)

#changing cohort names
clonality_df$cohort[clonality_df$cohort == "A: Individuals without cancer"] = "Control"
clonality_df$cohort[clonality_df$cohort == "B: Treated with Immunotherapy"] = "Immuno"
clonality_df$cohort[clonality_df$cohort == "C: Treated with Chemotherapy"] = "Chemo"

#### plotting section ####

#declaring a universal theme
uni_theme = theme_bw() + theme(axis.text = element_text(size = 14), axis.title = element_text(size = 16), 
                               legend.position = "none",
                               plot.title = element_text(hjust = 0.5, size = 18))

### individual clonality ###

#control
control_clonality_plot = ggplot(data = clonality_df[clonality_df$cohort == "Control",], 
                                aes(y = ID, x = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                    color = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_continuous(range = c(1, 10),  breaks = seq(0.01, 0.40, by = 0.05), guide = "none")+
  geom_point(aes(size = simpson_stat)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Control samples - clonality measure - TCRB")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme


#immunotherapy
immuno_clonality_plot = ggplot(data = clonality_df[clonality_df$cohort == "Immuno",], 
                               aes(y = ID, x = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                   color = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_continuous(range = c(1, 10),  breaks = seq(0.01, 0.40, by = 0.05), guide = "none")+
  geom_point(aes(size = simpson_stat)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Immunotherapy samples - clonality measure - TCRB")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme


#chemo
chemo_clonality_plot = ggplot(data = clonality_df[clonality_df$cohort == "Chemo",], 
                              aes(y = ID, x = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18")), 
                                  color = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18"))))+
  scale_size_continuous(range = c(1, 10),  breaks = seq(0.01, 0.40, by = 0.05), guide = "none")+
  geom_point(aes(size = simpson_stat)) + xlab("Timepoints")+ylab("ID")+ ggtitle("Chemotherapy samples - clonality measure - TCRB")+
  scale_color_manual(name = "Timepoints", values = c("#ffba08", "#f48c06", "#dc2f02", "#6a040f", "#03071e"))+
  uni_theme


#saving
ggsave(filename = "../outputs/clonality_plots/control.jpeg", plot = control_clonality_plot, width = 8, height = 8, dpi = 600)
ggsave(filename = "../outputs/clonality_plots/immuno.jpeg", plot = immuno_clonality_plot, width = 8, height = 8, dpi = 600)
ggsave(filename = "../outputs/clonality_plots/chemo.jpeg", plot = chemo_clonality_plot, width = 8, height = 8, dpi = 600)


### overall changes in clonality ###

#changing names
clonality_df$cohort[clonality_df$cohort == "Immuno"] = "IT"
clonality_df$cohort[clonality_df$cohort == "Chemo"] = "CT"
clonality_df$cohort[clonality_df$cohort == "Control"] = "R01 Control"

#plotting per cohort boxplot distribution of clonality
clonality_boxplot = ggplot(clonality_df, aes(x = factor(timepoint, levels = c("T0", "T2", "T3", "T11", "T18")), y = simpson_stat, color = cohort)) +
  geom_point(size = 1.5, alpha = 0.5) +
  geom_line(aes(group = ID), color = "gray60", alpha = 0.8) + xlab("Timepoints")+ylab("Clonality measure")+
  scale_color_manual(values = c("CT"= "#fb5607", "IT"= "#ffbe0b", "R01 Control"= "#4C230A"))+
  geom_boxplot(aes(group = timepoint), width = 0.7, alpha = 0.5, position = position_dodge(width = 0.6)) +
  facet_wrap(~factor(cohort, c("CT", "IT", "R01 Control"))) + ggtitle("Clonality distribution per cohort")+
  theme_bw() + theme(axis.text = element_text(size = 14), axis.title = element_text(size = 16), 
                     legend.position = "none",
                     plot.title = element_text(hjust = 0.5, size = 18),
                     strip.text.x = element_text(size = 14, colour = "black"))

#saving
ggsave(filename = "../outputs/clonality_plots/overall_clonality.jpeg", width = 10, height = 8, dpi = 300, plot = clonality_boxplot)

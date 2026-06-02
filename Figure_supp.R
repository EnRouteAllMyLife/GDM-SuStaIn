library(tidyverse)

#### Supplementary ####

df_dic = readxl::read_excel("/Users/luchen/Documents/Xi/SuStaIn/Data/cdk_dic.xlsx")|>
  filter(take == 1)|>
  select(region, meaning,lobe)
df = read_csv("/Users/luchen/Documents/Xi/SuStaIn/Data/prob_table_roi.csv",show_col_types = FALSE)|>
  left_join(df_dic, join_by(biomarker ==region))|>
  mutate(meaning = factor(meaning,
                          levels = c("Insula",
                                     
                                     "Posterior",
                                     "Caudal Anterior",
                                     "Rostral Anterior",
                                     "Isthmus",
                                     
                                     "Lateral Occipital",
                                     "Cuneus",
                                     "Lingual",
                                     "Pericalcarine",
                                     
                                     "Inferior Parietal",
                                     "Supramarginal",
                                     "Superior Parietal",
                                     "Precuneus",
                                     "Postcentral",
                                     
                                     "Superior Temporal",
                                     "Middle Temporal",
                                     "Inferior Temporal",
                                     "Fusiform",
                                     "Transverse Temporal",
                                     "Banks of the Superior Temporal Sulcus",
                                     "Entorhinal",
                                     "Parahippocampal",
                                     "Temporal Pole",
                                     
                                     "Rostral Middle Frontal",
                                     "Pars Triangularis",
                                     "Pars Orbitalis",
                                     "Super Frontal",
                                     "Pars Opercularis",
                                     "Caudal Middle Frontal",
                                     "Frontal Pole",
                                     "Paracentral",
                                     "Precentral",
                                     "Lateral Orbitofrontal",
                                     "Medial Orbitofrontal")))|>
  mutate(lobe = factor(lobe, 
                       levels = c("Insula","Cingulate","Occipital",
                                  "Parietal","Temporal","Frontal")),
         subtype = case_match(subtype,
                              2 ~ "Subtype 1 (CVS = 0.86)",
                              1 ~ "Subtype 2 (CVS = 0.87)"))

p = ggplot(df, aes(x = stage, y = meaning, fill = prob)) +
  geom_tile() +                               # use tile instead of raster
  facet_wrap(~ subtype, ncol = 2) +
  scale_fill_gradient(low = "white", high = "red") +
  coord_fixed() +                             # <- makes cells square
  labs(x = "SuStaIn stage", y = NULL, fill = "Probability") +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    # Bold axis titles
    #axis.title.x = element_text(face = "bold"),
    #axis.title.y = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold",size = 7),
    
    # Bold facet strip titles
    strip.text = element_text(face = "bold"), 
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"),
  )
p
#### Butterfly ####
df_roi = read_csv("/Users/luchen/Documents/Xi/SuStaIn/Data/df_adj_with_sustain_roi.csv",show_col_types = FALSE)
df = read_csv("./sim_lobe_1111/df_adj_clean.csv",show_col_types = FALSE)|>
  filter(!is.na(subtype))|>
  inner_join(df_roi, join_by("SubID"))

df |>
  mutate(
    subtype = factor(subtype,
                     levels = c(1, 2),
                     labels = c("Subtype 1", "Subtype 2"))
  ) |>
  group_by(subtype, stage) |>
  summarise(cnt = n(), .groups = "drop") |>
  mutate(cnt_plot = ifelse(subtype == "Subtype 1", -cnt, cnt))|>
  ggplot(aes(x = cnt_plot, y = factor(stage), fill = subtype)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.6) +
  geom_text(aes(label = cnt),size = 3)+
  scale_x_continuous(labels = abs) +  # show positive values on both sides
  
  scale_fill_manual(
    values = c(
      "Subtype 1" = "#F1C40F",   # your yellow
      "Subtype 2" = "#6C5CE7"    # your purple
    )
  ) +
  
  labs(
    x = "Number of participants",
    y = "SuStaIn stage"
  )


df |>
  mutate(subtype = factor(subtype_roi, levels = c(1,2), labels = c("Subtype 1","Subtype 2")),
         stage = stage_roi) |>
  group_by(subtype, stage) |>
  summarise(cnt = n(), .groups = "drop") |>
  mutate(cnt_plot = ifelse(subtype == "Subtype 1", -cnt, cnt))|>
  ggplot(aes(x = cnt_plot, y = factor(stage), fill = subtype)) +
  geom_col(width = 0.6) +
  geom_vline(xintercept = 0, color = "black", linewidth = 0.6) +
  geom_text(aes(label = cnt),size = 3)+
  scale_x_continuous(labels = abs) +  # show positive values on both sides
  
  scale_fill_manual(
    values = c(
      "Subtype 1" = "#F1C40F",   # your yellow
      "Subtype 2" = "#6C5CE7"    # your purple
    )
  ) +
  
  labs(
    x = "Number of participants",
    y = "SuStaIn stage"
  )



df|>
  mutate(subtype_roi = factor(subtype_roi, levels = c(1,2), labels = c("Subtype 1","Subtype 2")))|>
  group_by(subtype_roi, stage_roi)|>
  summarise(cnt = n(),.groups = "keep")|>
  ggplot(aes(x = stage_roi, y = cnt,fill = subtype_roi))+
  geom_col(position = "dodge")

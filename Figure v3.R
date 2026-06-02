library(tidyverse)
library(ggseg)
library(patchwork)
library(ggeffects)
#library(plotly)
library(tidytext)
library(ggalluvial)
#### Figure 1 3D density ####

df <- tidyr::expand_grid(
  group = factor(c("HC", "Subtype A", "Subtype B"),
                 levels = c("HC", "Subtype A", "Subtype B")),
  stage = 0:10
) |>
  mutate(
    prob = case_when(
      group == "HC" ~ pmax(0, 0.25 - 0.01 * stage),
      group == "Subtype A" ~ dnorm(stage, mean = 2.0, sd = 2),
      group == "Subtype B" ~ dnorm(stage, mean = 8.0, sd = 2.2)
    )
  ) |>
  group_by(group) |>
  mutate(prob = prob / sum(prob)) |>
  ungroup()


subtype_cols <- c(
  "HC" = "#808080",
  "Subtype A" = "#5b2a86",
  "Subtype B" = "#F6BE00"
)

# hex -> rgba string
hex_to_rgba <- function(hex, alpha = 0.9) {
  hex <- gsub("#", "", hex)
  r <- strtoi(substr(hex, 1, 2), 16L)
  g <- strtoi(substr(hex, 3, 4), 16L)
  b <- strtoi(substr(hex, 5, 6), 16L)
  sprintf("rgba(%d,%d,%d,%.3f)", r, g, b, alpha)
}

prisms_to_mesh <- function(df_g, y_center, rgba_col, bar_w, bar_d) {
  
  X <- Y <- Z <- numeric(0)
  I <- J <- K <- integer(0)
  hover_text <- character(0)
  vertex_cols <- character(0)
  
  # triangle template for one prism (local 0..7)
  i0 <- c(0, 0, 4, 4,  0, 0, 1, 1,  2, 2, 3, 3)
  j0 <- c(1, 2, 5, 6,  3, 7, 5, 6,  3, 7, 0, 4)
  k0 <- c(2, 3, 6, 7,  7, 4, 6, 2,  7, 4, 1, 5)
  
  for (r in seq_len(nrow(df_g))) {
    
    st <- df_g$stage[r]
    pr <- df_g$prob[r]
    g  <- as.character(df_g$group[r])
    
    x0 <- st - bar_w / 2
    x1 <- st + bar_w / 2
    y0 <- y_center - bar_d / 2
    y1 <- y_center + bar_d / 2
    
    # 8 vertices
    x <- c(x0, x1, x1, x0,  x0, x1, x1, x0)
    y <- c(y0, y0, y1, y1,  y0, y0, y1, y1)
    z <- c(0,  0,  0,  0,   pr, pr, pr, pr)
    
    off <- length(X)
    
    X <- c(X, x)
    Y <- c(Y, y)
    Z <- c(Z, z)
    
    I <- c(I, i0 + off)
    J <- c(J, j0 + off)
    K <- c(K, k0 + off)
    
    ht <- sprintf("Stage: %d<br>Group: %s<br>Prob: %.3f", st, g, pr)
    hover_text <- c(hover_text, rep(ht, 8))
    
    # force same color for every vertex
    vertex_cols <- c(vertex_cols, rep(rgba_col, 8))
  }
  
  list(
    x = X, y = Y, z = Z,
    i = I, j = J, k = K,
    text = hover_text,
    vertexcolor = vertex_cols
  )
}


p <- plot_ly()

group_levels <- levels(df$group)
y_map <- setNames(seq_along(group_levels), group_levels)

bar_w <- 0.85
bar_d <- 0.35

for (g in group_levels) {
  
  df_g <- df |> filter(group == g) |> arrange(stage)
  rgba <- hex_to_rgba(subtype_cols[[g]], alpha = 0.90)
  
  mesh <- prisms_to_mesh(
    df_g = df_g,
    y_center = y_map[[g]],
    rgba_col = rgba,
    bar_w = bar_w,
    bar_d = bar_d
  )
  
  p <- p |>
    add_trace(
      type = "mesh3d",
      x = mesh$x, y = mesh$y, z = mesh$z,
      i = mesh$i, j = mesh$j, k = mesh$k,
      vertexcolor = mesh$vertexcolor,   # <-- THIS forces the subtype color
      hoverinfo = "text",
      text = mesh$text,
      showscale = FALSE,
      name = g,
      lighting = list(ambient = 0.8, diffuse = 0.3, specular = 0.05, roughness = 0.9)
    )
}

p <- p |>
  layout(
    scene = list(
      xaxis = list(title = list(
        text = "<b>SuStaIn stage</b>",
        font = list(size = 18)
      ), dtick = 1,
      showbackground = TRUE,
      backgroundcolor = "rgba(240,240,240,0.4)",
      showline = TRUE,
      linecolor = "black",
      linewidth = 2,
      mirror = TRUE),
      yaxis = list(
        title = "",
        tickmode = "array",
        tickvals = unname(y_map),
        ticktext = names(y_map),
        showbackground = TRUE,
        backgroundcolor = "rgba(240,240,240,0.4)",
        showline = TRUE,
        linecolor = "grey",
        linewidth = 2,
        mirror = TRUE
      ),
      zaxis = list(
        title = list(
          text = "<b>Probability</b>",
          font = list(size = 18)
        ),
        showbackground = TRUE,
        backgroundcolor = "rgba(240,240,240,0.4)",
        showline = TRUE,
        linecolor = "black",
        linewidth = 2,
        mirror = TRUE
      ),
      camera = list(eye = list(x = 1.6, y = -1.6, z = 1.1))
    ),
    margin = list(l = 0, r = 0, b = 0, t = 10),
    legend = list(orientation = "h")
  )

p

#### Figure 2 Panel a ####

##### Heat Map ######
df = read_csv("/Users/luchen/Documents/Xi/SuStaIn/Data/prob_table.csv",show_col_types = FALSE)|>
  mutate(
         biomarker = case_match(biomarker,
                                "insula" ~ "Insula",
                                "cingulate" ~ "Cingulate",
                                "occipital" ~ "Occipital lobe",
                                "parietal" ~ "Parietal lobe",
                                "temporal" ~ "Temporal lobe",
                                "frontal" ~ "Frontal lobe"),
         biomarker = factor(biomarker, 
                            levels = c(
                                       "Insula","Cingulate",
                                       "Occipital lobe","Parietal lobe",
                                       "Temporal lobe", "Frontal lobe")),
         subtype = case_match(subtype,
                              1 ~ "Subtype 1 (CVS = 0.93)",
                              2 ~ "Subtype 2 (CVS = 0.95)"))

p = ggplot(df, aes(x = stage, y = biomarker, fill = prob)) +
  geom_tile() +                               # use tile instead of raster
  facet_wrap(~ subtype, ncol = 1) +
  scale_fill_gradient(low = "white", high = "red") +
  coord_fixed() +                             # <- makes cells square
  labs(x = "SuStaIn stage", y = NULL, fill = "Probability") +
  scale_x_continuous(breaks=1:6 )+
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    # Bold axis titles
    axis.title.x = element_text(face = "bold"),
    axis.title.y = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold"),
    
    # Bold facet strip titles
   strip.text = element_text(face = "bold"), 
   panel.background = element_rect(fill = "transparent", colour = NA),
   plot.background  = element_rect(fill = "transparent", colour = NA),
   legend.background = element_rect(fill = "transparent"),
   legend.key = element_rect(fill = "transparent"),
  )
p

##### Brain map ####
# https://surfer.nmr.mgh.harvard.edu/fswiki/CorticalParcellation

temporal = c("bankssts",
             "entorhinal",
             "fusiform",
             "inferior temporal",
             "middle temporal",
             "parahippocampal",
             "superior temporal",
             "temporal pole",
             "transverse temporal")
parietal = c("inferior parietal",
             "postcentral",
             "precuneus",
             "superior parietal",
             "supramarginal"
)
occipital = c("cuneus",
              "lateral occipital",
              "lingual",
              "pericalcarine")
frontal = c("caudal middle frontal",
            "lateral orbitofrontal",
            "medial orbitofrontal",
            "paracentral",
            "pars opercularis",
            "pars orbitalis",
            "pars triangularis",
            "precentral",
            "rostral middle frontal",
            "superior frontal",
            "frontal pole")
cingulate = c("caudal anterior cingulate",
              "isthmus cingulate",
              "posterior cingulate",
              "rostral anterior cingulate")
insula = c("insula")


brain_map = function(region_list, title,view = c("left lateral","left medial")){
  p = tibble(region = region_list,
             p = 1) |>
    ggplot() +
    geom_brain(atlas = dk()
               ,position = position_brain(view)
               #,position = position_brain(view ~ hemi)
               ,hemi = "left"
               ,mapping = aes(fill = p)
               ,alpha = 0.9
               ,show.legend = FALSE)+
    theme_void(base_size = 6)+
    labs(title = title)+
    theme(
      plot.title = element_text(hjust = 0.5),
      panel.background = element_rect(fill = "transparent", colour = NA),
      plot.background  = element_rect(fill = "transparent", colour = NA),
      legend.background = element_rect(fill = "transparent"),
      legend.key = element_rect(fill = "transparent"),
    )+
    scale_fill_gradientn(colours = c("royalblue","firebrick","goldenrod"), 
                         na.value="white")
  return(p)
}

# Subtype 1: insula → cingulate → occipital → parietal → frontal → temporal

p1 = brain_map(c(insula),
               title = "Stage 1",view = "left lateral")
p2 = brain_map(c(insula,cingulate),
               title = "Stage 2",view = "left lateral")
p3 = brain_map(c(insula,cingulate,occipital),
               title = "Stage 3",view = "left lateral") 
p4 = brain_map(c(insula,cingulate,occipital,parietal),
               title = "Stage 4",view = "left lateral")
p5 = brain_map(c(insula,cingulate,occipital,parietal,frontal),
               title = "Stage 5",view = "left lateral")
p6 = brain_map(c(insula,occipital,parietal,temporal,frontal,cingulate),
               title = "Stage 6",view = "left lateral") 
p11 = brain_map(c(insula),
               title = "",view = "left medial")
p12 = brain_map(c(insula,cingulate),
               title = "",view = "left medial")
p13 = brain_map(c(insula,cingulate,occipital),
               title = "",view = "left medial") 
p14 = brain_map(c(insula,cingulate,occipital,parietal),
               title = "",view = "left medial")
p15 = brain_map(c(insula,cingulate,occipital,parietal,frontal),
               title = "",view = "left medial")
p16 = brain_map(c(insula,occipital,parietal,temporal,frontal,cingulate),
               title = "",view = "left medial") 

subtype1 = p1 + p2 + p3 + p4 + p5 + p6+
  p11+ p12 + p13 + p14 + p15 + p16+plot_layout(ncol = 6)&
  theme(
    plot.background  = element_rect(fill = "transparent", colour = NA),
    panel.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.key = element_rect(fill = "transparent", colour = NA)
  )
# Subtype 2: frontal → temporal → parietal → occipital → insula → cingulate

p1 = brain_map(c(frontal),
               title = "Stage 1",view = "left lateral")
p2 = brain_map(c(frontal,temporal),
               title = "Stage 2",view = "left lateral")
p3 = brain_map(c(frontal,temporal,parietal),
               title = "Stage 3",view = "left lateral")
p4 = brain_map(c(frontal,temporal,parietal,occipital),
               title = "Stage 4",view = "left lateral")
p5 = brain_map(c(frontal,temporal,parietal,occipital,insula),
               title = "Stage 5",view = "left lateral")
p6 = brain_map(c(frontal,parietal,temporal,occipital,cingulate,insula),
               title = "Stage 6",view = "left lateral")
p11 = brain_map(c(frontal),
               title = "",view = "left medial")
p12 = brain_map(c(frontal,temporal),
               title = "",view = "left medial")
p13 = brain_map(c(frontal,temporal,parietal),
               title = "",view = "left medial")
p14 = brain_map(c(frontal,temporal,parietal,occipital),
               title = "",view = "left medial")
p15 = brain_map(c(frontal,temporal,parietal,occipital,insula),
               title = "",view = "left medial")
p16 = brain_map(c(frontal,parietal,temporal,occipital,cingulate,insula),
               title = "",view = "left medial")

subtype2 = p1 + p2 + p3 + p4 + p5 + p6+
  p11+ p12 + p13 + p14 + p15 + p16+plot_layout(ncol = 6)&
  theme(
    plot.background  = element_rect(fill = "transparent", colour = NA),
    panel.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.key = element_rect(fill = "transparent", colour = NA)
  )

p + (subtype1/subtype2) + 
  plot_layout(widths = c(1, 3), heights = c(1, 1))&
  theme(
    plot.background  = element_rect(fill = "transparent", colour = NA),
    panel.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.key = element_rect(fill = "transparent", colour = NA)
  )


ggsave(
  "./Fig/sustain_gdm_figure2a.png",
  dpi = 1200,
  bg = "transparent",
 # width = 7, height = 3
)


#### Figure 2 Panel b ####

##### Confusion Matrix #######

df_roi = read_csv("/Users/luchen/Documents/Xi/SuStaIn/Data/df_adj_with_sustain_roi_0419.csv",show_col_types = FALSE)
df = read_csv("./sim_lobe_0419_v5/df_adj_clean.csv",show_col_types = FALSE)|>
  filter(!is.na(subtype))|>
  inner_join(df_roi, join_by("SubID"))


conf_mat =
  table(df$subtype, df$subtype_roi) |>
  as.data.frame()

colnames(conf_mat) = c("Lobe_Subtype", "ROI_Subtype", "Count")


a = conf_mat|>
  ggplot(aes(x = ROI_Subtype, y = Lobe_Subtype, fill = Count)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = Count), fontface = "bold") +
  scale_fill_gradient(low = "#f7f7f7", high = "#d7301f") +
  labs(
    x = "ROI-level subtype",
    y = "Lobe-level subtype"
  )+
  theme_bw()+
  theme(axis.text.y = element_text(face = "bold"),
        axis.text.x = element_text(face = "bold"),
        legend.position = "none",
        panel.grid = element_blank(),
        panel.background = element_rect(fill = "transparent", colour = NA),
        plot.background  = element_rect(fill = "transparent", colour = NA),
        legend.background = element_rect(fill = "transparent"),
        legend.key = element_rect(fill = "transparent"))
a


##### Alluvial #####

c = ggplot(conf_mat,
           aes(axis1 = Lobe_Subtype, axis2 = ROI_Subtype, y = Count)) +
  geom_alluvium(aes(fill = Lobe_Subtype), width = 0.2, alpha = 0.8) +
  geom_stratum(width = 0.2, fill = "grey90", color = "grey40") +
  geom_text(stat = "stratum", aes(label = after_stat(stratum))) +
  scale_x_discrete(limits = c("Lobe-level", "ROI-level"), expand = c(.08, .08)) +
  scale_fill_manual(values = c("#F6BE00","#5b2a86"))+
  labs(
    x = NULL,
    y = NULL,
    fill = NULL
  ) +
  theme_bw() +
  theme(
    axis.line.x = element_blank(),
    axis.ticks.x = element_blank(),
    legend.position = "none", 
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"))
c

a/c &
  theme(
    plot.background  = element_rect(fill = "transparent", colour = NA),
    panel.background = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent", colour = NA),
    legend.key = element_rect(fill = "transparent", colour = NA)
  )
ggsave(
  "./Fig/sustain_gdm_figure2bc.png",
  dpi = 1200,
  bg = "transparent",
  width = 3, height = 4
)


##### Stage Level ##### 

df |>
  mutate(
    subtype = factor(subtype,
                     levels = c(1, 2),
                     labels = c("Subtype 1", "Subtype 2")),
    stage = factor(stage)
  ) |>
  filter(!is.na(subtype), subtype != "HC") |>
  ggplot(aes(x = stage, fill = subtype)) +
  geom_bar(width = 0.75, alpha = 0.9, color = NA) +
  facet_wrap(~ subtype, ncol = 1, scales = "free_y") +
  scale_fill_manual(
    values = c(
      "Subtype 1" = "#F6BE00",
      "Subtype 2" = "#5b2a86"
    )
  ) +
  labs(
    x = "Stage",
    y = "Count"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "none",
    strip.background = element_rect(fill = "grey85", color = "grey50"),
    strip.text = element_text(face = "bold", color = "black"),
    panel.border = element_rect(color = "grey40", fill = NA),
    axis.text = element_text(color = "black"),
    axis.title = element_text(color = "black")
  )
ggsave(
  "./Fig/sustain_gdm_figure2b.png",
  dpi = 1200,
  bg = "transparent",
  # width = 6, height = 8
)


##### Dumbbell ####



# Subtype 1: insula → cingulate → occipital → parietal → frontal → temporal
# Subtype 2: frontal → temporal → parietal → occipital → insula → cingulate
plot_df =
  tribble(
    ~Subtype,     ~Lobe,        ~ROI, ~LOBE,
    "Subtype 1",  "Insula",      0.03, 0.0,
    "Subtype 1",  "Cingulate",   0.45,  0.2,
    "Subtype 1",  "Occipital",   0.24,  0.4,
    "Subtype 1",  "Parietal",    0.43,  0.6,
    "Subtype 1",  "Frontal",     0.69,  0.8,
    "Subtype 1",  "Temporal",    0.59,  1.0,
    
    
    "Subtype 2",  "Frontal",     0.35,  0.0,
    "Subtype 2",  "Temporal",    0.49,  0.2,
    "Subtype 2",  "Parietal",    0.42,  0.4,
    "Subtype 2",  "Occipital",   0.62,  0.6,
    "Subtype 2",  "Insula",      0.97,  0.8,
    "Subtype 2",  "Cingulate",   0.89,  1.0,
    
    
  )

tau_df =
  plot_df |>
  group_by(Subtype) |>
  summarise(
    tau = cor(ROI, LOBE, method = "kendall"),
    .groups = "drop"
  ) |>
  mutate(
    Subtype_lab = paste0(Subtype, " (Kendall's \u03C4 = ", sprintf("%.2f", tau), ")")
  )

plot_df =
  plot_df |>
  left_join(tau_df, by = "Subtype")|>
  mutate(Lobe_ord = reorder_within(Lobe, LOBE, Subtype_lab))

b =  ggplot(plot_df, aes(y = Lobe_ord)) +
  geom_segment(
    aes(x = ROI, xend = LOBE, yend = Lobe_ord),
    linewidth = 1,
    color = "grey65"
  ) +
  geom_point(aes(x = LOBE, shape = "Lobe-level"),stroke = 1.1,fill = "white" ) +
  geom_point(aes(x = ROI, shape = "ROI-level")) +
  facet_wrap(~Subtype_lab, ncol = 2, scales = "free_y") +
  scale_y_reordered() +
  scale_x_continuous(
    limits = c(-0.02, 1.05),
    breaks = seq(0, 1, by = 0.2)
  ) +
  scale_shape_manual(values = c("Lobe-level" = 24,"ROI-level" = 16)) +
  labs(
    x = "Normalized event position",
    y = NULL,
    shape = NULL
  ) +
  theme_bw()+
  theme(
    panel.spacing.x = unit(1.2, "cm"),
    strip.text = element_text(face = "bold"),
    axis.text.y = element_text(face = "bold"),
    legend.position = "bottom",
    panel.grid = element_blank(),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"))


b
ggsave(
  "./Fig/sustain_gdm_figure2d.png",
  dpi = 1200,
  bg = "transparent",
  width = 8, height = 4
)

ggsave(
  "./Fig/sustain_gdm_figure2d.png",
  dpi = 1200,
  bg = "transparent",
  width = 6.5, height = 4.5
)

df |>
  mutate(subtype = factor(subtype,levels = c(1,2),labels = c("Subtype 1","Subtype 2")))|>
  filter(subtype != "HC") |>
  ggplot(aes(x = stage, fill = subtype)) +
  geom_bar(alpha = 0.8) +
  scale_fill_manual(values = c( "#5b2a86","#F6BE00"))+
  facet_wrap(~subtype, ncol = 1) +
 # facet_grid(rows= vars(subtype)) + # Use vars() not var()
  theme(legend.position = "none",panel.grid = element_blank())

ggsave(
  "./Fig/sustain_gdm_figure2b.png",
  dpi = 1200,
  bg = "transparent",
  width = 3, height = 4
)


#### Figure 2 Panel e ####

col_sub1 <- "#F4D03F"   # Yellow
col_sub2 <- "#884EA0"   # Purple

load('/Users/luchen/Documents/Xi/SuStaIn/Data/df_long.RData')
df_sub = df_long|> filter(subtype != "HC")
theme_set(theme_bw() + theme(panel.grid = element_blank())) 

##### Cingulate CT ######
fit_lmm = lme4::lmer(
  cingulate_thick_z ~ sex + age_bl+eventname* subtype  + (1 | SubID),
  data = df_sub
)
# Generate predicted marginal effects
pred_df <- ggpredict(fit_lmm, terms = c("eventname", "subtype"),
                     condition = c(age_bl = mean(df_sub$age_bl),
                                   sex = 1))

# Plot
p1 = ggplot(pred_df, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1.1) +
  ylim(-1.4,1.2)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), 
              alpha = 0.2, color = NA) +
  labs(
    x = "Time from Baseline (yrs)",
    y = "Predicted Values",
    color = "Subtype",
    fill = "Subtype",
    title = "Cingulate (CT)"
  )


p_cingulate_clean = p1 + scale_color_manual(values = c("Subtype 1" = col_sub1,
                                                    "Subtype 2" = col_sub2)) +
  scale_fill_manual(values = c("Subtype 1" = adjustcolor(col_sub1, alpha.f=.3),
                               "Subtype 2" = adjustcolor(col_sub2, alpha.f=.3)))+ 
  theme(legend.position = "none")

brain_plot = tibble(region = c(cingulate),
                    p = 1) |>
  ggplot() +
  geom_brain(atlas = dk()
             ,position = position_brain(c("left lateral","left medial"))
             ,mapping = aes(fill = p)
             ,alpha = 0.9
             ,show.legend = FALSE)+
  theme_void(base_size = 6)+
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(0,0,0,0),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"),
  )+
  scale_fill_gradientn(colours = c("royalblue","firebrick","goldenrod"), 
                       na.value="white")

p_cingulate_clean  +
  inset_element(
    brain_plot,
    left = 0.01,bottom = 0.05,right = 0.40,top = 0.20,align_to = "panel"  )

ggsave(
  "./Fig/sustain_gdm_figure2e_cingulate.png",
  dpi = 1200,
  bg = "transparent",
  width = 3, height = 2.5
)


##### Insula CT ######
fit_lmm <- lme4::lmer(
  insula_thick_z ~ sex + age_bl+eventname* subtype  + (1 | SubID),
  data = df_sub
)
# Generate predicted marginal effects
pred_df <- ggpredict(fit_lmm, terms = c("eventname", "subtype"),
                     condition = c(age_bl = mean(df_sub$age_bl),
                                   sex = 1))

# Plot
p2 = ggplot(pred_df, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1.1) +
  ylim(-1.4,1.2)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), 
              alpha = 0.2, color = NA) +
  labs(
    x = "Time from Baseline (yrs)",
    y = "Predicted Values",
    color = "Subtype",
    fill = "Subtype",
    title = "Insula (CT)"
  )


p_insula_clean = p2 + scale_color_manual(values = c("Subtype 1" = col_sub1,
                                                    "Subtype 2" = col_sub2)) +
  scale_fill_manual(values = c("Subtype 1" = adjustcolor(col_sub1, alpha.f=.3),
                               "Subtype 2" = adjustcolor(col_sub2, alpha.f=.3)))+ 
  theme(axis.title.y = element_blank()
        ,legend.position = "none")

brain_plot = tibble(region = c(insula),
                    p = 1) |>
  ggplot() +
  geom_brain(atlas = dk()
             ,position = position_brain(c("left lateral","left medial"))
             ,mapping = aes(fill = p)
             ,alpha = 0.9
             ,show.legend = FALSE)+
  theme_void(base_size = 6)+
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(0,0,0,0),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"),
  )+
  scale_fill_gradientn(colours = c("royalblue","firebrick","goldenrod"), 
                       na.value="white")

p_insula_clean +
  inset_element(
    brain_plot,
    left = 0.01,bottom = 0.05,right = 0.40,top = 0.20,align_to = "panel")

ggsave(
  "./Fig/sustain_gdm_figure2e_insula.png",
  dpi = 1200,
  bg = "transparent",
  width = 3, height = 2.5
)


##### Occipital BV ######
load('/Users/luchen/Documents/Xi/SuStaIn/Data/df_sub.RData')
fit_lmm <- lme4::lmer(
  occipital_vol_z ~ sex + age_bl+ smri_vol_scs_intracranialv + eventname* subtype  + (1 | SubID),
  data = df_sub
)
# Generate predicted marginal effects
pred_df <- ggpredict(fit_lmm, terms = c("eventname", "subtype"),
                     condition = c(age_bl = mean(df_sub$age_bl),
                                   smri_vol_scs_intracranialv = mean(df_sub$smri_vol_scs_intracranialv),
                                   sex = 1))

# Plot
p3 = ggplot(pred_df, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1.1) +
  ylim(-1.4,1.2)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), 
              alpha = 0.2, color = NA) +
  labs(
    x = "Time from Baseline (yrs)",
    y = "Predicted Values",
    color = "Subtype",
    fill = "Subtype",
    title = "Occipital (BV)"
  )


p_occipital_clean = p3 + scale_color_manual(values = c("Subtype 1" = col_sub1,
                                                    "Subtype 2" = col_sub2)) +
  scale_fill_manual(values = c("Subtype 1" = adjustcolor(col_sub1, alpha.f=.3),
                               "Subtype 2" = adjustcolor(col_sub2, alpha.f=.3)))+ 
  theme(axis.title.y = element_blank()
        ,legend.position = "none"
  )

brain_plot = tibble(region = c(occipital),
                    p = 1) |>
  ggplot() +
  geom_brain(atlas = dk()
             ,position = position_brain(c("left lateral","left medial"))
             ,mapping = aes(fill = p)
             ,alpha = 0.9
             ,show.legend = FALSE)+
  theme_void(base_size = 6)+
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.margin = margin(0,0,0,0),
    panel.background = element_rect(fill = "transparent", colour = NA),
    plot.background  = element_rect(fill = "transparent", colour = NA),
    legend.background = element_rect(fill = "transparent"),
    legend.key = element_rect(fill = "transparent"),
  )+
  scale_fill_gradientn(colours = c("royalblue","firebrick","goldenrod"), 
                       na.value="white")

p_occipital_clean +
  inset_element(
    brain_plot,
    left = 0.01,bottom = 0.05,right = 0.40,top = 0.20,align_to = "panel")

ggsave(
  "./Fig/sustain_gdm_figure2e_occipital.png",
  dpi = 1200,
  bg = "transparent",
  width = 3, height = 2.5
)


##### OCD #####

df_sub = df_long|>  filter(subtype != "HC",eventname %in% c(0,2,4))

fit_lmm <- lme4::glmer(
  ocd_c~ sex + age_bl+ race + household_income + pubertal_stage + parental_education+ eventname* subtype  + (1 | SubID),
  data = df_sub
)
# Generate predicted marginal effects
pred_df <- ggpredict(fit_lmm, terms = c("eventname", "subtype"),
                     condition = c(age_bl = mean(df_sub$age_bl),
                                   sex = 1))
# Plot
p4 = ggplot(pred_df, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1.1) +
  # ylim(-1.4,1.2)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), 
              alpha = 0.2, color = NA) +
  labs(
    x = "Time from Baseline (yrs)",
    y = "Predicted Values",
    color = "Subtype",
    fill = "Subtype",
    title = "OCD"
  ) +scale_color_manual(values = c("Subtype 1" = col_sub1,
                                   "Subtype 2" = col_sub2)) +
  
  scale_fill_manual(values = c("Subtype 1" = adjustcolor(col_sub1, alpha.f=.3),
                               "Subtype 2" = adjustcolor(col_sub2, alpha.f=.3)))+
  theme(axis.title.y = element_blank()
      #  ,legend.position = "none"
  )

p4

ggsave(
  "./Fig/sustain_gdm_figure2e_OCD.png",
  dpi = 1200,
  bg = "transparent",
  width = 4.2, height = 2.5
)


##### Anxiety #####
df_sub = df_long|>  filter(subtype != "HC",eventname %in% c(0,2,4))

fit_lmm <- lme4::glmer(
  anxiety_c~ sex + age_bl+ race + household_income + pubertal_stage + parental_education+ eventname* subtype  + (1 | SubID),
  data = df_sub
)
# Generate predicted marginal effects
pred_df <- ggpredict(fit_lmm, terms = c("eventname", "subtype"),
                     condition = c(age_bl = mean(df_sub$age_bl),
                                   sex = 1))
# Plot
p5 = ggplot(pred_df, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1.1) +
  # ylim(-1.4,1.2)+
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high, fill = group), 
              alpha = 0.2, color = NA) +
  labs(
    x = "Time from Baseline (yrs)",
    y = "Predicted Values",
    color = "Subtype",
    fill = "Subtype",
    title = "Anxiety"
  ) +scale_color_manual(values = c("Subtype 1" = col_sub1,
                                   "Subtype 2" = col_sub2)) +
  
  scale_fill_manual(values = c("Subtype 1" = adjustcolor(col_sub1, alpha.f=.3),
                               "Subtype 2" = adjustcolor(col_sub2, alpha.f=.3)))+
  theme(axis.title.y = element_blank()
        #,legend.position = "none"
  )

p5

ggsave(
  "./Fig/sustain_gdm_figure2e_anxiety.png",
  dpi = 1200,
  bg = "transparent",
  width = 4.2, height = 2.5
)



p5

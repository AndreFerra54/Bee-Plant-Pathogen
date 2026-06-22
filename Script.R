#SCRIPT AND EXCEL FILE MUST BE PLACED IN THE SAME DIRECTORY
#FOLLOW INDENTS FOR DIFFERENT ANALYSIS
#R version > 3.4 should be ok

# 0 - LOAD PACKAGES AND DATA ----
#You can collapse and run this whole section as its only purpose is to
#prepare the R-environment

packages <- c(
  "openxlsx", "readxl", "writexl", "dplyr", "tidyr", "purrr", "tibble", # Operate with data
  "glmmTMB", "performance", "emmeans", "vegan", "bipartite", # Analysis
  "ggplot2", "ggbreak", "viridis", "sjPlot", "circlize", # Plots
  "beepr", "here" #Wake up!
)

#Check if needed


#Function to check the packages
install_if_missing <- function(pkg) {
  if (!requireNamespace(pkg, quietly = T)) {
    install.packages(pkg)
  }
}

#Install missing packages
invisible(lapply(packages, install_if_missing))

#Load the packages
invisible(
  lapply(packages, function(pkg) {
    suppressPackageStartupMessages(library(pkg, character.only = T))
  })
)


#Create folders to save results and figures
directory <- c("figures", "results")
for(name in directory) {
  if (!dir.exists(name)){
    dir.create(name)
  }else{
    print("dir already exists")
  }
}


#Clean the environment
rm(list = ls())


#Is the directory correct?
#The folder in which BOTH the .R and .xlsx are stored
here()


#Load dataset
df <- read.xlsx("Dataset_Ferpecle.xlsx", sheet = "Analysis")
metadata <- read.xlsx("Dataset_Ferpecle.xlsx", sheet = "Metadata")

#Transform into factors certain columns
df <- df %>%
  mutate(across(
    c(Year, Stage, Plot, 
      Plant_F, Plant_G, Plant_Sp, 
      Bee_F, Bee_G, Bee_Sp, Bee_Type, 
      Sociality, Nesting, Sex),
    as.factor
  ))

df <- df %>%
  mutate(
    Stage = as.character(Stage),
    Plot = as.character(Plot)
  )

df<- df %>%
  left_join(metadata, by = c("Stage", "Plot"))

#Transform the date
df$Sampling_date <- as.Date(df$Sampling_date, origin = "1899-12-30")

df_wb <- subset(df, df$Bee_Type == "WildBee")
df_hon <- subset(df, df$Bee_Type == "Honeybee")




### YOU SHOULD NOW BE ABLE TO RUN THE SCRIPT ###
beep()
cat("Dataset for the analysis loaded.\n\n\n\n\n")
cat("Required packages installed, now the script should run.\n\n\n\n\n")





#---------------------------------------------------------------------------#





#1 - BEE COMMUNITY STATS & PLOTS----

##1.1 - Pivot tables for abundances ----
pivot_table <- aggregate(N ~ Bee_G + Bee_Sp, data = df, sum)
write.xlsx(pivot_table, "results/Pivot_bees.xlsx", rowNames = F)

#Finish
beep()
cat("Pivot table of bee genera and species done. \n\n\n\n\n")
rm(pivot_table)


##1.2 - Plots ----

#Complete counts for Bee Genera
bee_g_complete <- df %>%
  count(Bee_G) %>%
  complete(Bee_G, fill = list(n = 0))

#Order Bee_G by total abundance (descending)
bee_g_order <- bee_g_complete %>%
  group_by(Bee_G) %>%
  summarise(total = sum(n)) %>%
  arrange(desc(total)) %>%
  pull(Bee_G)

bee_g_complete <- bee_g_complete %>%
  mutate(Bee_G = factor(Bee_G, levels = bee_g_order))

#Complete counts for Bee Species
bee_sp_complete <- df %>%
  count(Bee_Sp) %>%
  complete(Bee_Sp, fill = list(n = 0))

#Order Bee_Sp by total abundance (descending)
bee_sp_order <- bee_sp_complete %>%
  group_by(Bee_Sp) %>%
  summarise(total = sum(n)) %>%
  arrange(desc(total)) %>%
  pull(Bee_Sp)

bee_sp_complete <- bee_sp_complete %>%
  mutate(Bee_Sp = factor(Bee_Sp, levels = bee_sp_order))

#Plot Bee Genera
ggplot(bee_g_complete, aes(x = Bee_G, y = n, fill = Bee_G)) +
  geom_bar(stat = "identity", position = "dodge", col = "black") +
  labs(x = "", y = "Count") +
  scale_y_break(c(40,102)) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 10, color = "black"),
        axis.text.y = element_text(size = 11, color = "black", face = "italic"),
        legend.position = "none") +
  scale_fill_viridis(discrete = T) +
  coord_flip()

ggsave("figures/Bee_Genera.pdf", width = 20, height = 15, unit = "cm")


#Plot Bee Species
ggplot(bee_sp_complete, aes(x = Bee_Sp, y = n, fill = Bee_Sp)) +
  geom_bar(stat = "identity", position = "dodge", col = "black") +
  labs(x = "", y = "Count") +
  scale_y_break(c(60,90)) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 10, color = "black"),
        axis.text.y = element_text(size = 9, color = "black", face = "italic"),
        legend.position = "none") +
  scale_fill_viridis(discrete = T) +
  coord_flip()

ggsave("figures/Bee_Species.pdf", width = 20, height = 15, unit = "cm")


#Finish
beep()
cat("Barplots of bee genera and species done.\n\n\n\n\n")
dev.off()
rm(bee_g_complete, bee_sp_complete, bee_g_order, bee_sp_order)





#---------------------------------------------------------------------------#





#2 - NETWORKS ----


##2.1 - Plot the network ----

#Create the plant-bee matrix
interaction_matrix <- df %>%
  group_by(Bee_Sp, Plant_Sp) %>%
  summarise(N_total = sum(N, na.rm = T), .groups = "drop") %>%
  pivot_wider(names_from = Plant_Sp, values_from = N_total, values_fill = 0) %>%
  column_to_rownames("Bee_Sp") %>%
  as.matrix()

#Matrix for each stage
stage_matrices <- df %>%
  group_by(Stage) %>%
  group_split() %>%
  setNames(unique(df$Stage)) %>%
  lapply(function(x) {
    x %>%
      group_by(Bee_Sp, Plant_Sp) %>%
      summarise(N_total = sum(N, na.rm = TRUE), .groups = "drop") %>%
      pivot_wider(names_from = Plant_Sp, values_from = N_total, values_fill = 0) %>%
      column_to_rownames("Bee_Sp") %>%
      as.matrix()})

#Save the matrix
write.xlsx(interaction_matrix, file = "results/Inter_Matrix.xlsx", rowNames = T)
write.xlsx(stage_matrices, file = "results/Inter_Matrix_by_stage.xlsx", rowNames = T)

#Plot the matrix

#Nodes
bee_nodes <- rownames(interaction_matrix)
plant_nodes <- colnames(interaction_matrix)

#Extract all bee genera
genera <- unique(df$Bee_G)
genus_colors <- setNames(
  viridis(length(genera), option = "H"),
  genera)

#Ensure df is ordered to match rows of the matrix
df1 <- df[match(bee_nodes, df$Bee_Sp), ]
bee_colors <- genus_colors[df1$Bee_G]
names(bee_colors) <- bee_nodes



#Set plant colour
plant_colors <- rep("darkgreen", length(plant_nodes))
names(plant_colors) <- plant_nodes
node_colors <- c(bee_colors, plant_colors)


tiff("figures/Network.tiff", width = 20, height = 20, units = "cm",
     res = 500, compression = "lzw")

circos.clear()
circos.par(start.degree = 0)
chordDiagram(
  interaction_matrix,
  transparency = 0.5,
  annotationTrack = "grid",
  grid.border = "black",
  grid.col = node_colors,
  preAllocateTracks = 1,
  big.gap = 10)

circos.trackPlotRegion(
  track.index = 1,
  panel.fun = function(x, y) {
    circos.text(
      CELL_META$xcenter,
      CELL_META$ylim[1] + 0.5,
      CELL_META$sector.index,
      facing = "clockwise",
      niceFacing = T,
      cex = 0.4,
      font = 3
    )
  },
  bg.border = NA
)

dev.off()


#Clean the environment
rm(bee_nodes, node_colors, plant_colors, plant_nodes,
   bee_colors, genera, genus_colors, df1)


##2.2 - Network metrics ----
null_df <- as.data.frame(
  null.t.test(interaction_matrix,
              index = c("H2", "niche overlap", "connectance"),
              N = 999))
write.xlsx(null_df, file = "results/Network_indices.xlsx", rowNames = T)



#Modules
modules <- computeModules(interaction_matrix)

pdf("figures/Modules.pdf", width = 20, height = 20)

plotModuleWeb(
  modules,
  rank = T,
  weighted = T,
  displayAlabels = TRUE,
  displayBlabels = TRUE,
)

dev.off()

nodf_obs <- networklevel(interaction_matrix, index = "weighted NODF")
null_models <- nullmodel(interaction_matrix, N = 999, method = "vaznull")

nodf_null <- sapply(null_models, function(x)
  networklevel(x, index = "weighted NODF")
)

t_test <- t.test(nodf_null, mu = nodf_obs)
t_test
nodf_obs
mean(nodf_null)

#D prime
d_df <- as.data.frame(dfun(interaction_matrix))
write.xlsx(d_df, file = "results/dprime.xlsx", rowNames = T)



#Finish
beep()
rm(d_df, null_df, t_test, nodf_null, nodf_obs, null_models, modules)
cat("Matrices, plots and indices saved.\n\n\n\n\n")




#---------------------------------------------------------------------------#



#3 - PATHOGENS COMPARISONS ----

##3.1 - Plot pathogen abundances in N > 5 species ----

#Filter bee species
filtered_data <- df %>%
  group_by(Bee_G) %>%
  filter(n() >= 10) %>%
  ungroup()

#Create new DWV columns (A-B)
filtered_data <- filtered_data %>%
  mutate(
    DWV_A = ifelse(Bee_G != "Apis", DWV, 0),
    DWV_B = ifelse(Bee_G == "Apis", DWV, 0)
  )
    

#Reshape data for plotting
plot_data <- filtered_data %>%
  select(Bee_G, DWV_A, DWV_B, ABPV, CBPV, N_ceranae, L_passim) %>%
  pivot_longer(
    cols = c(DWV_A, DWV_B, ABPV, CBPV, N_ceranae, L_passim),
    names_to = "Pathogen",
    values_to = "Load"
  ) %>%
  filter(!is.na(Load)) %>%
  group_by(Bee_G, Pathogen) %>%
  mutate(N = n()) %>%
  ungroup() %>%
  mutate(
    Bee_G_label = paste0(Bee_G, "\n(N = ", N, ")"),
    Pathogen = recode(Pathogen,
                      "N_ceranae" = "italic('N. ceranae')",
                      "L_passim" = "italic('L. passim')")
  )


counts <- plot_data %>%
  group_by(Bee_G, Pathogen) %>%
  summarise(
    N_pos = sum(Load > 0, na.rm = TRUE),
    N_tot = n(),
    .groups = "drop"
  )

#Plot
ggplot(plot_data, aes(x = Bee_G, y = Load, fill = Pathogen)) +
  geom_boxplot(outlier.shape = NA) +
  geom_jitter(width = 0.2, alpha = 0.3, color = "black", size = 1) +
  geom_text(data = counts,
            aes(x = Bee_G, y = Inf, label = paste0(N_pos, "/", N_tot)),
            vjust = 1.5, size = 3) +
  facet_wrap(~Pathogen, scales = "free_y", labeller = label_parsed) +
  labs(x = "",
       y = "Number of DNA/RNA copies [Log10]") +
  theme_bw() +
  theme(axis.text.y = element_text(size = 12, color = "black"),
        axis.text.x = element_text(size = 8.5, color = "black",
                                   face = "italic", angle = 70,
                                   hjust = 1),
        legend.position = "none") +
  scale_fill_viridis(discrete = T)

ggsave("figures/Pathogens.pdf", width = 25, height = 20, unit = "cm")



#Finish
dev.off()
rm(filtered_data, plot_data)



##3.2 - DWV - A ----
tmp <- glmmTMB(DWV ~ Nesting + Sociality + Stage + Size + (1|Bee_G),
               REML = T,
               data = df_wb)

check_collinearity(tmp)

sink("results/DWV-A.txt")
cat("\n\n\n RANDOM EFFECTS \n\n\n")
VarCorr(tmp)

cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Stage), adjust = "tukey")
sink()


##3.3 - DWV - B ----
tmp <- lm(DWV ~ Stage, data = df_hon)

sink("results/DWV-B.txt")
cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Stage), adjust = "tukey")
sink()


##3.4 - N. ceranae ----
df$Nc_pos <- ifelse(df$N_ceranae > 0, 1, 0)
df1 <- subset(df, N_ceranae > 0)

tmp <- glmmTMB(N_ceranae ~ Nesting + Sociality + Stage + Size + (1|Bee_G),
               REML = T,
               data = df1)
check_collinearity(tmp)

sink("results/Nosema.txt")
cat("\n\n\n RANDOM EFFECTS \n\n\n")
VarCorr(tmp)

cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Stage), adjust = "tukey")
sink()


##3.5 - N. ceranae (0-1) ----
tmp <- glmmTMB(Nc_pos ~ Nesting + Sociality + Stage + Size + (1|Bee_Sp),
               family = binomial,
               data = df)

check_collinearity(tmp)

sink("results/Nosema-(0-1).txt")
cat("\n\n\n RANDOM EFFECTS \n\n\n")
VarCorr(tmp)

cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Stage), adjust = "tukey")
sink()



##3.6 - Pathogens across genera ----
tmp <- aov(DWV ~ Bee_G, data = df_wb)

sink("results/DWV-A-Genera.txt")
cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Bee_G), adjust = "tukey")
sink()


tmp <- aov(N_ceranae ~ Bee_G, data = df)

sink("results/Nosema-Genera.txt")
cat("\n\n\n MODELS \n\n\n")
car::Anova(tmp)

cat("\n\n\n PAIRWISE \n\n\n")
pairs(emmeans(tmp, ~ Bee_G), adjust = "tukey")
sink()



#Finish
beep()
rm(tmp, df1)
cat("Effects of life history / stage analysed.\n\n\n\n\n")





#---------------------------------------------------------------------------#




#4 - PLOTS ----

ggplot(df_wb, aes(x = Stage, y = DWV, fill = Stage)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, size = 3, alpha = 0.5, shape = 21) +
  labs(x ="",
       y = "DWV-A (Log 10)") +
  theme_bw() +
  theme(text = element_text(size = 20)
        , axis.text = element_text(size = 15, color = "black")
        , legend.position = "none") +
  scale_fill_viridis_d()

ggsave("figures/DWV-A.pdf", width = 10, height = 20, unit = "cm")


ggplot(df_hon, aes(x = Stage, y = DWV, fill = Stage)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, size = 3, alpha = 0.5, shape = 21) +
  labs(x ="",
       y = "DWV-B (Log 10)") +
  theme_bw() +
  theme(text = element_text(size = 20)
        , axis.text = element_text(size = 15, color = "black")
        , legend.position = "none") +
  scale_fill_viridis_d()

ggsave("figures/DWV-B.pdf", width = 10, height = 20, unit = "cm")



ggplot(df, aes(x = Stage, y = Nc_pos, fill = Stage)) +
  geom_violin(alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, size = 3, alpha = 0.5, shape = 21) +
  labs(x ="",
       y = "DWV-A (Log 10)") +
  theme_bw() +
  theme(text = element_text(size = 20)
        , axis.text = element_text(size = 15, color = "black")
        , legend.position = "none") +
  scale_fill_viridis_d()

ggsave("figures/Nosema-(0-1).pdf", width = 10, height = 20, unit = "cm")



ggplot(metadata, aes(x = Stage, y = Fl_Richness, fill = Stage)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, size = 3, alpha = 0.5, shape = 21) +
  labs(x ="",
       y = "Flower richness (S)") +
  theme_bw() +
  theme(text = element_text(size = 20)
        , axis.text = element_text(size = 15, color = "black")
        , legend.position = "none") +
  scale_fill_viridis_d()

ggsave("figures/Flowers.pdf", width = 10, height = 20, unit = "cm")



df_sp <- df %>%
  group_by(Stage, Plot) %>%
  summarise(n_bee_sp = n_distinct(Bee_Sp), .groups = "drop")


ggplot(df_sp, aes(x = Stage, y = n_bee_sp, fill = Stage)) +
  geom_boxplot(alpha = 0.3, outlier.shape = NA) +
  geom_jitter(width = 0.1, height = 0, size = 3, alpha = 0.5, shape = 21) +
  labs(x ="",
       y = "Bee richness (S)") +
  theme_bw() +
  theme(text = element_text(size = 20)
        , axis.text = element_text(size = 15, color = "black")
        , legend.position = "none") +
  scale_fill_viridis_d()

ggsave("figures/Bees.pdf", width = 10, height = 20, unit = "cm")






#---------------------------------------------------------------------------#





### END OF THE SCRIPT ###
rm(list = ls())
dev.off()
beep(2)
cat("Script has been run correctly.\n\n\n\n")

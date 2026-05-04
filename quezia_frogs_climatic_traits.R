
### Filipe C. Serrano 2026 ###

############################################################################
#                                                                          #
#                   CLIMATE CHANGE: FROGS AND TRAITS                       #
#                                                                          #
############################################################################

library(dplyr)
library(tidyverse)
library(tidyr)
library(mFD)
library(xlsx)
library(stringr)
library(purrr)
library(tibble)
library(corrplot)



setwd(dirname(rstudioapi::getActiveDocumentContext()$path))


climate_atlfor = read_csv("Table_A1_binary.csv") %>% 
  dplyr::rename(avg_size_log = "Average body size (log)",
                max_altitude = "Maximum altitude",
                climatic_change = "Climatic suitability change (%)",
                range_change = "Projected range size change (%)"
                ) %>% 
  dplyr::select(Species,avg_size_log,  
                starts_with("Habit_"),starts_with("Act_"),
                max_altitude, climatic_change,
                range_change) %>% 
  as.data.frame() 


amphibio = read_csv("AmphiBIO_v1.csv")  %>% 
  dplyr::right_join(climate_atlfor) %>% 
  dplyr::mutate(avg_litter = rowMeans(select(.,starts_with("Litter")), na.rm = TRUE),
                avg_litter = gsub(NaN, NA, avg_litter)) %>% 
  dplyr::select(Species, avg_litter)


reproductivemode_spp = xlsx::read.xlsx("Nunes-de-Almeida_et_al-1470-SI.xlsx",sheetIndex = 1) %>% 
  dplyr::filter(Group == "Anura") %>% 
  tidyr::pivot_longer(
    cols = starts_with("X"), 
    names_to = "reproductive_mode", 
    values_to = "value",
    values_drop_na = TRUE  
  ) %>%
  dplyr::mutate(reproductive_mode = str_remove(reproductive_mode, "X")) %>%
  dplyr::select(-value) %>% 
  dplyr::mutate(reproductive_mode = as.numeric(reproductive_mode))



reproductivemode_spp2 = reproductivemode_spp %>% 
  dplyr::mutate(Species = gsub("Leptodactylus spixii", "Leptodactylus spixi", Species),
                Species = gsub("Proceratophrys subgutatta", "Proceratophrys subguttata", Species),
                Species = gsub("Scinax flavoguttata", "Scinax flavoguttatus", Species),
                Species = gsub("Scinax longilinea", "Scinax longilineus", Species),
                Species = gsub("Scinax strigilata", "Scinax strigilatus", Species),
                ) %>% 
  tibble::add_row(Group = "Anura", Family = "Hylidae", Species = "Bokermannohyla lucianae", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(Group = "Anura", Family = "Ceratophryidae", Species = "Ceratophrys aurita", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(Group = "Anura", Family = "Microhylidae", Species = "Chiasmocleis schubarti", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(Group = "Anura", Family = "Hylidae", Species = "Itapotihyla langsdorffii", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(Group = "Anura", Family = "Odontophrynidae", Species = "Macrogenioglottus alipioi", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylodidae", Species = "Megaelosia goeldii", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Ceratophryidae", Species = "Nyctimantis brunoi", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Scinax crospedospilus", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
    Group = "Anura", Family = "Hylidae", Species = "Scinax carnevallii", 
    N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Scinax hayii", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
    Group = "Anura", Family = "Hylidae", Species = "Scinax hiemalis", 
    N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Scinax littoralis", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Scinax strigilatus", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Microhylidae", Species = "Stereocyclops incrassatus", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Microhylidae", Species = "Stereocyclops parkeri", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Trachycephalus dibernardoi", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Trachycephalus imitatrix", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1) %>% 
  tibble::add_row(
                  Group = "Anura", Family = "Hylidae", Species = "Trachycephalus mesophaeus", 
                  N..RMs.spp = 1, References = NA, reproductive_mode = 1)
  


traits_atlfor_all = xlsx::read.xlsx("reproductivemodes_table.xlsx",  sheetIndex = 1) %>% 
  dplyr::rename(reproductive_mode = "RM_Group") %>% 
  dplyr::mutate(reproductive_mode = str_extract_all(reproductive_mode, '\\d+'), 
                reproductive_mode = map_dbl(reproductive_mode, ~mean(as.numeric(.x)))) %>% 
  dplyr::right_join(reproductivemode_spp2) %>% 
  dplyr::right_join(climate_atlfor) %>%
  dplyr::select(-Group, -N..RMs.spp, -References) %>% 
  dplyr::relocate(Family, Species)

# write.csv(traits_atlfor_all, "reproductive_traits_amphibians.csv")

traits_atlfor2_all = traits_atlfor_all %>% 
  tidyr::pivot_longer(cols = 5:17, 
               names_to = "trait", 
               values_to = "category") %>%
  dplyr::filter(!is.na(category)) %>%
  dplyr::distinct(Family, Species, trait, category, .keep_all = TRUE) %>%
  dplyr::mutate(value = 1) %>%
  tidyr::pivot_wider(names_from = c(trait, category), 
              values_from = value, 
              values_fill = 0,
              values_fn = max) %>% 
  group_by(Species) %>% 
  dplyr::summarise(across(5:50, max), .groups = "drop") %>% 
  dplyr::inner_join(climate_atlfor) %>% 
  dplyr::inner_join(amphibio) %>% 
  dplyr::relocate(Species, avg_size_log) %>% 
  dplyr::select(-starts_with("X10"), #exclude juvenile nutrition
                -starts_with("X3"), #exclude spawning
                -starts_with("X6"), #exclude nest construction
                -starts_with("X7b"), #exclude microhabitat egg
                -starts_with("X9"),  #exclude embryonic_nutrition
                -X11_larval_development_NA,
                -Act_Diurnal, #to make it binary
                -X2_macrohabitat_egg_Animal, #to make it binary
                -"X4_oviposition_substrate_Non-aquatic", #to make it binary
                
                -X8_embryonic_development_Direct, #to make it binary
                -X7a_microhabitat_medium_NA, #to make it binary
                -X1_reproduction_type_Oviparity,#all oviparous
                -avg_litter) %>%  # most species do not have data
  as.data.frame() %>% 
  dplyr::select(-X5_medium_egg_Terrestrial) # highly correlated with X4_oviposition_substrate_Aquatic


# Testing correlations
cor(climate_atlfor_traits$avg_size_log, climate_atlfor_traits$max_altitude) # continuous variables not correlated

binary_cols = climate_atlfor_traits %>%
  dplyr::select(starts_with("Act"), starts_with("Habit"), starts_with("X"))

cor_matrix = cor(binary_cols)

high_cor = which(abs(cor_matrix) > 0.85 & row(cor_matrix) < col(cor_matrix), arr.ind = TRUE)
(redundant_pairs = data.frame(
  trait1 = rownames(cor_matrix)[high_cor[,1]],
  trait2 = colnames(cor_matrix)[high_cor[,2]],
  cor = cor_matrix[high_cor]
))



climate_atlfor_traits = traits_atlfor2_all %>% 
  dplyr::select(-climatic_change, -range_change, - Species) %>% 
  dplyr::select(order(colnames(.)))

str(climate_atlfor_traits)
rownames(climate_atlfor_traits) = traits_atlfor2_all$Species

climate_atlfor_traits2 = climate_atlfor_traits %>% 
  as.matrix()

traits_names_frogs = climate_atlfor_traits  %>% 
  colnames(.) %>% sort()

fuzzy_name = c(
  NA,
  NA, #size
  rep("habit", 5),
  NA, #altitude
  rep("x11_larval_development", 3), #fuzzy
  NA,
  NA,
  rep("x5_medium_egg", 2), #fuzzy
  rep("x7a_microhabitat_medium", 3), #fuzzy
  NA
)

trait_type = c(
  "Q",
  "Q",
  rep("F", 5),
  "Q",
  rep("F", 3),
  "Q",
  "Q",
  rep("F", 2),
  rep("F", 3),
  "Q")

frog_traits = data.frame(trait_type, fuzzy_name) %>% 
  dplyr::mutate(trait_name = traits_names_frogs) %>% 
  dplyr::select(trait_name, trait_type, fuzzy_name)


atlfor_frog_summ = mFD::sp.tr.summary(
  tr_cat     = frog_traits,   
  sp_tr      =  climate_atlfor_traits , 
  stop_if_NA = F)

sp_dist_atlfrog = mFD::funct.dist(
  sp_tr         = climate_atlfor_traits,
  tr_cat        = frog_traits,
  metric        = "gower",
  scale_euclid  = "scale_center",
  ordinal_var   = "classic",
  weight_type   = "equal",
  stop_if_NA    = F)


fspaces_quality_frogs = mFD::quality.fspaces(
  sp_dist             = sp_dist_atlfrog,
  maxdim_pcoa         = 10,
  deviation_weighting = "absolute",
  fdist_scaling       = FALSE,
  fdendro             = "average")

# View the best performing dimension
fspaces_quality_frogs$quality_fspaces #4 with the lowest, cutoff point

sp_faxes_coord_frogs = as.data.frame(fspaces_quality_frogs$"details_fspaces"$"sp_pc_coord"[, 1:4]) 




sp_faxes_coord_frogs = fspaces_quality_frogs$"details_fspaces"$"sp_pc_coord" 

sp_faxes_coord_frogs_df = sp_faxes_coord_frogs %>% 
  as.data.frame() %>% 
  tibble::rownames_to_column("Species")
head(sp_faxes_coord_frogs_df)

eigen_values = fspaces_quality_frogs$details_fspaces$pc_eigenvalues

percent_explained = (eigen_values / sum(eigen_values)) * 100 
# or 

percent_explained2 = round(percent_explained[1:4], 2) %>% 
  dplyr::mutate(PC = paste("PC", row_number()))
percent_explained2


trait_vectors = cor(climate_atlfor_traits, sp_faxes_coord_frogs_df[, c("PC1", "PC2", "PC3", "PC4")], 
                    use = "pairwise.complete.obs") %>%
  as.data.frame() %>%
  mutate(Trait = rownames(.))


r2_results <- as.data.frame(trait_vectors) %>%
  tibble::rownames_to_column("Specific Trait") %>%
  pivot_longer(cols = starts_with("PC"), names_to = "Component", values_to = "r") %>%
  # Square the correlation to get r2 (coefficient of determination)
  mutate(r2 = round(r^2, 3))


scale_fact <- max(abs(sp_faxes_coord_frogs_df$PC1)) * 0.8

trait_vectors = trait_vectors %>%
  mutate(vPC1 = PC1 * scale_fact,
         vPC2 = PC2 * scale_fact)


hull_indices <- chull(sp_faxes_coord_frogs_df$PC1, sp_faxes_coord_frogs_df$PC2)
hull_data <- sp_faxes_coord_frogs_df[hull_indices, ]

ggplot() +
  # Layer 1: Species Points
  geom_point(data = sp_faxes_coord_frogs_df, aes(x = PC1, y = PC2), 
             color = "grey80", alpha = 0.6, size = 1.5) +
  
  # Layer 2: Trait Vectors (Arrows)
  geom_segment(data = trait_vectors, 
               aes(x = 0, y = 0, xend = vPC1, yend = vPC2),
               arrow = arrow(length = unit(0.2, "cm")), 
               color = "darkred", linewidth = 0.6) +
  
  # Layer 3: Trait Labels
  geom_text(data = trait_vectors, 
            aes(x = vPC1 * 1.1, y = vPC2 * 1.1, label = Trait),
            color = "grey20", fontface = "bold", size = 2.5) +
  geom_polygon(data = hull_data, aes(x = PC1, y = PC2), 
               fill = "royalblue", alpha = 0.1, color = "black", linetype = "dashed") +
  # Styling
  theme_minimal() +
  geom_vline(xintercept = 0, linetype = "dashed", alpha = 0.3) +
  geom_hline(yintercept = 0, linetype = "dashed", alpha = 0.3) +
  labs(title = "PCA Biplot: Traits and Species",
       x = paste0("PC1 (", round(percent_explained$Rel_corr_eig[1]*100, 1), "%)"),
       y = paste0("PC2 (", round(percent_explained$Rel_corr_eig[2]*100, 1), "%)")) +
  coord_fixed()


sp_faxes_coord_frogs_full = sp_faxes_coord_frogs_df %>% 
  left_join(climate_atlfor %>% 
              dplyr::select(Species, climatic_change, range_change)) %>% 
  dplyr::mutate(extinction_prob = 0.001)


# climatic change
(fun_climaticchange = ggplot() +
    # --- NON-threatened Hulls & Points ---
    geom_polygon(data = sp_faxes_coord_frogs_full[chull(sp_faxes_coord_frogs_full$PC1, sp_faxes_coord_frogs_full$PC2), ],
                 aes(x = PC1, y = PC2,), # Map fill to a label
                 color = "grey40", fill = "grey50", alpha = 0.2, size = 0.9) +
    geom_point(data = sp_faxes_coord_frogs_full, 
               aes(x = PC1, y = PC2), # Map color to a label
               size = 3.5, color = "black") +
    geom_point(data = sp_faxes_coord_frogs_full, 
               aes(x = PC1, y = PC2, color = climatic_change), # Map color to a label
               size = 2.6) +
    scale_color_gradient2(low = "darkred",
                          midpoint  = 0,
                          mid = "white",
                          high = "darkblue",
                          space="Lab") +

    theme_classic() +
    labs(x = "PC1", y = "PC2") +

    coord_fixed(ratio = 1) +
    theme(legend.position = c(.1,.95),
          legend.text = element_text(size = 10),
          legend.title=element_blank(),
          legend.background = element_blank()))

ggsave("results/fun_climaticchange.jpeg")


### range size ####
(fun_rangechange = ggplot() +
   # --- NON-threatened Hulls & Points ---
   geom_polygon(data = sp_faxes_coord_frogs_full[chull(sp_faxes_coord_frogs_full$PC1, sp_faxes_coord_frogs_full$PC2), ],
                aes(x = PC1, y = PC2,), # Map fill to a label
                color = "grey40", fill = "grey50", alpha = 0.2, size = 0.9) +
   geom_point(data = sp_faxes_coord_frogs_full, 
              aes(x = PC1, y = PC2), # Map color to a label
              size = 3.5, color = "black") +
   geom_point(data = sp_faxes_coord_frogs_full, 
              aes(x = PC1, y = PC2, color = range_change), # Map color to a label
              size = 2.6) +
   scale_color_gradient2(low = "darkred",
                         midpoint  = 0,
                         mid = "white",
                         high = "darkblue",
                         space="Lab") +
   
   theme_classic() +
   labs(x = "PC1", y = "PC2") +
   
   coord_fixed(ratio = 1) +
   theme(legend.position = c(.1,.95),
         legend.text = element_text(size = 10),
         legend.title=element_blank(),
         legend.background = element_blank()))

ggsave("results/fun_rangechange.jpeg")


# atlfrogs_fuse = mFD::fuse(sp_dist_atlfrog,
#                                       as.matrix(sp_faxes_coord_frogs[,1:4]),
#                                       GE = sp_faxes_coord_frogs_full$extinction_prob) %>%
#   rownames_to_column("Species") %>%
#   dplyr::left_join(sp_faxes_coord_frogs_full)
# # 


library(MuMIn)
library(glmmTMB)

sp_faxes_coord_frogs_full_gen = sp_faxes_coord_frogs_full %>% 
  dplyr::mutate(genus = str_extract(Species, pattern = "\\w+"))

#range change - phylo
global_mod_range = glmmTMB(range_change ~ (PC1 + PC2 + PC3 + PC4)^2 + (1|genus), 
                      data = sp_faxes_coord_frogs_full_gen, 
                      na.action = "na.fail")


model_set_range = MuMIn::dredge(global_mod_range)

top_models_range = get.models(model_set_range, subset = delta < 2)
model_avg_range = model.avg(top_models_range)
summary(model_avg_range)

#range change
global_mod_range = lm(range_change ~ (PC1 + PC2 + PC3 + PC4)^2, 
                      data = sp_faxes_coord_frogs_full, 
                      na.action = "na.fail")


model_set_range = MuMIn::dredge(global_mod_range)

top_models_range = get.models(model_set_range, subset = delta < 2)
model_avg_range = model.avg(top_models_range)
summary(model_avg_range)

#suitability change
global_mod_climate = lm(climatic_change ~ (PC1 + PC2 + PC3 + PC4)^2, 
                 data = sp_faxes_coord_frogs_full, 
                 na.action = "na.fail")


model_set_climate = dredge(global_mod_climate)


top_models_climate = get.models(model_set_climate, subset = delta < 2)
model_avg_climate = model.avg(top_models_climate)
summary(model_avg_climate)

library(ggplot2)
library(ggeffects)

# 1. Generate predictions for the significant predictor (PC3)
# Using the model-averaged object
pred_pc3 = ggpredict(model_avg_climate, terms = "PC3 [all]")

# 2. Create the plot
ggplot(pred_pc3, aes(x = x, y = predicted)) +
  # Add shaded confidence interval
  geom_ribbon(aes(ymin = conf.low, ymax = conf.high), alpha = 0.15, fill = "darkgreen") +
  # Add the prediction line
  geom_line(color = "darkgreen", size = 1.2) +
  # Add the raw data points from your original dataframe
  geom_point(data = sp_faxes_coord_frogs_full, 
             aes(x = PC3, y = climatic_change), 
             alpha = 0.4, color = "grey30") +
  # Labeling
  labs(
    x = "PC3 (Increasing Cryptozoic Habit)",
    y = "Predicted Climatic Change Suitability") +
  theme_classic(base_size = 12) +
  theme(
    plot.title = element_text(face = "bold", size = 14),
    axis.title = element_text(size = 12)
  )

# 3. (Optional) If you want to visualize the PC2:PC4 interaction
pred_inter <- ggpredict(model_avg_climate, terms = c("PC2", "PC4 [-1, 0, 1]"))

ggplot(pred_inter, aes(x = x, y = predicted, color = group)) +
  geom_line(size = 1) +
  labs(
    title = "Interaction Effect of PC2 and PC4",
    x = "PC2 (Lentic Development Axis)",
    y = "Predicted Suitability Change",
    color = "PC4 (Altitude/Activity)"
  ) +
  theme_minimal()


## delete 

sp_faxes_coord_frogs_full2 = read.csv("quezia_frogs_threat.csv") %>% 
  dplyr::select(Species, "Threat.level") %>% 
  dplyr::inner_join(sp_faxes_coord_frogs_full)


# 1. Prepare the data: Create a grouping factor based on suitability change
plot_data <- sp_faxes_coord_frogs_full %>%
  mutate(change_group = ifelse(climatic_change >= 0, "Gaining/Stable", "Losing"))

# 2. Calculate convex hulls for each group
# We use a split-apply approach to get the hull coordinates for each group
hulls <- plot_data %>%
  group_by(change_group) %>%
  slice(chull(PC1, PC2)) # Change to PC1 and PC2 if preferred

# 3. Create the plot
ggplot() +
  # Layer 1: All species as background points (grey)
  geom_point(data = plot_data, aes(x = PC1, y = PC2), 
             color = "grey80", alpha = 0.5) +
  
  # Layer 2: Grouped Convex Hulls
  geom_polygon(data = hulls, aes(x = PC1, y = PC2, fill = change_group, color = change_group), 
               alpha = 0.2, size = 1) +
  
  # Layer 3: Species points colored by suitability change value
  geom_point(data = plot_data, aes(x = PC1, y = PC2, color = change_group), 
             size = 2.5) +
  
  # Styling
  scale_fill_manual(values = c("Gaining/Stable" = "royalblue", "Losing" = "darkred")) +
  scale_color_manual(values = c("Gaining/Stable" = "royalblue", "Losing" = "darkred")) +
  theme_classic() +
  labs(
    x = "PC1 (Reproductive/Habitat Axis)",
    y = "PC3 (Arboreal to Cryptozoic Axis)",
    fill = "Suitability Trend",
    color = "Suitability Trend"
  ) +
  theme(legend.position = "bottom",
        plot.title = element_text(face = "bold"))




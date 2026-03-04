###############################################################
# Title: From Nets to Molecules: A Comparative Study of
#        Stream Fish Functional Diversity Using Multiple
#        Sampling Methods in Eastern Amazonia
#
# Authors:
# Fabricio dos Anjos Santa Rosa*1,2
# Derlan José Ferreira Silva1
# Cintia Oliveira Carvalho1,3
# Anna Karolina Oliveira de Queiroz1,2
# Silvia Britto Barreto2
# Birgitte Lisbeth Graae Thorbek4
# Karolina Ferreira Rodrigues1
# João Bráullio de Luna Sales1
# Quentin Mauvisseau4*
# Hugo de Boer4
# Jonathan Stuart Ready1
#
# *Corresponding author(s):
# Fabricio dos Anjos Santa Rosa
# Email: fabriciodosanjos14@gmail.com
#
# Notes:
# - FASR and DJFS should be considered joint first authors.
#
#
###############################################################

# ============================================================
# GLOBAL SETUP
# ============================================================

setwd("C:/Users/fabricio/OneDrive/Chapter2")

# Load required libraries
library(tidyverse)
library(VennDiagram)
library(gridExtra)
library(cluster)
library(vegan)
library(ggrepel)
library(plyr)
library(fundiversity)
library(fundiv)
library(ggplot2)
library(dplyr)

# ============================================================
# 1. VENN DIAGRAM – TAXON OVERLAP AMONG METHODS
# ============================================================

file_path <- "Supplementary_Material - All_Methods.csv"
data_all <- read.csv(file_path, stringsAsFactors = FALSE)

# -------- Overall taxonomic identifications --------
unique_species_all <- split(data_all$Identification, data_all$Sample) %>%
  lapply(unique)

venn_all_levels <- venn.diagram(
  x = unique_species_all,
  category.names = names(unique_species_all),
  filename = NULL,
  fill = c("#FFB3BA", "#B3E5FC", "#B3FFAB"),
  alpha = 0.5,
  lwd = 5,
  cex = 2,
  cat.cex = 2,
  col = "white",
  main = "Overall Taxa Identifications",
  main.cex = 2,
  main.fontface = "bold",
  label.col = "gray25"
)

# -------- Species-level only --------
data_species <- data_all %>%
  filter(Rank == "Species")

unique_species_spp <- split(data_species$Identification, data_species$Sample) %>%
  lapply(unique)

venn_species_level <- venn.diagram(
  x = unique_species_spp,
  category.names = names(unique_species_spp),
  filename = NULL,
  fill = c("#FFB3BA", "#B3E5FC", "#B3FFAB"),
  alpha = 0.5,
  lwd = 5,
  cex = 2,
  cat.cex = 2,
  col = "white",
  main = "Species-Level Taxa Identifications",
  main.cex = 2,
  main.fontface = "bold",
  label.col = "gray25"
)

grid.arrange(grobTree(venn_all_levels),
             grobTree(venn_species_level),
             ncol = 2)



# ============================================================
# 2. HEATMAP – TAXA OCCURRENCE FREQUENCY
# ============================================================

# Load occurrence dataset
setwd("C:/Users/fabricio/OneDrive/Chapter2")

# Load occurrence dataset
file_path <- "Supplementary_Material - All_Methods.csv"
data <- read.csv(file_path, stringsAsFactors = FALSE)

# Define the desired taxon order for plotting
desired_order <- c("Potamotrygon motoro", "Aequidens sp", "Aequidens tetramerus", "Cichlasoma bimaculatum", "Heros efasciatus", 
                   "Apistogramma sp","Apistogramma agassizii", "Crenicichla sp", "Crenicichla saxatilis", "Geophagus sp", "Geophagus surinamensis", "Satanoperca sp", 
                   "Laimosemion strigatus", "Synbranchus marmoratus", "Belonidae", "Potamorrhaphis guianensis", "Gymnotus sp", 
                   "Gymnotus coropinae", "Gymnotus carapo", "Brachyhypopomus beebei", "Brachyhypopomus brevirostris", 
                   "Microsternarchus bilineatus", "Gymnorhamphichthys rondoni", "Eigenmannia trilineata", "Eigenmannia pavulagem", 
                   "Sternopygus macrurus","Auchenipterus demerarae", "Pimelodella vittata", "Pimelodella sp", "Helogenes marmoratus", 
                   "Megalechis picta", "Characidium zebra", "Microcharacidium weitzmani", "Crenuchus spilurus", 
                   "Leporinus friderici", "Chilodus punctatus", "Curimatopsis crypticus", "Curimatopsis sp", "Steindachnerina notonota", 
                   "Pygocentrus nattereri", "Pristobrycon striolatus", "Myloplus asterias", "Erythrinus erythrinus", 
                   "Hoplerythrinus unitaeniatus", "Hoplias malabaricus", "Nannostomus trifasciatus", "Pyrrhulina capim", 
                   "Bryconops melanurus", "Iguanodectes spilurus", "Astyanax bimaculatus", "Astyanax sp", 
                   "Moenkhausia collettii","Moenkhausia oligolepis", "Hemigrammus ocellifer", "Hemigrammus bellottii", "Hemigrammus rodwayi", 
                   "Poptella sp", "Hyphessobrycon heterorhabdus", "Charax gibbosus", "Microschemobrycon geisleri", 
                   "Acestrorhynchus falcatus")

# Define the desired taxon order for plotting
species_freq <- data %>%
  dplyr::summarise(
    Count = dplyr::n(),
    .by = c(Identification, Sample)
  )

# Calculate the percentage of occurrence for each species
# (assuming 3 total sampling units per method)
species_percent <- species_freq %>%
  group_by(Identification) %>%
  mutate(Percent = Count / 3 * 100) %>%
  ungroup()

# Apply the predefined taxon order
species_percent$Identification <- factor(species_percent$Identification, levels = desired_order)

# Define the order of sampling methods
species_percent$Sample <- factor(species_percent$Sample, levels = c("Traditional","Water","Diet"))

# Generate heatmap with specified aesthetics
ggplot(species_percent, aes(x = Sample, y = Identification, fill = Percent)) +
  geom_tile(color = "white", lwd = 1.0, linetype = 1) +
  #geom_text(aes(label = paste0(round(Percent), "%")), color = "grey50", size = 3, hjust = 0.5, vjust = 0.5, fontface = "bold") + 
  scale_fill_gradient2(low = "white", mid = "white", high = "#5dc8aa", na.value = "white", limits = c(0, 100)) +
  guides(fill = guide_colourbar(barwidth = 14, barheight = 0.7)) +  
  facet_grid(~ ., scales = "free", space = "free_y", switch = "y") +
  theme(strip.placement = "outside",
        strip.text.y.left = element_text(angle = 0, hjust = 1), 
        strip.background.y = element_rect(fill = "white", color = "gray75"),
        panel.spacing = unit(0, "in"),
        text = element_text(size = 14, family = "sans"),
        axis.text.x = element_text(face = "bold", size = 12, color = "#070B0D"),
        axis.text.y = element_text(face = "italic", size = 10, color = "#070B0D", hjust = 0),
        panel.background = element_blank(),
        plot.title = element_text(face = "bold", hjust = 0.5, size = 18),
        legend.position = "bottom",  
        legend.title.align = 0.5) +  
  labs(title = "Taxa Occurrences Across Sampling Methods in Stream Fish Communities",
       x = "Sample Type",
       y = "Taxa",
       fill = "Frequency of Occurrence (%)") #11.7x5

# ============================================================
# 3. nMDS – FUNCTIONAL TRAITS SPACE
# ============================================================


# ----------------------------
# Set Working Directory and Load Functional Trait Data
# ----------------------------

setwd("C:/Users/fabricio/OneDrive/Chapter2")

file_path <- "Supplementary_Tables - functional.csv"
functional <- read.csv(file_path, stringsAsFactors = FALSE, dec = ",")

# Copy dataset to use for correlation processing
functional_cor <- functional


# ----------------------------
# Prepare Data for Correlation Analysis
# ----------------------------

# Replace NA values with 0 for selected columns
columns_to_process <- c("Ap", "Vp", "Hp", "Ar", "Rep", "Fec", "Pc", "Ts", "Grs", "Mo")

for (col_name in columns_to_process) {
  col_values <- as.numeric(as.factor(functional_cor[[col_name]]))
  col_values[is.na(col_values)] <- 0
  functional_cor[[col_name]] <- col_values
}

# Generate correlation matrix (optional export commented)
correlation <- data.frame(cor(functional_cor[,-c(1:2)]))
# write.xlsx(correlation, file = "correlation_matrix.xlsx", rowNames = TRUE)


# ----------------------------
# Remove Non-relevant and Correlated Traits
# ----------------------------

non_relevant_columns <- c("Tgr", "Ap", "Vp", "Hp", "Ar", "Rep", "Fec", "Mo")
functional <- functional[, !names(functional) %in% non_relevant_columns]

# Standardize numeric columns
numeric_cols <- sapply(functional, is.numeric)

functional[numeric_cols] <- sapply(
  functional[numeric_cols],
  function(x) decostand(x, method = "standardize")
)

# Remove highly correlated columns (above 70%)
correlated_columns <- c("Mass", "Pc", "Ts", "Grs", "Sl", "Mw", "Bw", "Hw", "Hd",
                        "AFd", "PFd", "Bd", "Pfb", "CPd", "CFs", "Pfs", "Bs",
                        "Hl", "CFl", "DFl", "PecFl", "PelFl", "Ea", "Ed",
                        "Mh", "Eh")

functional <- functional[, !names(functional) %in% correlated_columns]


# ----------------------------
# Load Occurrence Data (All Methods)
# ----------------------------

file_path <- "Supplementary_Material - All_Methods.csv"
data <- read.csv(file_path, stringsAsFactors = FALSE)

# Remove duplicates and reshape into wide format
data <- data %>%
  select(Locality, Sample, Identification) %>%
  distinct() %>%
  mutate(Presence = 1) %>%
  pivot_wider(names_from = Identification,
              values_from = Presence,
              values_fill = 0)

data_raw <- data  # Keep raw data


# ----------------------------
# Match Functional Traits with Occurrence Matrix
# ----------------------------

matches <- intersect(colnames(data[,-c(1,2)]), functional$Identification)

functional_filtered <- subset(
  functional,
  grepl(paste0(matches, collapse = "|"),
        functional$Identification)
)

# Reorder rows to match species order in occurrence matrix
abundance_colnames <- colnames(data)[-c(1,2)]

functional_filtered <- functional_filtered[
  match(abundance_colnames, functional_filtered$Identification),
]

rownames(functional_filtered) <- functional_filtered$Identification
functional_filtered <- functional_filtered[, -c(1)]


# ----------------------------
# Convert Trait Data to Numeric Format
# ----------------------------

character_columns <- functional_filtered %>%
  select_if(is.character) %>%
  colnames()

functional_merged <- functional_filtered %>%
  mutate_at(vars(character_columns), as.factor) %>%
  mutate_at(vars(character_columns), as.numeric)

# Replace remaining NA values with zero
functional_merged[is.na(functional_merged)] <- 0


# ----------------------------
# Create Gower Dissimilarity Matrix and Perform nMDS
# ----------------------------

Sample_Type <- data$Sample

# Remove metadata columns
data <- data[,-c(1:2)]

# Calculate Gower distance
diss_matrix <- as.matrix(daisy(functional_merged, metric = "gower"))

# Perform nMDS (2 dimensions)
set.seed(1)
nmds <- metaMDS(diss_matrix, k = 2)

nmds$stress  # Stress value


# ----------------------------
# Create NMDS Coordinates Dataframe
# ----------------------------

nmds_gower <- data.frame(
  Species = rownames(functional_filtered),
  MDS1 = nmds$points[,1],
  MDS2 = nmds$points[,2]
)


# ----------------------------
# Correlation Between Traits and NMDS Axes
# ----------------------------

correlation_traits <- data.frame(
  cor(cbind(functional[,2:ncol(functional)],
            nmds_gower[,c(2:3)]))
)

correlation_traits <- data.frame(
  round(correlation_traits * 100, 3)
)


# ----------------------------
# Identify Species by Sample Type
# ----------------------------

get_species_present <- function(data, sample_type) {
  data %>%
    filter(Sample == sample_type) %>%
    select(-1:-2) %>%
    summarise_all(~ any(. == 1)) %>%
    select(where(~ .)) %>%
    names()
}

species_traditional <- get_species_present(data_raw, "Traditional")
species_water       <- get_species_present(data_raw, "Water")
species_diet        <- get_species_present(data_raw, "Diet")


# ----------------------------
# Filter NMDS Data by Sample Type
# ----------------------------

filtered_traditional <- nmds_gower %>%
  filter(Species %in% species_traditional) %>%
  mutate(Sample = "Traditional")

filtered_water <- nmds_gower %>%
  filter(Species %in% species_water) %>%
  mutate(Sample = "Water")

filtered_diet <- nmds_gower %>%
  filter(Species %in% species_diet) %>%
  mutate(Sample = "Diet")

nmds_gower <- bind_rows(filtered_traditional,
                        filtered_water,
                        filtered_diet) %>%
  relocate(Sample, .before = 1)


# ----------------------------
# Apply Jitter to Avoid Overlapping
# ----------------------------

nmds_gower <- nmds_gower %>%
  group_by(Sample) %>%
  mutate_at(vars(MDS1, MDS2),
            list(~ . + jitter(0.01)))


# ----------------------------
# Identify Unique Species (Detected in Only One Method)
# ----------------------------

nmds_unique <- nmds_gower %>%
  group_by(Species) %>%
  filter(n() == 1) %>%
  ungroup()


# ----------------------------
# Create Hulls and Smooth Polygons for Visualization
# ----------------------------

find_hull <- function(nmds_gower)
  nmds_gower[chull(nmds_gower$MDS1, nmds_gower$MDS2), ]

hulls <- plyr::ddply(nmds_gower, "Sample", find_hull)

close_polygon <- function(data) {
  if (!all(data[1, ] == data[nrow(data), ])) {
    data <- rbind(data, data[1, ])
  }
  return(data)
}

smooth_hull <- function(hull_data, n = 500) {
  hull_data <- close_polygon(hull_data)
  t <- seq(0, 1, length.out = nrow(hull_data))
  t_interp <- seq(0, 1, length.out = n)
  x_smooth <- approx(t, hull_data$MDS1,
                     xout = t_interp,
                     method = "constant")$y
  y_smooth <- approx(t, hull_data$MDS2,
                     xout = t_interp,
                     method = "constant")$y
  data.frame(MDS1 = x_smooth,
             MDS2 = y_smooth,
             Sample = hull_data$Sample[1])
}

hulls_smooth <- plyr::ddply(hulls, "Sample", smooth_hull)


# ----------------------------
# Plotting NMDS
# ----------------------------

colors <- c("#FF8A9A", "#8AD8FF", "#8ADEB2")

set.seed(8)

nmds_gower %>%
  ggplot(aes(x = MDS1, y = MDS2)) +
  geom_polygon(data = hulls, aes(fill = Sample), alpha = 0.3) +
  geom_point(aes(color = Sample),
             shape = 21,
             alpha = 1.0,
             size = 3.5,
             stroke = 1.6) +
  geom_text_repel(
    data = nmds_unique,
    aes(x = MDS1, y = MDS2, label = Species),
    color = "grey20",
    size = 4,
    fontface = "italic",
    box.padding = 0.4,
    point.padding = 0.3,
    segment.color = "grey60",
    max.overlaps = Inf
  ) +
  coord_cartesian(
    xlim = c(min(nmds_unique$MDS1) - 0.013,
             max(nmds_unique$MDS1)),
    ylim = c(min(nmds_unique$MDS2) - 0.00,
             max(nmds_unique$MDS2))
  ) +
  ggtitle("nMDS Analysis Across Sampling Methods - Functional Approach") +
  scale_color_manual(name = "Sample Type",
                     values = colors,
                     breaks = c("Traditional", "Water", "Diet")) +
  scale_fill_manual(name = "Sample Type",
                    values = colors,
                    breaks = c("Traditional", "Water", "Diet")) +
  labs(x = "nMDS1", y = "nMDS2") +
  theme(panel.grid = element_blank(),
        panel.background = element_rect(fill = "white"),
        plot.title = element_text(hjust = 0.5, face = "bold"),
        axis.line = element_line(color = "grey"),
        legend.position = "bottom",
        legend.box = "horizontal",
        text = element_text(size = 17)) +
  guides(color = guide_legend(nrow = 1)) #12x10

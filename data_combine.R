# Data prep for bryophytes in bird nest materials. 

## create a wide format data with each row for each nest -----

library(tidyverse)

### Read file
mass <- read_csv("masstidy.csv")
mass2 <- read_csv("mossex.csv")
trail <- read_csv("nest_trail.csv",col_select = 1:3)

### wide format bryophytes
mass2_wide <- mass2 %>% 
  mutate(prop = Percent/100) %>% 
  select(Type, CodeName, prop) %>% 
  pivot_wider(names_from = Type, names_glue = "{Type}_prop", values_from = prop) 

### wide format all
nest <- mass %>% 
  mutate(prop = Percent/100) %>% 
  select(-Mass, -Percent) %>% 
  pivot_wider(names_from = Category, names_glue = "{Category}_prop", values_from = prop) %>% 
  left_join(trail, by = "CodeName") %>% 
  left_join(mass2_wide, by = "CodeName") %>% 
  rename(
    "nest_location" = `Major Habitat`,
    "foraging_location"= `Foraging Behaviour`,
    "nest_shape" = `Nest Type`,
    "bryophyte_prop" = "Bryo_prop",
    "liverwort_prop" = "Liverworts_prop"
  ) %>% 
  rename_with(tolower) %>% 
  mutate(
    nest_location = tolower(nest_location), 
    nest_shape = tolower(nest_shape), 
    foraging_location = tolower(foraging_location)
  )

## nest size variable ----

dimension <- read_csv("nest_dimension.csv", na = "N/A")
dimension2 <- dimension %>% 
  drop_na() %>% 
  column_to_rownames("code")

### PCA to combine data
dim_pca <- prcomp(dimension2[,2:5], center = T, scale. = T)

library(factoextra)
pdf(file = "PCA_nestsize.pdf", height = 5, width = 6)
fviz_pca_biplot(dim_pca, col.ind = "grey", geom.ind = "text", title = "PCA for nest size")
dev.off()

### extract PC1
pc_nest_size <- data.frame(codename = rownames(dimension2), pc_nest_size = dim_pca$x[,1])

## bird size ----
size <- read_csv("masstidy_Beak.csv", col_select = 1:15)

birdsize <- size %>% 
  filter(Category == "Bryo") %>% 
  select(CodeName, Size, mass) %>% 
  column_to_rownames("CodeName")

birdsize_pca <- prcomp(birdsize, center = T, scale. = T)

pdf(file = "PCA_birdsize.pdf", height = 5, width = 6)
fviz_pca_biplot(birdsize_pca, col.ind = "grey", geom.ind = "text", title = "PCA for bird size")
dev.off()

### extract PC1
pc_bird_size <- data.frame(codename = rownames(birdsize), pc_bird_size = birdsize_pca$x[,1])

## join_file ----
nest_all <- nest %>% 
  left_join(pc_nest_size) %>% 
  left_join(pc_bird_size)

## Write file ----
write_csv(nest_all, "nest_all.csv")



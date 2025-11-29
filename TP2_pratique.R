# Exercices d'application

# Déterminer la proportion de femme
df_femme <- df %>% filter(sexe == 1)
perc_femme = count(df_femme)/count(df)
perc_femme

df %>% 
  group_by(sexe) %>% 
  summarize (n = n()) %>% 
  mutate(prop_femme = n / sum(n)) %>% 
  filter(sexe == 2)

# Déterminer la proportion de femme par region
df %>% 
  group_by(s20b_1, sexe) %>% 
  summarize(n = n()) %>% 
  mutate(prop_region = n / sum(n))

# Déterminer le pourcentage de femmes de segment entrant pour chaque région
df %>% 
  group_by(s20b_1, sexe, segment) %>%
  summarize(n = n()) %>% 
  mutate(prop = n / sum(n)) %>% 
  filter (segment == "entrant", sexe == 2)


# Utilisation du package ggplot2

library(ggplot2)

ggplot (df, aes(segment)) + geom_bar()

ggplot(df) + 
  geom_bar(mapping = aes(segment), 
           fill = "blue")

ggplot(df) +
  geom_boxplot(mapping = aes(segment, age))+
  theme_classic()

ggplot(df) + 
  geom_point(aes(sexe, age))

df <- df %>% 
  mutate(fakeage = rnorm(n(), mean = 25, sd = 5))

ggplot(df) +
  geom_density(aes(fakeage), kernel = "gaussian")

ggplot(df) +
  geom_boxplot(mapping = aes(segment, fakeage))



# Installation de packages

packages <- c("skimr", "sp", "tidyverse", "tidymodels", "janitor")
for(pckgs in packages){
  if (!requireNamespace(pckgs, quietly = TRUE)) {
    install.packages(pckgs)
  }
  library(pckgs, character.only = TRUE)
}

df <- read_csv(file = "/home/alicheick/Documents/Introduction_au_langage_R/Data_YT/df_syn_eng.csv", 
               col_types = "iDiciiiicccciccdccddii"
               )
df

# Permet de nettoyer le nom des variables (Enlever les espaces, ...)
df <- df |> 
  janitor::clean_names()
glimpse(df)


# Permet d'appliquer une fonction spécifique aux différentes colonnes définies (En l'occurence la fonction as.factor)
# On met ces variables comme type as.factor parce qu'on ne veut pas qu'il soit considéré comme int 
# Car une moyenne sur ces types de variables ne seront pas pertinentes pour nous
df <- df |>
  mutate_at(.vars = c("office_id", "process_type", "import_type", "import_use",
                      "payment_type", "mode_of_transport", "country_of_departure",
                      "country_of_origin", "tax_type", "country_of_origin_indicator",
                      "fraud", "critical_fraud"), .funs = as.factor)
glimpse(df)

tibble(1:ncol(df))|>
  mutate(
    Name = names(map_chr(df, function(x) names(data.frame(x)))),
    Type = map_chr(df, typeof),
    Mean = map_dbl(df, function(x){
      if(is.numeric(x)){
        mean(x, na.rm = T)
      }else{
        NA
      }
    }
    ),
    Prop_miss = map_dbl(df, function(x) mean(is.na(x)))
  ) |>
  print(n =ncol(df))


# Les méthodes d'imputation updown(il s'agit plutôt du sens de lecture du fichier)

# Quand on fait l'imputation avec la stratégie du down, on lit le fichier en allant vers le bas et une fois qu'on rencontre une valeur manquante, 
# On la remplace par la dernière valeur non manquante lue.

# Quand on fait par contre l'imputation en 


# 
skimr::skim(df)


# Importation de la bibliothèque 
library(tidyverse)

df <- df|>
  group_by(importer_id)|>
  fill(seller_id, .direction="downup")|>
  ungroup()

skimr::skim(df)

df %>% 
  group_by(importer_id) %>% 
  arrange()
  filter(is.na(seller_id)) %>%



df %>% 
    group_by(importer_id) %>% 
    filter(sum(is.na(seller_id))>=1) %>% 
    arrange(importer_id, seller_id) %>% 
    print(n=220)
  
  
# Solution du professeur pour voir si dans la liste des déclarations, il y'a plus d'une valeur manquante par importer_id pour l'attribut seller_id
# Pour que ce soit vraiment fait, il faut l'utiliser avant la normalisation pour comprendre quelles importer_id a toutes ses déclarations avec seller_id NA
  df %>% 
  group_by(importer_id) %>% 
  mutate(nb_na = sum(is.na(seller_id)), 
         nb_dl = n()) %>% 
  filter(nb_na > 0) %>% 
  arrange(importer_id, seller_id) %>% 
  select(declarant_id, importer_id, seller_id, nb_dl, nb_na)

# Détermination des déclarations uniques
  df |>
    distinct(declaration_id, .keep_all = TRUE) 
  
  
  df |>
    rename(total_mass = net_mass)
  
  
# Importation de rnatural
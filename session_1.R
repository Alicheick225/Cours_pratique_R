# Mettre des brackets pour encadrer une fonction quand c'est plus d'une ligne

InstallPac <- function(packges){
  sapply(packges, function(packge) {
    if (!packge %in% installed.packages()[,1])
    install.packages(packge)
    }
    )
}

library(tidyverse)

InstallPac(c("ggplot2", "tidyverse"))

# Création d'un vecteur
a <-c(1, 2, 3)
b <- 1:100
b

# Création des classes
classe <- "M1"

# Changement de la classe d'une variable
class(classe) <- "DataScience"


# Création des matrices
mat <- matrix(b, nrow = 5)
mat
mat[3:4, 1:2]


list <- list (a = 1:100, b = rep(c("a", "b"), 10))

df <- data.frame(x = 1, y = 1:10)

x <- 5

if (x<5){
  print ("x est inf à 5")
}else if (x==5) {
  print("x est égal à 5")
}else{
  print("x est sup à 5")
}

# Déclaration d'une fonction 

add <- function(x, y = 2){
  return (x^2 + y)
}
add(2, 3)


# Exercices
Facto <- function (n){
  r <- 1
  for (i in seq(n)){
    r <- r * i
  }
  return (r)
}

Facto <- function(n){
  if (n==0){
    return (1)
  }else{
    return (Facto(n-1)*n)
  }
}

Facto(5)

Fib <- function(n){
  if (n>=0){
    if (n==0){
      return (0)
    }
    else if (n==1){
      return (1)
    }
    else{
      return (Fib(n-2)+Fib(n-1))
    }
  }
}

m <- matrix(c(1, 0, 3, 4, 5, 5, 0, 4, 5, 6, 3, 4, 0, 1, 3, 2), nrow=4)
m

# Récupérer diagonale de m
diagonale <- function(m){
  diagonale <- list()
  for(i in seq(1, 4)){
    for(j in seq(1, 4)){
      if (i == j){
        diagonale <- append(diagonale, m[i][j])
      }
    } 
  }
    return (diagonale)
    }

diagonale(m)

diag(m)
m[1:2,]
m[,3:4]
# calculer det
det (m)
solve(m)

Facto(3)
Fib(3)

# La fonction apply permet d'appliquer une fonction à des occurences d'une même fonction

apply(m, 1, mean)

m2 <- m 
dim(m2) <- c(2, 2, 4)
m2

apply(m2, 3, det)

dim(m)


# Exercice d'application

# Diviser une matrice carrée en dimension 4 et calculer le determinant de chaque matrice 

m3 <-m 
dim(m3) <- c (2, 2, 2, 2)
apply(m3, c(3, 4), det)

nonnul<-function (m, n, l){
  for (i in seq(n)){
    for (j in seq(l)){
      if (m[n][l] !=0){
        return (m[i][j])
      }
    }
  } 
}

# Retourner tous les élements non nuls de la matrice 
apply(m3, c(3, 4), function(m) m[i][j] if m[i][j]!=0 for )


# Tibble est une classe particulière de dataframe, qui est lui même une sous classe des listes

# Package readr pour la lecture (read_csv, read_csv2) et l'écriture (création) de fichiers (write_csv)

# Lecture
df <- read_csv2(
  file = "/home/alicheick/Documents/Introduction_au_langage_R/BaseExcel.csv",
  col_names = TRUE,
  col_types = "iffcfff"
)

df

# Ecriture
df2 <- df[sample(1:4950, 10), ]
df2

write_csv(
  df2, 
  file="/home/alicheick/Documents/Introduction_au_langage_R/test_writing.csv"
  )
# Le package dplyr permet de manipuler des données de type tibble (dans notre cas ici, il s'agit d'une sélection)
# Le premier argument de la fonction est déterminé par le caractère ' %>% '
df1 <- df %>% filter(s17a_bis == "50.000 f")
df1
# Le package tidyr permet de manipuler des donnnées de type tibble
df1 %>% separate_wider_delim(s17a_bis, delim=" ", names = c("salaire", "devise"))

# Le faire de manière plus simple sans créer de variables intermédiaires
df2 <- df %>% filter(s17a_bis == "50.000 f") %>% separate_wider_delim(s17a_bis, delim=" ", names = c("salaire", "devise"))
df2

sapply(df, function(v) sum(is.na(v)))

df$sexe[sample(1:nrow(df), 10)] <- NA

which(is.na(df$sexe))

drop_na(df$sexe)

drop_na(df, sexe)

fill(df,)

df1$s17a_bis=="50.000 f"

sum(df1$s17a_bis=="50.000 f")

# SS: Dplyr
modalite_age <- unique(df$age_cse)

table(df$age_cse)

df<-df %>% 
  mutate(age = if_else(age_cse == modalite_age[1], 17, NA)) %>% 
  mutate(age = if_else(age_cse == modalite_age[2], 25, age)) %>% 
  mutate(age = if_else(age_cse == modalite_age[3], 40, age))

df

length(modalite_age)

# Les pips: %>% 

# Calcul de la moyenne des âges
df %>% 
  summarize(avg = mean(age))

mean(df$age)

# Regrouper les éléments par sexe ensuite par segment

df %>% 
  group_by(sexe, segment) %>% 
  summarize(avg = mean(age))

# Cas particulier de la fonction count
df %>% 
  count(age) %>% 

# En bonne pratique, toujours faire des ungroup quand on passe à des opérations d'ensemble
df %>% 
  group_by(age) %>% 
  summarize(n = n()) %>% 
  mutate(prop = n / sum(n))

# Pour ranger le dataframe par ordre décroissant selon l'âge
df %>% 
  arrange(desc(age))

# Pour ranger le dataframe en ordre croissant selon le dataframe
df %>% 
  arrange(age)

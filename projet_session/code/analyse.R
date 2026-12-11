# Projet de session - POL-6078
# La transformation du mix électrique chinois

# Chargement des bibliothèques
library(tidyverse)

# Importation des données
data <- read_csv("data/ember_original.csv")

# Consultation des données
#View(data)

# Filtrage des données
chine <- data %>%
  filter(date >= 2010, date <= 2025) %>%
  filter(series %in% c("Coal", "Bioenergy", "Hydro", 
                       "Solar", "Wind"))
#View(chine)

# Création des deux catégories de production
chine$source <- ifelse(chine$series == "Coal",
                       "Charbon", "Renouvelables")

# Regroupement et calcul de la production annuelle
production <- chine %>%
  group_by(date, source) %>%
  summarise(production_twh = sum(generation_twh))
#View(production)

# Création du graphique et personnalisation des informations au survol
graphique <- ggplot(production,
                    aes(x = date,
                        y = production_twh,
                        color = source,
                        group = source,
                        text = paste0("Année : ", date,
                                      "<br>Production : ", production_twh, " TWh",
                                      "<br>Source : ", source))) +
  geom_line() +
  scale_color_manual(values = c("Charbon" = "black",
                                "Renouvelables" = "darkgreen")) +
  labs(title = "Production électrique en Chine (2010-2025)",
       subtitle = "Charbon et énergies renouvelables, 2010-2025",
       x = "Année",
       y = "Production électrique (TWh)",
       color = "Source d'électricité",
       caption = "Source : Ember") +
  theme_minimal()

# Visualisation interactive
library(plotly)

# Conversion en graphique interactif avec des infobulles personnalisées
ggplotly(graphique, tooltip = "text")


# Exportation du graphique
ggsave("images/graphique.png", graphique)

# Les fonctions View() ont été mises en commentaire afin de permettre le rendu du document Quarto en HTML. 
# Il suffit de retirer les # devant ces fonctions pour consulter les tableaux de données dans Positron.
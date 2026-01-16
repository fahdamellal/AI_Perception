# =========================
# R — 4 modèles (Régression)
# KNN, SVM (SVR), Arbre de décision, Random Forest
# X = toutes les colonnes sauf item7 (numériques seulement)
# y = item7
# =========================

# Packages (à installer si besoin)
# install.packages(c("readxl", "dplyr", "tibble", "tidymodels", "kknn", "kernlab", "rpart", "ranger"))

library(readxl)
library(dplyr)
library(tibble)
library(tidymodels)

# -------- 1) Charger l'Excel --------
df <- read_excel("Project statistique/statistique.xlsx",
                 sheet = "Réponses au formulaire 1")

cat("Shape:", nrow(df), "x", ncol(df), "\n")
cat("Colonnes:", paste(names(df), collapse = ", "), "\n")
print(head(df))

# -------- 2) Définir X et y --------
target <- "item7"
if (!(target %in% names(df))) {
  stop(paste0("Colonne cible '", target, "' introuvable. Vérifie names(df)."))
}

y <- df[[target]]

# Optionnel : forcer y en numérique si c'est un texte
y <- suppressWarnings(as.numeric(y))

X <- df %>%
  select(-all_of(target)) %>%
  select(where(is.numeric))

# Filière : si elle est un code numérique mais doit être catégorielle,
# ton code Python finit par l'IGNORER (car tu ne gardes que les colonnes numériques au preprocessing).
# On reproduit ce comportement : on la convertit en texte puis on la sort des prédicteurs numériques.
if ("Filière" %in% names(X)) {
  X <- X %>% mutate(Filière = as.character(Filière))
}

# Garder uniquement les colonnes numériques finales (donc "Filière" est écartée si convertie)
num_cols <- X %>% select(where(is.numeric)) %>% names()
X <- X %>% select(all_of(num_cols))

cat("\nX shape:", nrow(X), "x", ncol(X), "| y length:", length(y), "\n")
cat("\nNum cols:", paste(num_cols, collapse = ", "), "\n")

# Données finales
data_model <- bind_cols(X, item7 = y) %>% drop_na(item7)

# -------- 5) Split train/test --------
set.seed(42)
split_obj  <- initial_split(data_model, prop = 0.8)  # pas de stratification en régression
train_data <- training(split_obj)
test_data  <- testing(split_obj)

# -------- 4) Préprocessing (impute median + scale) --------
rec <- recipe(item7 ~ ., data = train_data) %>%
  step_impute_median(all_predictors()) %>%
  step_normalize(all_predictors())

# gamma="scale" côté sklearn (après standardisation) ~ 1 / n_features
p <- ncol(train_data) - 1
sigma_scale <- 1 / p

# -------- 6) Modèles --------
models <- list(
  "KNN" = nearest_neighbor(neighbors = 7) %>%
    set_mode("regression") %>%
    set_engine("kknn"),
  
  "SVM(SVR-RBF)" = svm_rbf(cost = 10, rbf_sigma = sigma_scale) %>%
    set_mode("regression") %>%
    set_engine("kernlab"),
  
  "DecisionTree" = decision_tree() %>%
    set_mode("regression") %>%
    set_engine("rpart"),
  
  "RandomForest" = rand_forest(trees = 300) %>%
    set_mode("regression") %>%
    set_engine("ranger", num.threads = parallel::detectCores())
)

# -------- 7) Entraîner + évaluer --------
metric_fns <- metric_set(mae, rmse, rsq)

results <- list()
trained_workflows <- list()

for (name in names(models)) {
  wf <- workflow() %>%
    add_recipe(rec) %>%
    add_model(models[[name]])
  
  fit_wf <- fit(wf, data = train_data)
  
  preds <- predict(fit_wf, new_data = test_data) %>%
    bind_cols(test_data %>% select(item7))
  
  mets <- metric_fns(preds, truth = item7, estimate = .pred) %>%
    select(.metric, .estimate) %>%
    tidyr::pivot_wider(names_from = .metric, values_from = .estimate) %>%
    mutate(mse = rmse^2) %>%                 # <-- MSE calculée
    mutate(Model = name) %>%
    select(Model, mae, mse, rsq)
  
  results[[name]] <- mets
  trained_workflows[[name]] <- fit_wf
}

results_df <- dplyr::bind_rows(results) %>%
  arrange(desc(rsq))

cat("\n=== Résultats (test set) ===\n")
print(results_df)


# -------- 8) Détails du meilleur modèle --------
best_model_name <- results_df$Model[1]
best_wf <- trained_workflows[[best_model_name]]

cat("\nMeilleur modèle:", best_model_name, "\n")

y_pred_best <- predict(best_wf, new_data = test_data)
print(head(y_pred_best))

### 1 ###

library(dplyr)

# Definir ruta de acceso #
here <- getwd()
base_path <- file.path(here, "UCI HAR Dataset")

# Carga de tabla features
features <- read.table(file.path(base_path, "features.txt"), col.names = c("idx", "name"), stringsAsFactors = FALSE)

# Carga de datos
X_test <- read.table(file.path(base_path, "test", "X_test.txt"), header = FALSE)
X_train <- read.table(file.path(base_path, "train", "X_train.txt"), header = FALSE)

# Renombrar columnas con números consecutivos
colnames(X_test)  <- as.character(features$idx)
colnames(X_train) <- as.character(features$idx)

# Unificar datos
X_data <- bind_rows(X_train, X_test)

### 2 ###

# Mapear variables mean y std
keep_pos <- which(grepl("mean\\(\\)|std\\(\\)", features$name))
X_data <- X_data[, keep_pos, drop = FALSE]

### 3 ###

# Carga de categorias de actividades para unirla al dataframe completo (X_data) 
activity_labels <- read.table(file.path(base_path, "activity_labels.txt"),  col.names = c("activity_id", "activity_label"),  stringsAsFactors = FALSE)

# Carga y unificación de datos de actividades
y_test  <- read.table(file.path(base_path, "test",  "y_test.txt"),  col.names = "activity_id")
y_train <- read.table(file.path(base_path, "train", "y_train.txt"), col.names = "activity_id")
y_data <- bind_rows(y_train, y_test)

# Asignación de actividades relacionada a cada código de actividad de la tabla activity_labels.txt
activity <- factor(y_data$activity_id, levels = activity_labels$activity_id, labels = activity_labels$activity_label)

# Asignar actividad a la base general
X_data <- mutate(X_data, activity = activity)


### 4 ###

# Creación de función para reasignación caracteres de las variables 
make_descriptive <- function(x) {
  x <- gsub("\\(\\)", "", x)                 # remove ()
  x <- gsub("[,]", "_", x)                   # comas → _
  x <- gsub("-", "_", x)                     # guiones → _
  x <- gsub("\\(", "_", x); x <- gsub("\\)", "", x)  # paréntesis restantes → _
  x <- gsub("^t", "time_", x)                # dominio tiempo
  x <- gsub("^f", "freq_", x)                # dominio frecuencia
  x <- gsub("Acc", "Accelerometer", x)
  x <- gsub("Gyro", "Gyroscope", x)
  x <- gsub("Mag", "Magnitude", x)
  x <- gsub("BodyBody", "Body", x)           # corrección de duplicado
  x <- gsub("Body", "Body", x)
  x <- gsub("Gravity", "Gravity", x)
  x <- gsub("meanFreq", "MeanFrequency", x)  # meanFreq() ≠ mean()
  # Ejes
  x <- gsub("_X$", "_X", x); x <- gsub("_Y$", "_Y", x); x <- gsub("_Z$", "_Z", x)
  # Normalización final
  x <- gsub("_+", "_", x)
  x <- tolower(x)
  x
}

# Mapear nombres de columnas corregidos
clean_names <- make_descriptive(features$name)
desc_map    <- stats::setNames(clean_names, as.character(features$idx))

cn <- colnames(X_data)
is_measure <- cn %in% names(desc_map)
cn[is_measure] <- desc_map[cn[is_measure]]
colnames(X_data) <- make.unique(cn, sep = "_")

### 5 ###

# Cargar sujetos y unir en el MISMO orden que X_data 
subject_train <- read.table(file.path(base_path, "train", "subject_train.txt"),col.names = "subject")
subject_test  <- read.table(file.path(base_path, "test",  "subject_test.txt"),col.names = "subject")
subject_data <- bind_rows(subject_train, subject_test)

# Anexar sujeto
X_data <- mutate(X_data, subject = subject_data$subject)

# Crear el conjunto ordenado por actividad y sujeto. Resumir solo columnas numéricas.
tidy_avg <- X_data %>%
  group_by(activity, subject) %>%
  summarise(
    across(where(is.numeric), ~ mean(.x, na.rm = TRUE), .names = "mean_{.col}"),
    .groups = "drop"
  ) %>%
  arrange(subject, activity)

# Exportar el archivo tidy_avd
write.table(tidy_avg, file = "tidy_avg.txt", row.name = FALSE)
library(R6)

Cleaner <- R6Class(
  "Cleaner",
  private = list(
    raw_vec = NULL,
    validate = function(x) {
      if (!is.numeric(x) || length(x) == 0) {
        stop("Numeric value empty")
      }
    }
  ),
  public = list(
    data = NULL,
    num_rows = NULL,
    num_cols = NULL,
    
    initialize = function(x) {
      private$validate(x)
      private$raw_vec <- as.numeric(x)
      self$data <- private$raw_vec
      self$num_rows <- 1L
      self$num_cols <- as.integer(length(private$raw_vec))
    },
    
    clean_na = function(change_for = 0) {
      self$data[is.na(self$data)] <- change_for
      invisible(self)
    },
    
    clean_na_as_mean = function() {
      mean_without_na <- mean(self$data, na.rm = TRUE)
      if (!is.na(mean_without_na)) {
        self$data[is.na(self$data)] <- mean_without_na
      }
      invisible(self)
    },
    
    matrix_to_vector = function(mat) {
      m <- as.matrix(mat)
      if (!is.numeric(m) || length(m) == 0) {
        stop("Matrix empty")
      }
      storage.mode(m) <- "double"
      
      self$num_cols <- as.integer(ncol(m))
      self$num_rows <- as.integer(nrow(m))
      self$data <- as.numeric(t(m))
      
      invisible(self)
    },
    
    normalization = function() {
      mean_value <- mean(self$data, na.rm = TRUE)
      standard_deviation <- sd(self$data, na.rm = TRUE)
      
      if (is.na(standard_deviation) || standard_deviation == 0) {
        self$data <- rep(0, length(self$data))
      } else {
        self$data <- (self$data - mean_value) / standard_deviation
      }
      
      invisible(self)
    },
    
    summary = function() {
      sd_val <- if (length(self$data) > 1) sd(self$data, na.rm = TRUE) else 0
      if (is.na(sd_val)) sd_val <- 0
      
      list(
        vector_size = length(self$data),
        num_rows = self$num_rows,
        num_cols = self$num_cols,
        mean_value = mean(self$data, na.rm = TRUE),
        sd_value = as.numeric(sd_val),
        values = self$data
      )
    },
    
    export_tensor_payload = function() {
      if (is.null(self$data) || is.null(self$num_rows) || is.null(self$num_cols)) {
        stop("Dados ou dimensoes ainda nao foram definidos.")
      }
      if (anyNA(self$data)) {
        stop("Ainda existem valores NA; limpe antes de exportar.")
      }
      
      list(
        num_rows = as.integer(self$num_rows),
        num_cols = as.integer(self$num_cols),
        values = as.numeric(self$data)
      )
    }
  )
)
unclean_df <- read.csv("unclean_df.csv", stringsAsFactors = FALSE)
mat_unclean <- data.matrix(unclean_df)

output_data <- Cleaner$new(c(0))
output_data$matrix_to_vector(mat_unclean)
output_data$clean_na_as_mean()
output_data$normalization()

payload <- output_data$export_tensor_payload()

df_clean <- data.frame(
  index = seq_along(payload$values),
  value = payload$values,
  num_rows = payload$num_rows,
  num_cols = payload$num_cols
)
write.csv(df_clean, "cleaned_df.csv", row.names = FALSE)
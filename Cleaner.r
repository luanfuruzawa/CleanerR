  library(R6)
  Cleaner <- R6Class(
    "Cleaner",
    private = list(
      raw_vec=NULL,
      validate = function(x){
        if(!is.numeric(x) || length(x)==0){
          stop("Numeric value empty")
        }
      }
    ),
    public = list(
      data = NULL,
      num_rows = NULL,
      num_cols = NULL,
      
      initialize = function(x){
        private$validate(x)
        self$data <- private$raw_vec
        self$num_rows <- 1L
        private$raw_vec <- as.numeric(x)
        self$data <- private$raw_vec
      },
      clean_na = function(change_for = 0){
        self$data[is.na(self$data)]<- change_for
        invisible(self)
      },
      clean_na_as_mean = function(){
        mean_without_na <- mean(self$data, na.rm = TRUE)
        if(!is.na(mean_without_na)){
          self$data[is.na(self$data)] <- mean_without_na
        }
        invisible(self)
      },
      matrix_to_vector = function(mat){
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
      normalization = function(){
        #z-score for now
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
      }
    )
  ) 
  
  # =====================================================================
  # NOVO TESTE GERAL: cobrindo vetor, matriz, clean_na, mean e z-score
  # =====================================================================
  
  # 1. Teste com vetor simples + clean_na(change_for = 0)
  vet <- Cleaner$new(c(5, NA, 15, NA, 25))
  vet$clean_na(change_for = 0)
  cat("--- Vetor com NA trocado por 0 ---\n")
  print(vet$summary())
  
  # 2. Teste com matriz 3x4 + clean_na_as_mean() + normalization()
  mat_novo <- matrix(
    c(12,  NA,  20,  24,
      8,  16,  NA,  28,
      10,  14,  18,  NA),
    nrow = 3, ncol = 4, byrow = TRUE
  )
  
  c_mat <- Cleaner$new(c(0))
  c_mat$matrix_to_vector(mat_novo)
  c_mat$clean_na_as_mean()
  
  cat("\n--- Matriz 3x4 apos imputacao pela media (antes do z-score) ---\n")
  print(c_mat$summary())
  
  c_mat$normalization()
  res_norm <- c_mat$summary()
  
  cat("\n--- Matriz 3x4 apos z-score ---\n")
  cat("Dimensoes:", res_norm$num_rows, "x", res_norm$num_cols,
      "| Tamanho:", res_norm$vector_size, "\n")
  cat("Media (~0):", round(res_norm$mean_value, 10),
      "| Desvio padrao (~1):", round(res_norm$sd_value, 10), "\n")
  print(round(res_norm$values, 3))
  
  # Conferência exata contra o cálculo manual em row-major
  mat_limpa_ref <- mat_novo
  mat_limpa_ref[is.na(mat_limpa_ref)] <- mean(mat_novo, na.rm = TRUE)
  vec_ref <- as.numeric(t(mat_limpa_ref))
  z_ref <- (vec_ref - mean(vec_ref)) / sd(vec_ref)
  stopifnot(max(abs(c_mat$data - z_ref)) < 1e-12)
  cat("Validacao numerica row-major + z-score: OK!\n")
  
  # 3. Gráficos do resultado normalizado
  plot(c_mat$data,
       type = "b",
       main = "Matriz 3x4 (row-major) apos z-score",
       xlab = "Indice do vetor",
       ylab = "Valor z-score")
  abline(h = 0, lty = 2)
  
  barplot(c_mat$data,
          names.arg = seq_along(c_mat$data),
          main = "Valores z-score por posicao",
          xlab = "Posicao",
          ylab = "Z-score")
  
  mat_reconstruida <- matrix(
    c_mat$data,
    nrow = c_mat$num_rows,
    ncol = c_mat$num_cols,
    byrow = TRUE
  )
  
  image(
    t(mat_reconstruida[nrow(mat_reconstruida):1, , drop = FALSE]),
    main = "Mapa de calor da matriz 3x4 normalizada",
    axes = FALSE
  )
  axis(1, at = seq(0, 1, length.out = c_mat$num_cols),
       labels = paste0("C", seq_len(c_mat$num_cols)))
  axis(2, at = seq(0, 1, length.out = c_mat$num_rows),
       labels = paste0("R", rev(seq_len(c_mat$num_rows))))
  
  # 4. Casos de borda e erro
  c_const <- Cleaner$new(c(4, 4, 4, 4))
  c_const$normalization()
  stopifnot(all(c_const$data == 0))
  
  try(Cleaner$new(numeric(0)))
  try(Cleaner$new("invalido"))
  try(c_mat$matrix_to_vector(matrix(numeric(0), nrow = 0, ncol = 0)))
# ===============================
# Robust Circle Fitting - Main
# ===============================

set.seed(1L)

# Required library
if (!require(sp)) {
  install.packages("sp")
  library(sp)
}

# -------------------------------
# Paths (relative & portable)
# -------------------------------
ruta_archivos <- "data/raw/"
ruta_salida   <- "results/pdf/"

# Create output folders if needed
if (!dir.exists("results")) dir.create("results")
if (!dir.exists(ruta_salida)) dir.create(ruta_salida, recursive = TRUE)

# -------------------------------
# Load functions
# -------------------------------
source("scripts/nelder_mead.R")
source("scripts/least_squares.R")
source("scripts/ransac.R")
source("scripts/hough_transform.R")
source("scripts/convex_hull.R")
source("scripts/plotting.R")

# -------------------------------
# Initialize result matrices
# -------------------------------
radio <- matrix(NA, ncol = 6, nrow = 0)
colnames(radio) <- c("Circle",
                     "Nelder-Mead",
                     "Least-Squares",
                     "RANSAC",
                     "Hough",
                     "Convex-Hull")

c_x <- radio
c_y <- radio

# -------------------------------
# Load datasets
# -------------------------------
circulos <- list.files(ruta_archivos)

if (length(circulos) == 0) {
  stop("No CSV files found in data/raw/")
}

# -------------------------------
# Main Loop
# -------------------------------
for (nombre in circulos) {

  cat("Processing:", nombre, "\n")

  path <- file.path(ruta_archivos, nombre)
  p <- read.csv(path, header = TRUE)

  # Ensure column names are x and y
  colnames(p) <- c("x", "y")

  p <- p * 10

  # ---- Apply methods ----
  sol_nelder  <- nelder_mead_renglon(p)
  sol_min_cua <- min_cua(p)
  sol_ransac  <- ransac(p, 0.5, 34)
  sol_hough   <- hough_bueno(p)
  sol_hull    <- conv_hull(p)

  # ---- Store results ----
  radio <- rbind(radio, c(nombre,
                           sol_nelder[3],
                           sol_min_cua[3],
                           sol_ransac[3],
                           sol_hough[3],
                           sol_hull[3]))

  c_x <- rbind(c_x, c(nombre,
                       sol_nelder[1],
                       sol_min_cua[1],
                       sol_ransac[1],
                       sol_hough[1],
                       sol_hull[1]))

  c_y <- rbind(c_y, c(nombre,
                       sol_nelder[2],
                       sol_min_cua[2],
                       sol_ransac[2],
                       sol_hough[2],
                       sol_hull[2]))

  # ---- Generate PDF plot ----
  numero <- tools::file_path_sans_ext(nombre)
  img_plot <- file.path(ruta_salida, paste0(numero, ".pdf"))

  pdf(img_plot)

  plot(p,
       xlab = "X",
       ylab = "Y",
       main = paste("Circle Fitting -", numero))

  legend("topright",
         legend = c("Nelder-Mead",
                    "Least-Squares",
                    "RANSAC",
                    "Hough",
                    "Convex-Hull"),
         lty = c(1,2,1,1,2),
         cex = 0.8)

  lines(grafica(sol_nelder))
  lines(grafica(sol_min_cua), lty = 2)
  lines(grafica(sol_ransac))
  lines(grafica(sol_hough))
  lines(grafica(sol_hull), lty = 2)

  dev.off()
}

# -------------------------------
# Save CSV results
# -------------------------------
write.csv(radio, "results/radio.csv", row.names = FALSE)
write.csv(c_x,   "results/c_x.csv",   row.names = FALSE)
write.csv(c_y,   "results/c_y.csv",   row.names = FALSE)

cat("Finished successfully.\n")

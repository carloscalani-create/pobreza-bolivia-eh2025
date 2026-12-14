# Ejecutar una vez desde la carpeta del proyecto
pk <- c("rmarkdown","knitr","flexdashboard","plotly","crosstalk","DT","ggplot2","cluster","tinytex")
falta <- pk[!pk %in% rownames(installed.packages())]
if (length(falta)) install.packages(falta)
if (!tinytex::is_tinytex() && !nzchar(Sys.which("pdflatex"))) tinytex::install_tinytex()
rmarkdown::render("dashboard.Rmd", output_dir = "docs", output_file = "index.html")
rmarkdown::render("informe.Rmd")

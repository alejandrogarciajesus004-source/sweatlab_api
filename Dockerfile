FROM rstudio/plumber:latest

RUN R -e "install.packages(c('readxl', 'dplyr', 'stringr', 'jsonlite'), repos='https://cloud.r-project.org')"

COPY plumber.R /app/plumber.R
EXPOSE 8000

CMD ["R", "-e", "port <- as.numeric(Sys.getenv('PORT', 8000)); pr <- plumber::plumb('/app/plumber.R'); pr$run(host='0.0.0.0', port=port)"]
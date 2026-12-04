FROM rstudio/plumber:latest

RUN R -e "install.packages(c('readxl', 'dplyr', 'stringr', 'jsonlite'), repos='https://cloud.r-project.org')"

COPY plumber.R /app/plumber.R
EXPOSE 8000

CMD ["/app/plumber.R"]

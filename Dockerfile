FROM rstudio/plumber
LABEL org.opencontainers.image.authors="Ron Richardson <ron.richardson@gmail.com>"

RUN R -e "install.packages('base64enc')"

RUN chmod -R 1777 /tmp

# RUN groupadd -g 1000 dockergroup && useradd -m -u 1000 -g 1000 dockeruser
# RUN chown -R dockeruser:dockergroup /tmp
# USER dockeruser:dockergroup

COPY TADA.RData /TADA.RData

# COPY MFH_2025.csv /MFH_2025.csv
# COPY MFH2_2025_nores.csv /MFH2_2025_nores.csv
# COPY MFH2_2025.csv /MFH2_2025.csv
# COPY MUS_2025_nores.csv /MUS_2025_nores.csv
# COPY MUS_2025.csv /MUS_2025.csv

COPY api.R /api.R

CMD ["/app/plumber.R", "/api.R"]
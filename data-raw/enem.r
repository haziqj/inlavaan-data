# Written by Elias Krainski
library(data.table)
library(tidyverse)

## ----- Download --------------------------------------------------------------
ddir <- here::here("data-raw/")
fl0 <- "microdados_enem_2023.zip"
lfl <- paste0(ddir, fl0)

url0 <- "https://download.inep.gov.br/microdados/"
url <- paste0(url0, fl0)

if (!file.exists(lfl)) {
  options(timeout = 1e9)
  ## please do this after July 24, 2024
  ## if this does not work (due SSL peer certificate or SSH remote key not OK)
  ## this can be note manually by cliking at the link in 'url0'
  download.file(url, lfl)
}

if (!file.exists("data-raw/DADOS/MICRODADOS_ENEM_2023.csv"))
  unzip(lfl, exdir = "data-raw/")

## ----- Prepare ---------------------------------------------------------------
rfile <- "data-raw/enem_selected.RData"

if(file.exists(rfile)) {
  load(rfile)
} else {
  fl <- "data-raw/DADOS/MICRODADOS_ENEM_2023.csv"
  d1 <- read.csv2(fl, nrows=1)

  vnames <- c(
    "CO_MUNICIPIO_ESC",       ## local as the municipality of student's school
    "CO_MUNICIPIO_PROVA",     ## municipality where the student went to do the exam
    "TP_FAIXA_ETARIA",        ## age group
    "TP_ANO_CONCLUIU",        ## year finished (high school)
    "TP_SEXO",                ## gender
    "TP_COR_RACA",            ## color/race
    "TP_ESCOLA",              ## school type
    "TP_DEPENDENCIA_ADM_ESC", ## School adim dependency
    "Q006",                   ## montly family income (group)
    "Q016",                   ## microwave at home
    "Q022",                   ## Cellphone at home
    "Q025",                   ## Internet access at home
    "TX_RESPOSTAS_MT",        ## vector of student answers
    "TX_GABARITO_MT",         ## vector of correct answers
    "NU_NOTA_MT"              ## score given
  )
  jj <- pmatch(vnames, colnames(d1))

  data0 <- as.data.frame(fread(fl, select = jj))

  ## not every one who subscribe for the test actualy takes it!
  length(ii <- which(!is.na(data0$NU_NOTA_MT)))

  # table(data0$TP_ESCOLA[ii]) ## code 1 is "no answer" !!!
  # table(data0$TP_ANO_CONCLUIU[ii]) ## code 0 is "no answer" !!!
  # table(data0$TP_FAIXA_ETARIA[ii]) ## code 0 is "no answer" !!!
  # table(data0$TP_COR_RACA[ii]) ## code 0 is "no answer" (not many)

  ## age group
  data0$agec <- findInterval(
    data0$TP_FAIXA_ETARIA,
    c(1:4, 6, 11, 12, 14) - 0.5
  ) - 1

  addmargins(
    table(
      data0$TP_FAIXA_ETARIA,
      data0$agec
    )
  )

  ## local: student school municipality
  ##  (but if ESC this is missing, taken exam municipality is assumed)
  data0$local <-
    ifelse(
      is.na(data0$CO_MUNICIPIO_ESC),
      data0$CO_MUNICIPIO_PROVA,
      data0$CO_MUNICIPIO_ESC
    )

  jj2 <- c(rev(-1:0) + ncol(data0), 5:6, 9:12, 13:14, 15)
  nj2 <- length(jj2)

  ## The fastest way to produce the data is to first
  ## write the vectors into unquoted text files then
  ## read it later and then compute the 0|1 data

  sfile <- "data-raw/mat_selected.txt"
  if(!file.exists(sfile)) {
    write.table(
      x = data0[ii, jj2],
      file = sfile,
      quote = FALSE,
      col.names = FALSE,
      row.names = FALSE,
      sep = ""
    )
  }

  sfw <- fwf_widths(
    widths = c(7,
               rep(1, nj2-4 + 45*2), 5),
    col_names = c("local",
                  "agec",
                  "gender",
                  "race",
                  "incomec",
                  "microwave",
                  "cellphone",
                  "Internet",
                  paste0("i", 1:45),
                  paste0("a", 1:45),
                  "score")
  )

  data1 <- as.data.frame(read_fwf(
    file = sfile,
    col_positions = sfw,
    col_types = paste(c(rep("c", nj2-3 + 45 * 2), "d"),
                      collapse = "")
  ))

  ### the zero/one data
  jj3 <- nj2 - 3 + 1:45
  dim(ymat <- (data1[, jj3] == data1[, 45+jj3]) + 0L)
  ymat[data1[, jj3] == '.'] <- NA

  sdata <- list(
    local = as.integer(as.character(data1$local)),
    agec = as.integer(as.character(data1$agec)),
    gender = (data1$gender == "M")+0L,
    race = as.integer(as.character(data1$race)),
    incomec = pmatch(data1$incomec, LETTERS, duplicates.ok = TRUE),
    microwave = pmatch(data1$microwave, LETTERS, duplicates.ok = TRUE),
    cellphone = pmatch(data1$cellphone, LETTERS, duplicates.ok = TRUE),
    Internet = pmatch(data1$Internet, LETTERS, duplicates.ok = TRUE),
    score = data1$score
  )

  save(
    list = c('sdata', 'ymat'),
    file = rfile
  )

  system(paste("ls -lh", rfile))

}

## ----- ENEM ------------------------------------------------------------------
items <- as_tibble(ymat)
colnames(items) <- paste0("y", 1:45)
enem <-
  as_tibble(sdata) |>
  bind_cols(items)

set.seed(123)
enem_small <- slice_sample(enem, n = 2000)

save(enem, enem_small, file = "data/enem.RData")

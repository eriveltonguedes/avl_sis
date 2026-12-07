worker_sia <- function(arquivo) {
  
  read.dbc::read.dbc(arquivo) |>
    data.table::setDT() |>
    #dplyr::filter(stringr::str_detect(PA_PROC_ID, "^09")) |>
    tratar_sia() |>
    janitor::clean_names()
}
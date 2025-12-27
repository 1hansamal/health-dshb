
get_data <- function(dataset_id = NULL, indicator_id = NULL, country_iso3 = NULL, skip = 0) {

    api_base <- "https://data360api.worldbank.org/data360/data?"

    dataset <- paste0(c("DATABASE_ID=", dataset_id), collapse = "")
    indicator_list <- paste0(indicator_id, collapse = ",")
    indicators <- paste0(c("INDICATOR=", indicator_list), collapse = "")
    countries <- paste0(c("REF_AREA=", country_iso3), collapse = "")
    skip_n <- paste0(c("skip=", skip), collapse = "")

    query <- paste0(c(dataset, indicators, countries, skip_n), collapse = "&")
    dl_url <<- paste0(api_base, query, sep = "")
    df_compiled <- jsonlite::fromJSON(dl_url, flatten = TRUE, simplifyDataFrame = TRUE)
    names(df_compiled)[names(df_compiled) == "Country ID"] <- "Country ISO3"
    names(df_compiled)[names(df_compiled) == "Value Type"] <- "Subindicator Type"

    return(df_compiled[["value"]])
}

search_data <- function(search_term = NULL, limit_results = 10, skip = 0) {
    req <- httr2::request("https://data360api.worldbank.org/data360/searchv2") |>
        httr2::req_method("POST") |>
        httr2::req_headers(
            accept = "application/json",
            `content-type` = "application/json"
        ) |>
        httr2::req_body_json(list(
            count = "false",
            skip = skip,
            orderby = "series_description/name",
            select = "series_description/idno, series_description/name, series_description/database_id",
            search = search_term,
            top = limit_results
        ))
    
    resp <<- req |> httr2::req_perform() |> httr2::resp_body_json()
    
    df <- data.frame(NULL)
    df_n <- length(resp$value)
    if (df_n > 1) {
        for(i in 1:df_n) {
            df <- rbind(df, resp$value[[i]]$series_description)
        }
    } else if (df_n == 1) {
        df <- resp$value[[1]]$series_description
    }
    
    return(df)
}
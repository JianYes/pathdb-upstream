#' List the Tables of a Species Database
#'
#' Lists the tables in the database of a species. The tables are described
#' in [get_table()].
#'
#' @param dataset Character. Dataset name of the species from
#'   [search_species()], e.g. `"hsapiens_gene_ensembl"` (Human). If `NULL`
#'   (default), the tables of the species list (as in pathdb 0.1.0).
#' @inheritParams pathdb-deprecated
#'
#' @returns A character vector of table names. Not all species have the
#'   same tables; for example, `source` exists only for some species.
#' @family database access
#' @export
#'
#' @examplesIf interactive() && curl::has_internet()
#' # Dataset name of Human, from search_species("Human")
#' dataset <- "hsapiens_gene_ensembl"
#'
#' # Tables of the Human database
#' list_tables(dataset)
#'
#' # The source table (origin and version of the pathway data, see
#' # get_table()) exists only for some species:
#' # Human has one, the Indian cobra has not
#' "source" %in% list_tables(dataset)
#' "source" %in% list_tables("nnaja_gene_ensembl")
#'
list_tables <- function(dataset = NULL, species_id = NULL) {
    dataset <- resolve_dataset(dataset, species_id)
    conn <- open_database(dataset)
    on.exit(DBI::dbDisconnect(conn))

    x <- DBI::dbListTables(conn)

    return(x)
}

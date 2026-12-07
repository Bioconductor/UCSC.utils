### =========================================================================
### UCSC_dbselect()
### -------------------------------------------------------------------------
###


.make_SQL_SELECT <- function(from, columns=NULL, where=NULL, MoreSQL=NULL)
{
    if (!(isSingleString(from) && nzchar(from)))
        stop(wmsg("'from' must be a single (non-empty) string"))

    if (is.null(columns)) {
        columns <- "*"
    } else {
        if (!is.character(columns))
            stop(wmsg("'columns' must be NULL or a character vector"))
        if (length(columns) == 0L)
            stop(wmsg("'columns' cannot have length zero"))
        if (anyNA(columns) || !all(nzchar(columns)))
            stop(wmsg("'columns' cannot contain NAs or empty strings"))
        columns <- paste0(columns, collapse=",")
    }

    SQL <- sprintf("SELECT %s FROM %s", columns, from)

    if (!is.null(where)) {
        if (!(isSingleString(where) && nzchar(where)))
            stop(wmsg("'where' must be NULL or a single (non-empty) string"))
        SQL <- paste(SQL, "WHERE", where)
    }

    if (!is.null(MoreSQL)) {
        if (!is.character(MoreSQL))
            stop(wmsg("'MoreSQL' must be NULL or a character vector"))
        if (length(MoreSQL) != 0L)
            SQL <- paste(SQL, paste(MoreSQL, collapse=" "))
    }
    SQL
}

.fix_RMariaDB_blobs <- function(df, try.blob.as.list=FALSE)
{
    stopifnot(is.data.frame(df), isTRUEorFALSE(try.blob.as.list))
    idx <- which(vapply(df, inherits, logical(1), "blob"))
    df[idx] <- lapply(df[idx],
        function(col) {
            if (try.blob.as.list) {
                col2 <- try(toListOfIntegerVectors(col), silent=TRUE)
                if (!inherits(col2, "try-error"))
                    return(col2)
            }
            vapply(col, rawToChar, character(1), USE.NAMES=FALSE)
        }
    )
    df
}

### Starting with RMariaDB 1.4.0, columns of type INT UNSIGNED are returned
### as numeric vectors instead of integer vectors. UCSC uses this type for
### genomic positions (e.g. txStart, chromEnd) so we turn these columns back
### into integer vectors, as long as all their values fit.
### Note that RMariaDB doesn't let us tell an INT UNSIGNED column apart
### from a FLOAT or DOUBLE column so we need to ask the server.
.fix_RMariaDB_int_unsigned <- function(df, dbconn, from)
{
    idx <- which(vapply(df, is.double, logical(1)))
    ## Only query the server if there's something to fix and 'from' is
    ## a plain table name (e.g. not a JOIN).
    if (length(idx) == 0L || !grepl("^[A-Za-z0-9_]+$", from))
        return(df)
    ## 'from' is passed as a bound parameter, never pasted into the SQL.
    SQL <- paste("SELECT column_name FROM information_schema.columns",
                 "WHERE table_schema=DATABASE() AND table_name=?",
                 "AND column_type LIKE 'int%unsigned'")
    int_unsigned_cols <- DBI::dbGetQuery(dbconn, SQL, params=list(from))[[1L]]
    idx <- idx[names(df)[idx] %in% int_unsigned_cols]
    df[idx] <- lapply(df[idx],
        function(col) {
            if (all(is.na(col) | col <= .Machine$integer.max))
                col <- as.integer(col)
            col
        }
    )
    df
}

.unmangle_RMariaDB_colnames <- function(colnames)
{
    stopifnot(is.character(colnames))
    ncol <- length(colnames)
    if (ncol == 0L)
        return(colnames)

    ## Identify columns with the dumb suffixes.
    dumb_suffixes <- paste0("..", seq_len(ncol))
    nc1 <- nchar(colnames)
    nc2 <- nchar(dumb_suffixes)
    suffixes <- substr(colnames, start=nc1-nc2+1L, stop=nc1)
    idx <- which(suffixes == dumb_suffixes)

    ## Remove the dumb suffixes.
    colnames[idx] <- substr(colnames[idx], start=1L, stop=nc1[idx]-nc2[idx])

    colnames
}

### See https://genome.ucsc.edu/goldenpath/help/mysql.html for how to connect
### to a MariaDB server at UCSC.
### Here is an example of how to query the server on the US west coast from
### the Unix command line:
###
###   mysql --user=genome --host=genome-mysql.soe.ucsc.edu mm10 \
###         -e "select count(*) from knownToLocusLink;"
###
### By default UCSC_dbselect() uses the server located on the US west coast.
UCSC_dbselect <- function(dbname, from, columns=NULL, where=NULL, MoreSQL=NULL,
                          host="genome-mysql.soe.ucsc.edu", port=3306,
                          try.blob.as.list=FALSE)
{
    S4Vectors:::load_package_gracefully("DBI", "by UCSC_dbselect()")
    S4Vectors:::load_package_gracefully("RMariaDB", "by UCSC_dbselect()")
    stopifnot(isTRUEorFALSE(try.blob.as.list))

    SQL <- .make_SQL_SELECT(from, columns=columns, where=where, MoreSQL=MoreSQL)
    dbconn <- DBI::dbConnect(RMariaDB::MariaDB(), dbname=dbname,
                                                  username="genome",
                                                  host=host,
                                                  port=port)
    on.exit(DBI::dbDisconnect(dbconn))
    ans <- DBI::dbGetQuery(dbconn, SQL)

    ## Undo some of the unfortunate things RMariaDB does to the result.
    ans <- .fix_RMariaDB_blobs(ans, try.blob.as.list=try.blob.as.list)
    colnames(ans) <- .unmangle_RMariaDB_colnames(colnames(ans))
    ans <- .fix_RMariaDB_int_unsigned(ans, dbconn, from)
    ans
}


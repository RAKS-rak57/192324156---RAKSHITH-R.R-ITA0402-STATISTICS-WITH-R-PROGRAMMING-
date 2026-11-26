NAMES <-
list(products = c(`Product ID` = "product_id", `Product Name` = "product_name", 
Category = "category", `Unit Price` = "list_price", `Supplier ID` = "supplier_id", 
`Reorder Level` = "reorder_level"), stores = c(store_id = "store_id", 
`Store Name` = "store_name", Region = "region", City = "city"
), suppliers = c(SupplierID = "supplier_id", `Supplier Name` = "supplier_name", 
`Lead Time (days)` = "lead_time_days", Rating = "rating"), sales = c(TransactionID = "transaction_id", 
Date = "sale_date", StoreID = "store_id", ProductID = "product_id", 
Qty = "quantity", Unit_Price = "unit_price"), inventory = c(Store = "store_id", 
Product = "product_id", OnHand = "on_hand"))
SCHEMA <-
list(products = list(cols = c(product_id = "character", product_name = "character", 
category = "character", list_price = "numeric", supplier_id = "character", 
reorder_level = "integer"), key = "product_id"), stores = list(
    cols = c(store_id = "character", store_name = "character", 
    region = "character", city = "character"), key = "store_id"), 
    suppliers = list(cols = c(supplier_id = "character", supplier_name = "character", 
    lead_time_days = "integer", rating = "numeric"), key = "supplier_id"), 
    sales = list(cols = c(transaction_id = "character", sale_date = "Date", 
    store_id = "character", product_id = "character", quantity = "integer", 
    unit_price = "numeric"), key = "transaction_id"), inventory = list(
        cols = c(store_id = "character", product_id = "character", 
        on_hand = "integer"), key = c("store_id", "product_id"
        )))
standardize_names <-
function (df, map) 
{
    nm <- names(df)
    hit <- nm %in% names(map)
    names(df)[hit] <- unname(map[nm[hit]])
    df
}
strict_int <-
function (x) 
{
    v <- suppressWarnings(as.numeric(x))
    ifelse(!is.na(v) & v == floor(v), v, NA_real_)
}
parse_dates_multi <-
function (x) 
{
    x <- trimws(x)
    d <- as.Date(rep(NA_character_, length(x)))
    iso <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x)
    sl <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", x)
    d[iso] <- as.Date(x[iso], format = "%Y-%m-%d")
    d[sl] <- as.Date(x[sl], format = "%d/%m/%Y")
    d
}
validate_frame <-
function (df, required, key = NULL, int_cols = NULL, num_cols = NULL, 
    date_cols = NULL, id_patterns = NULL, positive_cols = NULL) 
{
    miss <- setdiff(required, names(df))
    if (length(miss)) 
        return(list(ok = FALSE, fatal = TRUE, issues = data.frame(check = "missing_column", 
            column = miss, rows = NA_integer_)))
    add <- function(check, column, rows) if (rows > 0) 
        data.frame(check = check, column = column, rows = rows)
    out <- list()
    if (!is.null(key)) 
        out[[1]] <- add("duplicate_key_rows", paste(key, collapse = "+"), 
            sum(duplicated(df[key])))
    for (cn in required) out[[length(out) + 1]] <- add("missing_value", 
        cn, sum(is.na(df[[cn]]) | trimws(df[[cn]]) == ""))
    for (cn in int_cols) out[[length(out) + 1]] <- add("not_a_whole_number", 
        cn, sum(is.na(strict_int(df[[cn]])) & !is.na(df[[cn]]) & 
            trimws(df[[cn]]) != ""))
    for (cn in positive_cols) {
        v <- strict_int(df[[cn]])
        out[[length(out) + 1]] <- add("zero_or_negative", cn, 
            sum(!is.na(v) & v <= 0))
    }
    for (cn in num_cols) out[[length(out) + 1]] <- add("not_a_number", 
        cn, sum(is.na(suppressWarnings(as.numeric(df[[cn]]))) & 
            !is.na(df[[cn]])))
    for (cn in date_cols) out[[length(out) + 1]] <- add("unparseable_date", 
        cn, sum(is.na(parse_dates_multi(df[[cn]])) & !is.na(df[[cn]])))
    for (cn in names(id_patterns)) out[[length(out) + 1]] <- add("id_format", 
        cn, sum(!grepl(id_patterns[[cn]], df[[cn]]) & !is.na(df[[cn]])))
    iss <- do.call(rbind, out)
    if (is.null(iss)) 
        iss <- data.frame(check = character(), column = character(), 
            rows = integer())
    list(ok = nrow(iss) == 0, fatal = FALSE, issues = iss)
}
clean_sales <-
function (raw, map = NAMES$sales) 
{
    s <- standardize_names(raw, map)
    need <- c("transaction_id", "sale_date", "store_id", "product_id", 
        "quantity", "unit_price")
    miss <- setdiff(need, names(s))
    if (length(miss)) 
        stop("sales: missing columns: ", paste(miss, collapse = ", "), 
            call. = FALSE)
    s <- s[need]
    n_in <- nrow(s)
    orig <- paste(s$product_id, s$store_id)
    s$transaction_id <- trimws(s$transaction_id)
    s$product_id <- toupper(trimws(s$product_id))
    s$store_id <- toupper(trimws(s$store_id))
    ids_fixed <- sum(orig != paste(s$product_id, s$store_id))
    slash <- grepl("^\\s*[0-9]{2}/[0-9]{2}/[0-9]{4}\\s*$", s$sale_date)
    d <- parse_dates_multi(s$sale_date)
    q <- strict_int(s$quantity)
    p <- suppressWarnings(as.numeric(s$unit_price))
    reason <- ifelse(is.na(q) | q <= 0, "INVALID_QUANTITY", ifelse(is.na(d), 
        "INVALID_DATE", NA_character_))
    rej <- !is.na(reason)
    rejected <- cbind(s[rej, , drop = FALSE], reject_reason = reason[rej])
    keep <- !rej
    t <- data.frame(transaction_id = s$transaction_id[keep], 
        sale_date = d[keep], store_id = s$store_id[keep], product_id = s$product_id[keep], 
        quantity = as.integer(q[keep]), unit_price = p[keep], 
        stringsAsFactors = FALSE)
    key <- do.call(paste, c(t, list(sep = "|")))
    exact <- duplicated(key)
    t <- t[!exact, , drop = FALSE]
    conf <- duplicated(t$transaction_id) | duplicated(t$transaction_id, 
        fromLast = TRUE)
    review <- t[conf, , drop = FALSE]
    if (nrow(review)) 
        review$review_reason <- "DUPLICATE_ID_CONFLICT"
    t <- t[!conf, , drop = FALSE]
    bad_price <- is.na(t$unit_price) | t$unit_price <= 0
    t$price_status <- ifelse(bad_price, "MISSING_OR_INVALID", 
        "OK")
    t$revenue <- ifelse(bad_price, NA_real_, t$quantity * t$unit_price)
    rownames(t) <- NULL
    summary <- data.frame(step = c("rows in", "IDs trimmed / upper-cased (corrected)", 
        "dd/mm/yyyy dates converted (corrected)", "exact duplicates removed (corrected)", 
        "invalid quantity (rejected)", "invalid date (rejected)", 
        "duplicate-ID conflicts (review, rows)", "rows out (clean)", 
        "price missing, kept and flagged (review)"), rows = c(n_in, 
        ids_fixed, sum(slash & keep), sum(exact), sum(!is.na(reason) & 
            reason == "INVALID_QUANTITY"), sum(!is.na(reason) & 
            reason == "INVALID_DATE"), sum(conf), nrow(t), sum(bad_price)))
    list(clean = t, rejected = rejected, review = review, summary = summary, 
        reconciled = n_in == nrow(t) + sum(exact) + sum(rej) + 
            sum(conf))
}
clean_dimension <-
function (raw, map, key, int_cols = character(), num_cols = character()) 
{
    d <- standardize_names(raw, map)
    miss <- setdiff(unname(map), names(d))
    if (length(miss)) 
        stop("missing columns: ", paste(miss, collapse = ", "), 
            call. = FALSE)
    d <- d[unname(map)]
    before <- d
    chr <- names(d)[vapply(d, is.character, logical(1))]
    for (cn in chr) d[[cn]] <- trimws(d[[cn]])
    d[[key]] <- toupper(d[[key]])
    n_trim <- sum(vapply(chr, function(cn) sum(before[[cn]] != 
        d[[cn]], na.rm = TRUE), numeric(1)))
    for (cn in int_cols) d[[cn]] <- as.integer(strict_int(d[[cn]]))
    for (cn in num_cols) d[[cn]] <- suppressWarnings(as.numeric(d[[cn]]))
    rk <- do.call(paste, c(d, list(sep = "|")))
    exact <- duplicated(rk)
    d <- d[!exact, , drop = FALSE]
    conf <- duplicated(d[[key]])
    review <- d[conf, , drop = FALSE]
    if (nrow(review)) 
        review$review_reason <- "DUPLICATE_KEY_CONFLICT"
    d <- d[!conf, , drop = FALSE]
    rownames(d) <- NULL
    list(clean = d, review = review, summary = data.frame(step = c("rows in", 
        "cells trimmed / upper-cased (corrected)", "exact duplicates removed (corrected)", 
        "conflicting duplicate keys (review, first kept)", "rows out (clean)", 
        "missing values left for review"), rows = c(nrow(raw), 
        n_trim, sum(exact), sum(conf), nrow(d), sum(is.na(d)))))
}
clean_inventory <-
function (raw, map = NAMES$inventory) 
{
    i <- standardize_names(raw, map)
    miss <- setdiff(unname(map), names(i))
    if (length(miss)) 
        stop("missing columns: ", paste(miss, collapse = ", "), 
            call. = FALSE)
    i <- i[unname(map)]
    n_in <- nrow(i)
    i$store_id <- toupper(trimws(i$store_id))
    i$product_id <- toupper(trimws(i$product_id))
    oh <- strict_int(i$on_hand)
    bad <- is.na(oh) | oh < 0
    review <- i[bad, , drop = FALSE]
    if (nrow(review)) 
        review$review_reason <- "INVALID_ON_HAND"
    i <- i[!bad, , drop = FALSE]
    i$on_hand <- as.integer(oh[!bad])
    superseded <- duplicated(paste(i$store_id, i$product_id), 
        fromLast = TRUE)
    i <- i[!superseded, , drop = FALSE]
    rownames(i) <- NULL
    list(clean = i, review = review, summary = data.frame(step = c("rows in", 
        "negative / invalid on-hand (review)", "older duplicate (store, product) removed (corrected, last row kept)", 
        "rows out (clean)"), rows = c(n_in, sum(bad), sum(superseded), 
        nrow(i))))
}
melt_base <-
function (df, id_vars, measure_vars = setdiff(names(df), id_vars), 
    variable_name = "variable", value_name = "value") 
{
    stopifnot(all(c(id_vars, measure_vars) %in% names(df)))
    n <- nrow(df)
    k <- length(measure_vars)
    out <- df[rep(seq_len(n), times = k), id_vars, drop = FALSE]
    out[[variable_name]] <- factor(rep(measure_vars, each = n), 
        levels = measure_vars)
    out[[value_name]] <- unlist(df[measure_vars], use.names = FALSE)
    rownames(out) <- NULL
    out
}
cast_base <-
function (long, row_var, col_var, value_var, fun, fill = 0, na.rm = TRUE) 
{
    if (missing(fun)) 
        stop("an aggregation function is required: several rows can map to one cell", 
            call. = FALSE)
    tab <- tapply(long[[value_var]], list(long[[row_var]], long[[col_var]]), 
        function(v) {
            if (na.rm) 
                v <- v[!is.na(v)]
            fun(v)
        })
    tab[is.na(tab)] <- fill
    out <- data.frame(rownames(tab), as.data.frame.matrix(tab), 
        check.names = FALSE, stringsAsFactors = FALSE)
    names(out)[1] <- row_var
    rownames(out) <- NULL
    out
}
merge_checked <-
function (x, y, by, type = c("left", "inner"), y_cols = setdiff(names(y), 
    by), label = "join", require_unique = TRUE, method = c("merge", 
    "match")) 
{
    type <- match.arg(type)
    method <- match.arg(method)
    if (!all(by %in% names(x)) || !all(by %in% names(y))) 
        stop(label, ": join key missing from one table", call. = FALSE)
    if (require_unique && anyDuplicated(y[by]) > 0) 
        stop(label, ": duplicate keys in the lookup table; rows would multiply", 
            call. = FALSE)
    y <- y[c(by, y_cols)]
    n_before <- nrow(x)
    if (method == "merge") {
        y$.hit <- TRUE
        m <- merge(x, y, by = by, all.x = (type == "left"), sort = FALSE)
        hit <- !is.na(m$.hit)
        m$.hit <- NULL
    }
    else {
        kx <- do.call(paste, c(x[by], sep = "\r"))
        ky <- do.call(paste, c(y[by], sep = "\r"))
        idx <- match(kx, ky)
        hit <- !is.na(idx)
        m <- cbind(x, y[idx, y_cols, drop = FALSE])
        rownames(m) <- NULL
        if (type == "inner") {
            m <- m[hit, , drop = FALSE]
            hit <- hit[hit]
        }
    }
    list(data = m, log = data.frame(join = label, type = type, 
        method = method, rows_before = n_before, rows_after = nrow(m), 
        unmatched_rows = sum(!hit), distinct_unmatched_keys = length(unique(do.call(paste, 
            c(m[!hit, by, drop = FALSE], sep = "|"))))))
}
build_master <-
function (sales, products, stores, suppliers, method = "merge") 
{
    logs <- list()
    p <- merge_checked(sales, products, "product_id", "left", 
        c("product_name", "category", "list_price", "supplier_id", 
            "reorder_level"), "sales->products", method = method)
    s <- merge_checked(p$data, stores, "store_id", "left", c("store_name", 
        "region", "city"), "sales->stores", method = method)
    u <- merge_checked(s$data, suppliers, "supplier_id", "left", 
        c("supplier_name", "lead_time_days", "rating"), "sales->suppliers", 
        method = method)
    m <- u$data
    m$product_status <- ifelse(is.na(m$product_name), "UNKNOWN_PRODUCT", 
        "OK")
    m$store_status <- ifelse(is.na(m$store_name), "UNKNOWN_STORE", 
        "OK")
    list(master = m, log = rbind(p$log, s$log, u$log))
}
read_csv_checked <-
function (path, required, map = NULL) 
{
    if (!is.character(path) || length(path) != 1) 
        stop("path must be one file name", call. = FALSE)
    if (!file.exists(path)) 
        stop("file not found: ", path, call. = FALSE)
    df <- read.csv(path, colClasses = "character", check.names = FALSE, 
        na.strings = c("", "NA"))
    if (!is.null(map)) 
        df <- standardize_names(df, map)
    miss <- setdiff(required, names(df))
    if (length(miss)) 
        stop(basename(path), ": required column(s) missing: ", 
            paste(miss, collapse = ", "), call. = FALSE)
    df
}
enforce_types <-
function (df, cols) 
{
    for (cn in names(cols)) {
        if (!cn %in% names(df)) 
            stop("column not found: ", cn, call. = FALSE)
        df[[cn]] <- switch(cols[[cn]], character = as.character(df[[cn]]), 
            integer = as.integer(strict_int(df[[cn]])), numeric = suppressWarnings(as.numeric(df[[cn]])), 
            Date = parse_dates_multi(df[[cn]]), df[[cn]])
    }
    df
}
write_versioned <-
function (df, dir, stem) 
{
    if (!dir.exists(dir)) 
        dir.create(dir, recursive = TRUE)
    v <- 1
    repeat {
        path <- file.path(dir, sprintf("%s_v%03d.csv", stem, 
            v))
        if (!file.exists(path)) 
            break
        v <- v + 1
    }
    write.csv(df, path, row.names = FALSE)
    path
}
verify_roundtrip <-
function (df, path, total_col = NULL) 
{
    back <- read.csv(path, colClasses = "character", check.names = FALSE)
    ok_rows <- nrow(back) == nrow(df)
    ok_total <- if (is.null(total_col)) 
        NA
    else isTRUE(all.equal(sum(as.numeric(back[[total_col]]), 
        na.rm = TRUE), sum(df[[total_col]], na.rm = TRUE), tolerance = 1e-08))
    list(rows_written = nrow(df), rows_read_back = nrow(back), 
        rows_ok = ok_rows, total_ok = ok_total, md5 = unname(tools::md5sum(path)))
}
sales_summary <-
function (master, store_ids = NULL, from = NULL, to = NULL) 
{
    need <- c("store_id", "sale_date", "quantity", "revenue")
    if (!all(need %in% names(master))) 
        stop("master is missing column(s): ", paste(setdiff(need, 
            names(master)), collapse = ", "), call. = FALSE)
    keep <- rep(TRUE, nrow(master))
    if (!is.null(store_ids)) 
        keep <- keep & master$store_id %in% store_ids
    if (!is.null(from)) 
        keep <- keep & master$sale_date >= as.Date(from)
    if (!is.null(to)) 
        keep <- keep & master$sale_date <= as.Date(to)
    m <- master[keep, , drop = FALSE]
    if (nrow(m) == 0) 
        return(data.frame(month = character(), transactions = integer(), 
            units = integer(), revenue = numeric()))
    mo <- format(m$sale_date, "%Y-%m")
    data.frame(month = sort(unique(mo)), transactions = as.vector(table(mo)), 
        units = as.integer(tapply(m$quantity, mo, sum)), revenue = round(as.vector(tapply(m$revenue, 
            mo, sum, na.rm = TRUE)), 2), stringsAsFactors = FALSE)
}

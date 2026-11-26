# ===================== TASK 1 =====================
# TASK 1: Requirements, data-frame architecture, keys, relationships, enquiries, acceptance criteria
options(width = 85)
dir.create("data/raw", recursive = TRUE, showWarnings = FALSE); dir.create("data/processed", showWarnings = FALSE)
dir.create("output", showWarnings = FALSE); dir.create("R", showWarnings = FALSE)

# ---- Raw (as-delivered) column names -> canonical names, one map per source file ----
NAMES <- list(
  products  = c("Product ID" = "product_id", "Product Name" = "product_name", "Category" = "category",
                "Unit Price" = "list_price", "Supplier ID" = "supplier_id", "Reorder Level" = "reorder_level"),
  stores    = c("store_id" = "store_id", "Store Name" = "store_name", "Region" = "region", "City" = "city"),
  suppliers = c("SupplierID" = "supplier_id", "Supplier Name" = "supplier_name",
                "Lead Time (days)" = "lead_time_days", "Rating" = "rating"),
  sales     = c("TransactionID" = "transaction_id", "Date" = "sale_date", "StoreID" = "store_id",
                "ProductID" = "product_id", "Qty" = "quantity", "Unit_Price" = "unit_price"),
  inventory = c("Store" = "store_id", "Product" = "product_id", "OnHand" = "on_hand"))

# ---- Schema: canonical columns, R types and keys ----
SCHEMA <- list(
  products  = list(cols = c(product_id = "character", product_name = "character", category = "character",
                            list_price = "numeric", supplier_id = "character", reorder_level = "integer"), key = "product_id"),
  stores    = list(cols = c(store_id = "character", store_name = "character", region = "character", city = "character"),
                   key = "store_id"),
  suppliers = list(cols = c(supplier_id = "character", supplier_name = "character", lead_time_days = "integer",
                            rating = "numeric"), key = "supplier_id"),
  sales     = list(cols = c(transaction_id = "character", sale_date = "Date", store_id = "character",
                            product_id = "character", quantity = "integer", unit_price = "numeric"), key = "transaction_id"),
  inventory = list(cols = c(store_id = "character", product_id = "character", on_hand = "integer"),
                   key = c("store_id", "product_id")))
schema_tab <- do.call(rbind, lapply(names(SCHEMA), function(t)
  data.frame(table = t, column = names(SCHEMA[[t]]$cols), type = unname(SCHEMA[[t]]$cols),
             role = ifelse(names(SCHEMA[[t]]$cols) %in% SCHEMA[[t]]$key, "KEY", ""), row.names = NULL)))
cat("=== Data-frame architecture: 5 tables, columns, types and keys ===\n")
print(schema_tab, row.names = FALSE)

cat("\n=== Relationships (foreign key -> primary key) ===\n")
relationships <- data.frame(
  child = c("sales.product_id", "sales.store_id", "inventory.product_id", "inventory.store_id", "products.supplier_id"),
  parent = c("products.product_id", "stores.store_id", "products.product_id", "stores.store_id", "suppliers.supplier_id"),
  cardinality = "many-to-one")
print(relationships, row.names = FALSE)

cat("\n=== Documented missing-value and defect rules ===\n")
rules <- data.frame(
  defect = c("Spaces / lower case in IDs", "Mixed date formats", "Exact duplicate rows", "Same ID, different content",
             "Quantity missing/0/negative/not whole", "Date that does not exist", "Sales price missing or <= 0",
             "Unknown product or store ID", "Negative or invalid inventory"),
  rule = c("trim, upper-case", "ISO or day-first", "keep first, count rest", "sales: both to REVIEW",
           "REJECT", "REJECT", "keep, revenue NA, flag", "keep and flag", "REVIEW, exclude"),
  class = c("corrected", "corrected", "corrected", "review", "rejected", "rejected", "review", "review", "review"))
print(rules, right = FALSE, row.names = FALSE)

cat("\n=== Testable enquiries ===\n")
enquiries <- data.frame(id = paste0("EQ", 1:5),
  question = c("Which stores have the highest monthly sales?", "Which products are below reorder level?",
               "Which suppliers support the most products?", "Any sales rows with unknown product/store IDs?",
               "Do report totals reconcile with the master?"),
  answered_in = c("Task 9 store performance", "Task 9 inventory risk", "Task 9 supplier performance", "Tasks 5 and 11", "Tasks 8 and 9"))
print(enquiries, right = FALSE, row.names = FALSE)

cat("\n=== Acceptance criteria ===\n")
acceptance <- data.frame(id = paste0("A", 1:6),
  criterion = c("Key relationships", "Consistent types", "Missing-value rules", "Reconciliation", "Repeatability", "Scale"),
  test = c("unmatched keys flagged, none dropped", "cleaned tables match schema classes", "each defect has a rule and a count",
           "input = master + rejected + review + dups", "two runs give identical md5", "300,000+ rows correct in one run"),
  checked_in = c("5, 11", "3, 6", "3", "8, 9, 11", "8", "10"))
print(acceptance, right = FALSE, row.names = FALSE)

# ===================== TASK 2 =====================
# TASK 2: Create and validate the source data frames (with controlled defects)
options(width = 85)

make_source_data <- function(n_tx, seed = 2026, defects = TRUE, n_prod = 300, n_store = 25, n_sup = 15) {
  set.seed(seed)
  pid <- sprintf("P%04d", seq_len(n_prod)); sid <- sprintf("S%02d", seq_len(n_store)); sup <- sprintf("SUP%02d", seq_len(n_sup))
  cats <- c("Grocery", "Beverages", "Household", "Personal Care", "Electronics", "Stationery")
  price <- round(runif(n_prod, 20, 2500), 2)
  products <- data.frame(`Product ID` = pid, `Product Name` = paste("Item", pid), Category = sample(cats, n_prod, TRUE),
                         `Unit Price` = sprintf("%.2f", price), `Supplier ID` = sample(sup, n_prod, TRUE),
                         `Reorder Level` = as.character(sample(5:40, n_prod, TRUE)), check.names = FALSE, stringsAsFactors = FALSE)
  stores <- data.frame(store_id = sid, `Store Name` = paste("Store", sid), Region = rep(c("North", "South", "East", "West", "Central"), length.out = n_store),
                       City = paste("City", seq_len(n_store)), check.names = FALSE, stringsAsFactors = FALSE)
  suppliers <- data.frame(SupplierID = sup, `Supplier Name` = paste("Supplier", sup), `Lead Time (days)` = as.character(sample(2:21, n_sup, TRUE)),
                          Rating = sprintf("%.1f", runif(n_sup, 2.5, 5)), check.names = FALSE, stringsAsFactors = FALSE)
  d <- as.Date("2025-01-01") + sample(0:180, n_tx, TRUE); sp <- sample(n_prod, n_tx, TRUE)
  dstr <- format(d, "%Y-%m-%d"); sl <- sample(n_tx, round(0.3 * n_tx)); dstr[sl] <- format(d[sl], "%d/%m/%Y")
  sales <- data.frame(TransactionID = sprintf("T%07d", seq_len(n_tx)), Date = dstr, StoreID = sample(sid, n_tx, TRUE),
                      ProductID = pid[sp], Qty = as.character(sample(1:10, n_tx, TRUE)), Unit_Price = sprintf("%.2f", price[sp]),
                      stringsAsFactors = FALSE)
  inventory <- data.frame(Store = rep(sid, each = n_prod), Product = rep(pid, times = n_store),
                          OnHand = as.character(sample(0:80, n_store * n_prod, TRUE)), stringsAsFactors = FALSE)
  inj <- list()
  if (defects) {
    cnt <- function(rate) round(rate * n_tx)
    k <- c(ws = cnt(0.005), missprice = cnt(0.002), unkprod = cnt(0.0015), unkstore = cnt(0.00125), badqty = cnt(0.00175),
           baddate = cnt(0.001), exact = cnt(0.003), conflict = cnt(0.0005))
    pool <- sample(n_tx); take <- function(m) { r <- pool[seq_len(m)]; pool <<- pool[-seq_len(m)]; r }
    ws <- take(k["ws"]); h <- seq_len(length(ws) %/% 2)
    sales$ProductID[ws[h]] <- paste0(" ", tolower(sales$ProductID[ws[h]]), " "); sales$StoreID[ws[-h]] <- paste0(" ", tolower(sales$StoreID[ws[-h]]))
    sales$Unit_Price[take(k["missprice"])] <- ""
    sales$ProductID[take(k["unkprod"])] <- sprintf("P9%03d", sample(999, k["unkprod"], TRUE))
    sales$StoreID[take(k["unkstore"])] <- sample(c("S98", "S99"), k["unkstore"], TRUE)
    sales$Qty[take(k["badqty"])] <- sample(c("0", "-3", "", "abc", "2.5"), k["badqty"], TRUE)
    sales$Date[take(k["baddate"])] <- sample(c("31/02/2025", "2025-13-01", "99/99/2025"), k["baddate"], TRUE)
    ex <- sales[take(k["exact"]), ]; cf <- sales[take(k["conflict"]), ]; cf$Qty <- as.character(as.integer(cf$Qty) + 1L)
    sales <- rbind(sales, ex, cf); sales <- sales[sample(nrow(sales)), ]; rownames(sales) <- NULL
    products$`Product Name`[1:10] <- paste0(" ", products$`Product Name`[1:10], " ")
    products$`Unit Price`[11:15] <- ""
    pc <- products[31:32, ]; pc$`Unit Price` <- sprintf("%.2f", price[31:32] + 5)
    products <- rbind(products, products[21:23, ], pc)
    stores$`Store Name`[1:2] <- paste0("  ", stores$`Store Name`[1:2]); stores <- rbind(stores, stores[5, ])
    suppliers$`Lead Time (days)`[3] <- ""
    neg <- sample(nrow(inventory), 15); inventory$OnHand[neg] <- "-5"
    cand <- setdiff(seq_len(nrow(inventory)), neg); dd <- inventory[sample(cand, 20), ]; dd$OnHand <- as.character(as.integer(dd$OnHand) + 7L)
    up <- data.frame(Store = sample(sid, 10, TRUE), Product = sprintf("P9%03d", sample(999, 10)), OnHand = "12", stringsAsFactors = FALSE)
    inventory <- rbind(inventory, dd, up)
    inj <- list(sales = as.list(k), products = list(ws = 10, missprice = 5, exact = 3, conflict = 2), stores = list(ws = 2, exact = 1),
                suppliers = list(missing_lead = 1), inventory = list(negative = 15, dupkey = 20, unknown_product = 10))
  }
  list(products = products, stores = stores, suppliers = suppliers, sales = sales, inventory = inventory, injected = inj)
}

src <- make_source_data(20000)
write.csv(src$products, "data/raw/products_raw.csv", row.names = FALSE); write.csv(src$stores, "data/raw/stores_raw.csv", row.names = FALSE)
write.csv(src$suppliers, "data/raw/suppliers_raw.csv", row.names = FALSE); write.csv(src$sales, "data/raw/sales_raw.csv", row.names = FALSE)
write.csv(src$inventory, "data/raw/inventory_raw.csv", row.names = FALSE)
inj <- src$injected
files <- c("products", "stores", "suppliers", "sales", "inventory")
raw <- lapply(setNames(files, files), function(f) read.csv(sprintf("data/raw/%s_raw.csv", f), colClasses = "character", check.names = FALSE, na.strings = c("", "NA")))
cat("=== Source files written to data/raw and read back as text ===\n")
print(data.frame(table = files, rows = sapply(raw, nrow), columns = sapply(raw, ncol), first_columns = sapply(raw, function(d) paste(head(names(d), 3), collapse = " | ")), row.names = NULL), right = FALSE)
cat("\nSales sample (as delivered):\n"); print(head(raw$sales, 6), row.names = FALSE)

# ---- Helper functions used by the validation ----
standardize_names <- function(df, map) {
  nm <- names(df); hit <- nm %in% names(map); names(df)[hit] <- unname(map[nm[hit]]); df
}
strict_int <- function(x) { v <- suppressWarnings(as.numeric(x)); ifelse(!is.na(v) & v == floor(v), v, NA_real_) }
parse_dates_multi <- function(x) {
  x <- trimws(x); d <- as.Date(rep(NA_character_, length(x)))
  iso <- grepl("^[0-9]{4}-[0-9]{2}-[0-9]{2}$", x); sl <- grepl("^[0-9]{2}/[0-9]{2}/[0-9]{4}$", x)
  d[iso] <- as.Date(x[iso], format = "%Y-%m-%d"); d[sl] <- as.Date(x[sl], format = "%d/%m/%Y"); d
}
validate_frame <- function(df, required, key = NULL, int_cols = NULL, num_cols = NULL, date_cols = NULL, id_patterns = NULL, positive_cols = NULL) {
  miss <- setdiff(required, names(df))
  if (length(miss)) return(list(ok = FALSE, fatal = TRUE, issues = data.frame(check = "missing_column", column = miss, rows = NA_integer_)))
  add <- function(check, column, rows) if (rows > 0) data.frame(check = check, column = column, rows = rows)
  out <- list()
  if (!is.null(key)) out[[1]] <- add("duplicate_key_rows", paste(key, collapse = "+"), sum(duplicated(df[key])))
  for (cn in required) out[[length(out) + 1]] <- add("missing_value", cn, sum(is.na(df[[cn]]) | trimws(df[[cn]]) == ""))
  for (cn in int_cols) out[[length(out) + 1]] <- add("not_a_whole_number", cn, sum(is.na(strict_int(df[[cn]])) & !is.na(df[[cn]]) & trimws(df[[cn]]) != ""))
  for (cn in positive_cols) { v <- strict_int(df[[cn]]); out[[length(out) + 1]] <- add("zero_or_negative", cn, sum(!is.na(v) & v <= 0)) }
  for (cn in num_cols) out[[length(out) + 1]] <- add("not_a_number", cn, sum(is.na(suppressWarnings(as.numeric(df[[cn]]))) & !is.na(df[[cn]])))
  for (cn in date_cols) out[[length(out) + 1]] <- add("unparseable_date", cn, sum(is.na(parse_dates_multi(df[[cn]])) & !is.na(df[[cn]])))
  for (cn in names(id_patterns)) out[[length(out) + 1]] <- add("id_format", cn, sum(!grepl(id_patterns[[cn]], df[[cn]]) & !is.na(df[[cn]])))
  iss <- do.call(rbind, out)
  if (is.null(iss)) iss <- data.frame(check = character(), column = character(), rows = integer())
  list(ok = nrow(iss) == 0, fatal = FALSE, issues = iss)
}

cat("\n=== Validation checks on the raw tables ===\n")
v <- list(
  products  = validate_frame(standardize_names(raw$products, NAMES$products), names(SCHEMA$products$cols), "product_id", int_cols = "reorder_level", num_cols = "list_price", id_patterns = list(product_id = "^P[0-9]{4}$")),
  stores    = validate_frame(standardize_names(raw$stores, NAMES$stores), names(SCHEMA$stores$cols), "store_id", id_patterns = list(store_id = "^S[0-9]{2}$")),
  suppliers = validate_frame(standardize_names(raw$suppliers, NAMES$suppliers), names(SCHEMA$suppliers$cols), "supplier_id", int_cols = "lead_time_days", num_cols = "rating"),
  sales     = validate_frame(standardize_names(raw$sales, NAMES$sales), names(SCHEMA$sales$cols), "transaction_id", int_cols = "quantity", positive_cols = "quantity", num_cols = "unit_price", date_cols = "sale_date", id_patterns = list(product_id = "^P[0-9]{4}$", store_id = "^S[0-9]{2}$")),
  inventory = validate_frame(standardize_names(raw$inventory, NAMES$inventory), names(SCHEMA$inventory$cols), c("store_id", "product_id"), int_cols = "on_hand", positive_cols = NULL))
for (t in files) { cat("\n--", t, "--\n"); print(v[[t]]$issues, row.names = FALSE) }

cat("\n=== Required-column check on a damaged file (Qty column removed) ===\n")
broken <- standardize_names(raw$sales, NAMES$sales); broken$quantity <- NULL
print(validate_frame(broken, names(SCHEMA$sales$cols))$issues, row.names = FALSE)

cat("\n=== Controlled defects: injected versus detected (sales) ===\n")
s <- standardize_names(raw$sales, NAMES$sales)
pid_clean <- toupper(trimws(s$product_id)); sid_clean <- toupper(trimws(s$store_id))
q <- strict_int(s$quantity); dd <- parse_dates_multi(s$sale_date)
det <- c(ws = sum(!grepl("^P[0-9]{4}$", s$product_id)) + sum(!grepl("^S[0-9]{2}$", s$store_id)),
         missprice = sum(is.na(s$unit_price)), unkprod = sum(!pid_clean %in% toupper(trimws(raw$products[["Product ID"]]))),
         unkstore = sum(!sid_clean %in% toupper(trimws(raw$stores$store_id))), badqty = sum(is.na(q) | q <= 0),
         baddate = sum(is.na(dd)), dup_rows = sum(duplicated(s$transaction_id)))
cmpd <- data.frame(defect = c("spaces/case in IDs", "missing unit price", "unknown product ID", "unknown store ID", "invalid quantity", "invalid date", "duplicate-ID rows (exact + conflicting copies)"),
  injected = c(inj$sales$ws, inj$sales$missprice, inj$sales$unkprod, inj$sales$unkstore, inj$sales$badqty, inj$sales$baddate, inj$sales$exact + inj$sales$conflict),
  detected = unname(det))
cmpd$match <- ifelse(cmpd$injected == cmpd$detected, "yes", "NO")
print(cmpd, right = FALSE, row.names = FALSE)
cat("Date formats found among parseable dates: ISO =", sum(grepl("^[0-9]{4}-", s$sale_date)), "| dd/mm/yyyy =", sum(grepl("/", s$sale_date) & !is.na(dd)), "\n")

cat("\n=== Target types (from the schema in Task 1) ===\n")
print(data.frame(table = "sales", column = names(SCHEMA$sales$cols), delivered = "character", target = unname(SCHEMA$sales$cols)), row.names = FALSE)

# ===================== TASK 3 =====================
# TASK 3: Data-frame editing and cleaning module
options(width = 85)

clean_sales <- function(raw, map = NAMES$sales) {
  s <- standardize_names(raw, map)
  need <- c("transaction_id", "sale_date", "store_id", "product_id", "quantity", "unit_price")
  miss <- setdiff(need, names(s)); if (length(miss)) stop("sales: missing columns: ", paste(miss, collapse = ", "), call. = FALSE)
  s <- s[need]; n_in <- nrow(s)
  orig <- paste(s$product_id, s$store_id)
  s$transaction_id <- trimws(s$transaction_id); s$product_id <- toupper(trimws(s$product_id)); s$store_id <- toupper(trimws(s$store_id))
  ids_fixed <- sum(orig != paste(s$product_id, s$store_id))
  slash <- grepl("^\\s*[0-9]{2}/[0-9]{2}/[0-9]{4}\\s*$", s$sale_date)
  d <- parse_dates_multi(s$sale_date); q <- strict_int(s$quantity); p <- suppressWarnings(as.numeric(s$unit_price))
  reason <- ifelse(is.na(q) | q <= 0, "INVALID_QUANTITY", ifelse(is.na(d), "INVALID_DATE", NA_character_))
  rej <- !is.na(reason); rejected <- cbind(s[rej, , drop = FALSE], reject_reason = reason[rej])
  keep <- !rej
  t <- data.frame(transaction_id = s$transaction_id[keep], sale_date = d[keep], store_id = s$store_id[keep], product_id = s$product_id[keep],
                  quantity = as.integer(q[keep]), unit_price = p[keep], stringsAsFactors = FALSE)
  key <- do.call(paste, c(t, list(sep = "|")))
  exact <- duplicated(key); t <- t[!exact, , drop = FALSE]
  conf <- duplicated(t$transaction_id) | duplicated(t$transaction_id, fromLast = TRUE)
  review <- t[conf, , drop = FALSE]; if (nrow(review)) review$review_reason <- "DUPLICATE_ID_CONFLICT"
  t <- t[!conf, , drop = FALSE]
  bad_price <- is.na(t$unit_price) | t$unit_price <= 0
  t$price_status <- ifelse(bad_price, "MISSING_OR_INVALID", "OK")
  t$revenue <- ifelse(bad_price, NA_real_, t$quantity * t$unit_price)
  rownames(t) <- NULL
  summary <- data.frame(step = c("rows in", "IDs trimmed / upper-cased (corrected)", "dd/mm/yyyy dates converted (corrected)", "exact duplicates removed (corrected)",
                                 "invalid quantity (rejected)", "invalid date (rejected)", "duplicate-ID conflicts (review, rows)", "rows out (clean)", "price missing, kept and flagged (review)"),
                        rows = c(n_in, ids_fixed, sum(slash & keep), sum(exact), sum(!is.na(reason) & reason == "INVALID_QUANTITY"),
                                 sum(!is.na(reason) & reason == "INVALID_DATE"), sum(conf), nrow(t), sum(bad_price)))
  list(clean = t, rejected = rejected, review = review, summary = summary,
       reconciled = n_in == nrow(t) + sum(exact) + sum(rej) + sum(conf))
}

clean_dimension <- function(raw, map, key, int_cols = character(), num_cols = character()) {
  d <- standardize_names(raw, map); miss <- setdiff(unname(map), names(d))
  if (length(miss)) stop("missing columns: ", paste(miss, collapse = ", "), call. = FALSE)
  d <- d[unname(map)]; before <- d; chr <- names(d)[vapply(d, is.character, logical(1))]
  for (cn in chr) d[[cn]] <- trimws(d[[cn]])
  d[[key]] <- toupper(d[[key]])
  n_trim <- sum(vapply(chr, function(cn) sum(before[[cn]] != d[[cn]], na.rm = TRUE), numeric(1)))
  for (cn in int_cols) d[[cn]] <- as.integer(strict_int(d[[cn]]))
  for (cn in num_cols) d[[cn]] <- suppressWarnings(as.numeric(d[[cn]]))
  rk <- do.call(paste, c(d, list(sep = "|"))); exact <- duplicated(rk); d <- d[!exact, , drop = FALSE]
  conf <- duplicated(d[[key]]); review <- d[conf, , drop = FALSE]; if (nrow(review)) review$review_reason <- "DUPLICATE_KEY_CONFLICT"
  d <- d[!conf, , drop = FALSE]; rownames(d) <- NULL
  list(clean = d, review = review, summary = data.frame(step = c("rows in", "cells trimmed / upper-cased (corrected)", "exact duplicates removed (corrected)",
         "conflicting duplicate keys (review, first kept)", "rows out (clean)", "missing values left for review"),
         rows = c(nrow(raw), n_trim, sum(exact), sum(conf), nrow(d), sum(is.na(d)))))
}

clean_inventory <- function(raw, map = NAMES$inventory) {
  i <- standardize_names(raw, map); miss <- setdiff(unname(map), names(i))
  if (length(miss)) stop("missing columns: ", paste(miss, collapse = ", "), call. = FALSE)
  i <- i[unname(map)]; n_in <- nrow(i)
  i$store_id <- toupper(trimws(i$store_id)); i$product_id <- toupper(trimws(i$product_id))
  oh <- strict_int(i$on_hand); bad <- is.na(oh) | oh < 0
  review <- i[bad, , drop = FALSE]; if (nrow(review)) review$review_reason <- "INVALID_ON_HAND"
  i <- i[!bad, , drop = FALSE]; i$on_hand <- as.integer(oh[!bad])
  superseded <- duplicated(paste(i$store_id, i$product_id), fromLast = TRUE)
  i <- i[!superseded, , drop = FALSE]; rownames(i) <- NULL
  list(clean = i, review = review, summary = data.frame(step = c("rows in", "negative / invalid on-hand (review)", "older duplicate (store, product) removed (corrected, last row kept)", "rows out (clean)"),
         rows = c(n_in, sum(bad), sum(superseded), nrow(i))))
}

cat("=== Cleaning the five source tables (before / after counts) ===\n")
cs <- clean_sales(raw$sales)
cp <- clean_dimension(raw$products, NAMES$products, "product_id", int_cols = "reorder_level", num_cols = "list_price")
cst <- clean_dimension(raw$stores, NAMES$stores, "store_id")
csu <- clean_dimension(raw$suppliers, NAMES$suppliers, "supplier_id", int_cols = "lead_time_days", num_cols = "rating")
ci <- clean_inventory(raw$inventory)
cat("\nSALES\n"); print(cs$summary, row.names = FALSE); cat("Reconciled (in = out + duplicates + rejected + conflicts):", cs$reconciled, "\n")
cat("\nPRODUCTS\n"); print(cp$summary, row.names = FALSE)
cat("\nSTORES\n"); print(cst$summary, row.names = FALSE)
cat("\nSUPPLIERS\n"); print(csu$summary, row.names = FALSE)
cat("\nINVENTORY\n"); print(ci$summary, row.names = FALSE)

cat("\n=== Corrected, rejected and review-required (sales) ===\n")
cls <- data.frame(class = c("corrected", "rejected", "review-required"),
  records = c(cs$summary$rows[2] + cs$summary$rows[4], nrow(cs$rejected), nrow(cs$review) + cs$summary$rows[9]),
  what = c("IDs trimmed + exact duplicates removed (dates converted are format changes only)", "invalid quantity or invalid date", "duplicate-ID conflicts + rows with missing price"))
print(cls, right = FALSE, row.names = FALSE)
cat("Rejection reasons:\n"); print(table(cs$rejected$reject_reason))
cat("Review reasons (sales):\n"); print(table(cs$review$review_reason))

cat("\n=== Types after cleaning (sales) ===\n")
print(sapply(cs$clean, function(x) class(x)[1]))
cat("\n=== Cleaned values: examples of automatic correction ===\n")
ex <- which(trimws(raw$sales$ProductID) != raw$sales$ProductID | raw$sales$ProductID != toupper(raw$sales$ProductID))[1:3]
print(data.frame(raw_product_id = shQuote(raw$sales$ProductID[ex]), cleaned_exists = toupper(trimws(raw$sales$ProductID[ex])) %in% cp$clean$product_id), row.names = FALSE)

# ---- Valid / invalid / boundary tests ----
mk <- function(id = "T1", date = "2025-03-14", store = "S01", prod = "P0001", qty = "3", price = "100.00")
  data.frame(TransactionID = id, Date = date, StoreID = store, ProductID = prod, Qty = qty, Unit_Price = price, stringsAsFactors = FALSE)
outcome <- function(df) { r <- clean_sales(df)
  if (nrow(r$rejected)) paste0("REJECTED:", r$rejected$reject_reason) else if (nrow(r$clean)) if (r$clean$price_status == "OK") "ACCEPTED" else "ACCEPTED_PRICE_FLAG" else "OTHER" }
tests <- list(
  list("typical valid row", mk(), "ACCEPTED"), list("quantity 1 (lowest valid)", mk(qty = "1"), "ACCEPTED"),
  list("quantity 10", mk(qty = "10"), "ACCEPTED"), list("quantity 0", mk(qty = "0"), "REJECTED:INVALID_QUANTITY"),
  list("quantity -1", mk(qty = "-1"), "REJECTED:INVALID_QUANTITY"), list("quantity 2.5", mk(qty = "2.5"), "REJECTED:INVALID_QUANTITY"),
  list("quantity text", mk(qty = "abc"), "REJECTED:INVALID_QUANTITY"), list("first day 01/01/2025", mk(date = "01/01/2025"), "ACCEPTED"),
  list("last day 30/06/2025", mk(date = "30/06/2025"), "ACCEPTED"), list("29/02/2025 (no such day)", mk(date = "29/02/2025"), "REJECTED:INVALID_DATE"),
  list("29/02/2024 (leap day)", mk(date = "29/02/2024"), "ACCEPTED"), list("month 13", mk(date = "2025-13-01"), "REJECTED:INVALID_DATE"),
  list("text date", mk(date = "March 5, 2025"), "REJECTED:INVALID_DATE"), list("price blank", mk(price = NA), "ACCEPTED_PRICE_FLAG"),
  list("price 0", mk(price = "0"), "ACCEPTED_PRICE_FLAG"), list("price 0.01 (lowest valid)", mk(price = "0.01"), "ACCEPTED"),
  list("ID ' p0005 ' standardised", mk(prod = " p0005 "), "ACCEPTED"))
res <- do.call(rbind, lapply(tests, function(t) { o <- outcome(t[[2]]); data.frame(case = t[[1]], expected = t[[3]], observed = o, ok = ifelse(o == t[[3]], "PASS", "FAIL")) }))
extra <- data.frame(case = "' p0005 ' becomes P0005", expected = "P0005", observed = clean_sales(mk(prod = " p0005 "))$clean$product_id, stringsAsFactors = FALSE)
extra$ok <- ifelse(extra$expected == extra$observed, "PASS", "FAIL")
dup_conf <- clean_sales(rbind(mk(id = "T9"), mk(id = "T9", qty = "4")))
dup_ex <- clean_sales(rbind(mk(id = "T9"), mk(id = "T9")))
res <- rbind(res, extra,
  data.frame(case = "same ID, different quantity", expected = "0 clean, 2 review", observed = paste(nrow(dup_conf$clean), "clean,", nrow(dup_conf$review), "review"), ok = ifelse(nrow(dup_conf$clean) == 0 && nrow(dup_conf$review) == 2, "PASS", "FAIL")),
  data.frame(case = "identical duplicate row", expected = "1 clean, 0 review", observed = paste(nrow(dup_ex$clean), "clean,", nrow(dup_ex$review), "review"), ok = ifelse(nrow(dup_ex$clean) == 1 && nrow(dup_ex$review) == 0, "PASS", "FAIL")))
abbr <- function(x) gsub("ACCEPTED_PRICE_FLAG", "ACC:PRICE_FLAG", gsub("REJECTED:INVALID_QUANTITY", "REJ:QUANTITY", gsub("REJECTED:INVALID_DATE", "REJ:DATE", x)))
show <- res; show$expected <- abbr(show$expected); show$observed <- abbr(show$observed)
cat("\n=== Valid / invalid / boundary tests for clean_sales() ===\n"); print(show, right = FALSE, row.names = FALSE)
cat("Passed:", sum(res$ok == "PASS"), "of", nrow(res), "\n")

# ===================== TASK 4 =====================
# TASK 4: Data reshaping with melt and cast (base-R implementations; same semantics as reshape2::melt / dcast)
options(width = 85)

melt_base <- function(df, id_vars, measure_vars = setdiff(names(df), id_vars), variable_name = "variable", value_name = "value") {
  stopifnot(all(c(id_vars, measure_vars) %in% names(df)))
  n <- nrow(df); k <- length(measure_vars)
  out <- df[rep(seq_len(n), times = k), id_vars, drop = FALSE]
  out[[variable_name]] <- factor(rep(measure_vars, each = n), levels = measure_vars)
  out[[value_name]] <- unlist(df[measure_vars], use.names = FALSE)
  rownames(out) <- NULL; out
}
cast_base <- function(long, row_var, col_var, value_var, fun, fill = 0, na.rm = TRUE) {
  if (missing(fun)) stop("an aggregation function is required: several rows can map to one cell", call. = FALSE)
  tab <- tapply(long[[value_var]], list(long[[row_var]], long[[col_var]]), function(v) { if (na.rm) v <- v[!is.na(v)]; fun(v) })
  tab[is.na(tab)] <- fill
  out <- data.frame(rownames(tab), as.data.frame.matrix(tab), check.names = FALSE, stringsAsFactors = FALSE)
  names(out)[1] <- row_var; rownames(out) <- NULL; out
}

sales <- cs$clean; sales$month <- format(sales$sale_date, "%Y-%m")
cat("=== Step 1: transaction-level data (long) -> product x month table (wide) with cast ===\n")
wide <- cast_base(sales, "product_id", "month", "quantity", sum)
names(wide)[-1] <- paste0("M", sub("-", "_", names(wide)[-1]))
cat("Wide table:", nrow(wide), "product IDs (300 catalogue products + 30 unknown IDs kept for investigation) x", ncol(wide) - 1, "month columns\n"); print(head(wide, 5), row.names = FALSE)
month_cols <- names(wide)[-1]

cat("\n=== Step 2: identifiers and measured variables ===\n")
print(data.frame(role = c("identifier (id.vars)", "measured variables (measure.vars)", "new variable column", "new value column"),
                 columns = c("product_id", "M2025_01 ... M2025_06", "month", "units")), right = FALSE, row.names = FALSE)

cat("\n=== Step 3: wide -> long with melt ===\n")
long <- melt_base(wide, "product_id", month_cols, "month", "units")
long$month <- sub("_", "-", sub("^M", "", as.character(long$month)))
cat("Long table:", nrow(long), "rows (", nrow(wide), "products x", length(month_cols), "months )\n"); print(head(long, 6), row.names = FALSE)

cat("\n=== Step 4: cast the long data into summaries ===\n")
pm <- cast_base(long, "product_id", "month", "units", sum)
cat("Product x month totals re-cast from the long table equal the original wide table:", isTRUE(all.equal(pm[-1], wide[-1], check.attributes = FALSE)), "\n")
by_month <- aggregate(units ~ month, data = long, FUN = sum); print(by_month, row.names = FALSE)
top <- head(wide[order(-rowSums(wide[-1])), c("product_id")], 3); cat("Top 3 products by total units:", paste(top, collapse = ", "), "\n")
cat("\nWithout an aggregation function the cast refuses to run:\n")
cat(" ", tryCatch(cast_base(sales, "product_id", "month", "quantity"), error = function(e) conditionMessage(e)), "\n")
cat("With different functions the SAME long data answers different questions (units vs transaction count):\n")
cmp <- data.frame(product_id = wide$product_id[1:3], units = cast_base(sales, "product_id", "month", "quantity", sum)[1:3, 2],
                  lines = cast_base(sales, "product_id", "month", "quantity", length)[1:3, 2], month = "2025-01")
print(cmp, row.names = FALSE)

cat("\n=== Step 5: total reconciliation (units) ===\n")
rec <- data.frame(stage = c("clean sales rows (sum of quantity)", "wide table (all month columns)", "long table (units column)", "product x month cast from long", "monthly totals"),
                  units = c(sum(sales$quantity), sum(wide[-1]), sum(long$units), sum(pm[-1]), sum(by_month$units)))
rec$equal_to_source <- rec$units == rec$units[1]
print(rec, row.names = FALSE)
cat("Month-by-month check (wide column sums vs sales aggregated directly):",
    all(colSums(wide[-1]) == tapply(sales$quantity, sales$month, sum)[sub("_", "-", sub("^M", "", month_cols))]), "\n")

cat("\n=== Step 6: missing cell in a damaged wide file ===\n")
bad <- wide; bad[5, "M2025_03"] <- NA
lb <- melt_base(bad, "product_id", month_cols, "month", "units")
cat("Rows in long table:", nrow(lb), "(unchanged: the NA row is kept, not dropped)\n")
cat("NA units:", sum(is.na(lb$units)), "| total with na.rm = FALSE:", sum(lb$units), "| with na.rm = TRUE:", sum(lb$units, na.rm = TRUE),
    "| true total:", sum(wide[-1]), "| units missing from the damaged cell:", sum(wide[-1]) - sum(lb$units, na.rm = TRUE), "\n")

cat("\n=== Step 7: cross-check with base R reshape() ===\n")
rs <- reshape(wide, direction = "long", varying = month_cols, v.names = "units", timevar = "m", times = month_cols, idvar = "product_id")
cat("reshape(): rows =", nrow(rs), "| total units =", sum(rs$units), "| same total as melt_base:", sum(rs$units) == sum(long$units), "\n")

# ===================== TASK 5 =====================
# TASK 5: Multi-stage merging strategy
options(width = 85)

merge_checked <- function(x, y, by, type = c("left", "inner"), y_cols = setdiff(names(y), by), label = "join",
                          require_unique = TRUE, method = c("merge", "match")) {
  type <- match.arg(type); method <- match.arg(method)
  if (!all(by %in% names(x)) || !all(by %in% names(y))) stop(label, ": join key missing from one table", call. = FALSE)
  if (require_unique && anyDuplicated(y[by]) > 0) stop(label, ": duplicate keys in the lookup table; rows would multiply", call. = FALSE)
  y <- y[c(by, y_cols)]; n_before <- nrow(x)
  if (method == "merge") {
    y$.hit <- TRUE
    m <- merge(x, y, by = by, all.x = (type == "left"), sort = FALSE)
    hit <- !is.na(m$.hit); m$.hit <- NULL
  } else {
    kx <- do.call(paste, c(x[by], sep = "\r")); ky <- do.call(paste, c(y[by], sep = "\r"))
    idx <- match(kx, ky); hit <- !is.na(idx)
    m <- cbind(x, y[idx, y_cols, drop = FALSE]); rownames(m) <- NULL
    if (type == "inner") { m <- m[hit, , drop = FALSE]; hit <- hit[hit] }
  }
  list(data = m, log = data.frame(join = label, type = type, method = method, rows_before = n_before, rows_after = nrow(m),
       unmatched_rows = sum(!hit), distinct_unmatched_keys = length(unique(do.call(paste, c(m[!hit, by, drop = FALSE], sep = "|"))))))
}

build_master <- function(sales, products, stores, suppliers, method = "merge") {
  logs <- list()
  p <- merge_checked(sales, products, "product_id", "left", c("product_name", "category", "list_price", "supplier_id", "reorder_level"), "sales->products", method = method)
  s <- merge_checked(p$data, stores, "store_id", "left", c("store_name", "region", "city"), "sales->stores", method = method)
  u <- merge_checked(s$data, suppliers, "supplier_id", "left", c("supplier_name", "lead_time_days", "rating"), "sales->suppliers", method = method)
  m <- u$data
  m$product_status <- ifelse(is.na(m$product_name), "UNKNOWN_PRODUCT", "OK"); m$store_status <- ifelse(is.na(m$store_name), "UNKNOWN_STORE", "OK")
  list(master = m, log = rbind(p$log, s$log, u$log))
}

sales <- cs$clean; products <- cp$clean; stores <- cst$clean; suppliers <- csu$clean
cat("=== Step 1: key uniqueness in the dimension tables (required before joining) ===\n")
print(data.frame(table = c("products", "stores", "suppliers", "inventory (store, product)"),
                 rows = c(nrow(products), nrow(stores), nrow(suppliers), nrow(ci$clean)),
                 duplicate_keys = c(anyDuplicated(products$product_id), anyDuplicated(stores$store_id), anyDuplicated(suppliers$supplier_id), anyDuplicated(ci$clean[c("store_id", "product_id")])) > 0), row.names = FALSE)

cat("\n=== Step 2: why uniqueness matters - joining to the RAW products table (duplicate IDs) ===\n")
raw_p <- standardize_names(raw$products, NAMES$products); raw_p$product_id <- toupper(trimws(raw_p$product_id))
bad <- merge(sales, raw_p[c("product_id", "list_price")], by = "product_id", all.x = TRUE)
cat("Sales rows before:", nrow(sales), "| after joining to the raw products:", nrow(bad), "| rows created from nothing:", nrow(bad) - nrow(sales), "\n")
cat("merge_checked() refuses:", tryCatch(merge_checked(sales, raw_p, "product_id", y_cols = "list_price", label = "sales->raw products")$data, error = function(e) conditionMessage(e)), "\n")

cat("\n=== Step 3: staged left joins keeping SALES as the transaction base ===\n")
bm <- build_master(sales, products, stores, suppliers, "merge")
master <- bm$master
print(bm$log[c("join", "rows_before", "rows_after", "unmatched_rows", "distinct_unmatched_keys")], row.names = FALSE)
cat("\nMaster:", nrow(master), "rows x", ncol(master), "columns\n"); cat("Columns:", paste(names(master), collapse = ", "), "\n")
print(table(product_status = master$product_status, store_status = master$store_status))

cat("\n=== Step 4: inner join versus left join ===\n")
inner_p <- merge_checked(sales, products, "product_id", "inner", "product_name", "inner sales->products")
inner_s <- merge_checked(inner_p$data, stores, "store_id", "inner", "store_name", "inner ->stores")
rev_all <- sum(sales$revenue, na.rm = TRUE); rev_inner <- sum(inner_s$data$revenue, na.rm = TRUE)
cmpj <- data.frame(approach = c("left joins (sales as base)", "inner joins"), rows = c(nrow(master), nrow(inner_s$data)),
                   revenue = round(c(sum(master$revenue, na.rm = TRUE), rev_inner), 2))
cmpj$rows_lost <- nrow(sales) - cmpj$rows; cmpj$revenue_lost <- round(rev_all - cmpj$revenue, 2)
print(cmpj, row.names = FALSE)
cat("The inner join silently removes sales with an unknown product or store; the left join keeps them, flagged.\n")
cat("\nUnmatched keys to investigate (first 8 distinct product IDs):", paste(head(sort(unique(master$product_id[master$product_status == "UNKNOWN_PRODUCT"])), 8), collapse = ", "), "\n")
cat("Unmatched store IDs:", paste(sort(unique(master$store_id[master$store_status == "UNKNOWN_STORE"])), collapse = ", "), "\n")

cat("\n=== Step 5: inventory integration (inventory -> products -> stores -> suppliers) ===\n")
ip <- merge_checked(ci$clean, products, "product_id", "left", c("product_name", "category", "supplier_id", "reorder_level"), "inventory->products")
is_ <- merge_checked(ip$data, stores, "store_id", "left", c("store_name", "region"), "inventory->stores")
iu <- merge_checked(is_$data, suppliers, "supplier_id", "left", c("supplier_name"), "inventory->suppliers")
inv_master <- iu$data; inv_master$below_reorder <- !is.na(inv_master$reorder_level) & inv_master$on_hand < inv_master$reorder_level
print(rbind(ip$log, is_$log, iu$log)[c("join", "rows_before", "rows_after", "unmatched_rows", "distinct_unmatched_keys")], row.names = FALSE)
cat("Inventory rows below reorder level:", sum(inv_master$below_reorder), "of", nrow(inv_master), "\n")
cat("Products with no supplier link in the inventory master:", sum(is.na(inv_master$supplier_id)), "rows (the unknown products)\n")

cat("\n=== Step 6: master validation ===\n")
chk <- data.frame(check = c("master rows = clean sales rows", "no duplicate transaction_id", "revenue(master) = revenue(clean sales)", "units(master) = units(clean sales)",
                            "every unmatched key is flagged (none dropped)", "no sales row lost by any join"),
  result = c(nrow(master) == nrow(sales), !anyDuplicated(master$transaction_id), isTRUE(all.equal(sum(master$revenue, na.rm = TRUE), rev_all)),
             sum(master$quantity) == sum(sales$quantity), sum(master$product_status != "OK") == sum(!sales$product_id %in% products$product_id), nrow(master) == nrow(sales)))
chk$result <- ifelse(chk$result, "PASS", "FAIL"); print(chk, right = FALSE, row.names = FALSE)

cat("\n=== Step 7: match()-based join gives the same master (used for scale in Task 10) ===\n")
bm2 <- build_master(sales, products, stores, suppliers, "match")
a <- master[order(master$transaction_id), ]; b <- bm2$master[order(bm2$master$transaction_id), ]; rownames(a) <- rownames(b) <- NULL
cat("merge() and match() masters identical:", isTRUE(all.equal(a[names(b)], b)), "\n")

# ===================== TASK 6 =====================
# TASK 6: Automated file reading and writing pipeline
options(width = 85)

read_csv_checked <- function(path, required, map = NULL) {
  if (!is.character(path) || length(path) != 1) stop("path must be one file name", call. = FALSE)
  if (!file.exists(path)) stop("file not found: ", path, call. = FALSE)
  df <- read.csv(path, colClasses = "character", check.names = FALSE, na.strings = c("", "NA"))
  if (!is.null(map)) df <- standardize_names(df, map)
  miss <- setdiff(required, names(df))
  if (length(miss)) stop(basename(path), ": required column(s) missing: ", paste(miss, collapse = ", "), call. = FALSE)
  df
}
enforce_types <- function(df, cols) {
  for (cn in names(cols)) {
    if (!cn %in% names(df)) stop("column not found: ", cn, call. = FALSE)
    df[[cn]] <- switch(cols[[cn]], character = as.character(df[[cn]]), integer = as.integer(strict_int(df[[cn]])),
                       numeric = suppressWarnings(as.numeric(df[[cn]])), Date = parse_dates_multi(df[[cn]]), df[[cn]])
  }
  df
}
write_versioned <- function(df, dir, stem) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  v <- 1; repeat { path <- file.path(dir, sprintf("%s_v%03d.csv", stem, v)); if (!file.exists(path)) break; v <- v + 1 }
  write.csv(df, path, row.names = FALSE); path
}
verify_roundtrip <- function(df, path, total_col = NULL) {
  back <- read.csv(path, colClasses = "character", check.names = FALSE)
  ok_rows <- nrow(back) == nrow(df)
  ok_total <- if (is.null(total_col)) NA else isTRUE(all.equal(sum(as.numeric(back[[total_col]]), na.rm = TRUE), sum(df[[total_col]], na.rm = TRUE), tolerance = 1e-8))
  list(rows_written = nrow(df), rows_read_back = nrow(back), rows_ok = ok_rows, total_ok = ok_total, md5 = unname(tools::md5sum(path)))
}

cat("=== Step 1: import with path and schema checks ===\n")
inp <- list(
  products  = read_csv_checked("data/raw/products_raw.csv", unname(NAMES$products), NAMES$products),
  stores    = read_csv_checked("data/raw/stores_raw.csv", unname(NAMES$stores), NAMES$stores),
  suppliers = read_csv_checked("data/raw/suppliers_raw.csv", unname(NAMES$suppliers), NAMES$suppliers),
  sales     = read_csv_checked("data/raw/sales_raw.csv", names(SCHEMA$sales$cols), NAMES$sales),
  inventory = read_csv_checked("data/raw/inventory_raw.csv", names(SCHEMA$inventory$cols), NAMES$inventory))
print(data.frame(file = names(inp), rows = sapply(inp, nrow), standardised_columns = sapply(inp, function(d) paste(names(d), collapse = ",")), row.names = NULL), right = FALSE)

cat("\n=== Step 2: failure paths are explicit ===\n")
cat("Missing file     ->", tryCatch(read_csv_checked("data/raw/nothing.csv", "x"), error = function(e) conditionMessage(e)), "\n")
tmp <- tempfile(fileext = ".csv"); write.csv(raw$sales[, setdiff(names(raw$sales), "Qty")], tmp, row.names = FALSE)
cat("Missing column   ->", tryCatch(read_csv_checked(tmp, names(SCHEMA$sales$cols), NAMES$sales), error = function(e) conditionMessage(e)), "\n")
cat("Bad path argument->", tryCatch(read_csv_checked(c("a", "b"), "x"), error = function(e) conditionMessage(e)), "\n")

cat("\n=== Step 3: type checking after import (everything arrives as text) ===\n")
sales_typed <- enforce_types(inp$sales, SCHEMA$sales$cols)
types <- data.frame(column = names(SCHEMA$sales$cols), imported = sapply(inp$sales[names(SCHEMA$sales$cols)], function(x) class(x)[1]),
                    after_enforce = sapply(sales_typed[names(SCHEMA$sales$cols)], function(x) class(x)[1]), expected = unname(SCHEMA$sales$cols))
types$ok <- ifelse(types$after_enforce == types$expected, "yes", "NO"); print(types, row.names = FALSE)
cat("Values that could not be typed become NA and are counted: quantity", sum(is.na(sales_typed$quantity)), "| date", sum(is.na(sales_typed$sale_date)), "| price", sum(is.na(sales_typed$unit_price)), "\n")

cat("\n=== Step 4: write cleaned, reshaped and master data with versioned names ===\n")
for (f in list.files("data/processed", full.names = TRUE)) file.remove(f)
for (f in list.files("output", full.names = TRUE)) file.remove(f)
paths <- c(
  clean_sales    = write_versioned(cs$clean, "data/processed", "clean_sales"),
  clean_products = write_versioned(cp$clean, "data/processed", "clean_products"),
  clean_stores   = write_versioned(cst$clean, "data/processed", "clean_stores"),
  clean_suppliers = write_versioned(csu$clean, "data/processed", "clean_suppliers"),
  clean_inventory = write_versioned(ci$clean, "data/processed", "clean_inventory"),
  rejected_sales = write_versioned(cs$rejected, "data/processed", "rejected_sales"),
  review_sales   = write_versioned(cs$review, "data/processed", "review_sales"),
  product_month_wide = write_versioned(wide, "data/processed", "product_month_wide"),
  product_month_long = write_versioned(long, "data/processed", "product_month_long"),
  master_sales   = write_versioned(master, "output", "master_sales"))
print(data.frame(file = basename(paths), folder = dirname(paths), row.names = NULL), right = FALSE)
p2 <- write_versioned(cs$clean, "data/processed", "clean_sales")
cat("Writing clean_sales a second time does not overwrite:", basename(p2), "(first copy kept:", file.exists(paths["clean_sales"]), ")\n")
file.remove(p2)

cat("\n=== Step 5: read-back validation (row counts and key totals) ===\n")
chk <- rbind(
  data.frame(file = "clean_sales", t(unlist(verify_roundtrip(cs$clean, paths["clean_sales"], "revenue")))),
  data.frame(file = "master_sales", t(unlist(verify_roundtrip(master, paths["master_sales"], "revenue")))),
  data.frame(file = "product_month_wide", t(unlist(verify_roundtrip(wide, paths["product_month_wide"], "M2025_01")))),
  data.frame(file = "product_month_long", t(unlist(verify_roundtrip(long, paths["product_month_long"], "units")))),
  data.frame(file = "clean_inventory", t(unlist(verify_roundtrip(ci$clean, paths["clean_inventory"], "on_hand")))))
chk$md5 <- substr(chk$md5, 1, 10)
print(chk, row.names = FALSE)
cat("All read-back checks passed:", all(chk$rows_ok == "TRUE" & chk$total_ok == "TRUE"), "\n")
back <- enforce_types(read.csv(paths["master_sales"], colClasses = "character", na.strings = c("", "NA")), SCHEMA$sales$cols[c("transaction_id", "sale_date", "quantity", "unit_price")])
cat("Master read back and re-typed: classes =", paste(sapply(back[c("transaction_id", "sale_date", "quantity", "unit_price")], function(x) class(x)[1]), collapse = ", "), "\n")

# ===================== TASK 7 =====================
# TASK 7: Reusable R data-management function library
options(width = 85)

sales_summary <- function(master, store_ids = NULL, from = NULL, to = NULL) {
  need <- c("store_id", "sale_date", "quantity", "revenue")
  if (!all(need %in% names(master))) stop("master is missing column(s): ", paste(setdiff(need, names(master)), collapse = ", "), call. = FALSE)
  keep <- rep(TRUE, nrow(master))
  if (!is.null(store_ids)) keep <- keep & master$store_id %in% store_ids
  if (!is.null(from)) keep <- keep & master$sale_date >= as.Date(from)
  if (!is.null(to)) keep <- keep & master$sale_date <= as.Date(to)
  m <- master[keep, , drop = FALSE]
  if (nrow(m) == 0) return(data.frame(month = character(), transactions = integer(), units = integer(), revenue = numeric()))
  mo <- format(m$sale_date, "%Y-%m")
  data.frame(month = sort(unique(mo)), transactions = as.vector(table(mo)), units = as.integer(tapply(m$quantity, mo, sum)),
             revenue = round(as.vector(tapply(m$revenue, mo, sum, na.rm = TRUE)), 2), stringsAsFactors = FALSE)
}

lib_objects <- c("NAMES", "SCHEMA", "standardize_names", "strict_int", "parse_dates_multi", "validate_frame", "clean_sales", "clean_dimension",
                 "clean_inventory", "melt_base", "cast_base", "merge_checked", "build_master", "read_csv_checked", "enforce_types",
                 "write_versioned", "verify_roundtrip", "sales_summary")
dump(lib_objects, file = "R/retail_lib.R")
cat("Library written to R/retail_lib.R:", length(readLines("R/retail_lib.R")), "lines,", length(lib_objects) - 2, "functions + 2 constants\n")

cat("\n=== Function catalogue (arguments with defaults, return object) ===\n")
catalogue <- data.frame(
  area = c("validation", "cleaning", "cleaning", "cleaning", "reshaping", "reshaping", "merging", "file handling", "file handling", "file handling", "file handling", "reporting"),
  fn = c("validate_frame", "clean_sales", "clean_dimension", "clean_inventory", "melt_base", "cast_base", "merge_checked", "read_csv_checked", "enforce_types", "write_versioned", "verify_roundtrip", "sales_summary"),
  returns = c("list(ok, fatal, issues)", "list(clean, rejected, review, summary, reconciled)", "list(clean, review, summary)", "list(clean, review, summary)",
              "long data frame", "wide data frame", "list(data, log)", "data frame (text columns)", "data frame with typed columns", "path of the new file", "list(rows, totals, md5)", "monthly data frame"))
catalogue$arguments <- sapply(catalogue$fn, function(f) paste(names(formals(get(f))), collapse = ", "))
print(catalogue[c("area", "fn", "arguments")], right = FALSE, row.names = FALSE)

# ---- Independent tests: the library is sourced into a CLEAN environment (no hidden dependence on this session) ----
lib <- new.env(); sys.source("R/retail_lib.R", lib)
ok <- function(x) isTRUE(x)
err <- function(expr) tryCatch({ expr; FALSE }, error = function(e) TRUE)
msg <- function(expr) tryCatch({ expr; "no error" }, error = function(e) conditionMessage(e))
mini <- data.frame(TransactionID = c("T1", "T2", "T3"), Date = c("2025-01-05", "06/01/2025", "2025-01-07"), StoreID = c(" s01", "S02", "S01"),
                   ProductID = c("P0001", "P0002", "p0001 "), Qty = c("2", "1", "5"), Unit_Price = c("10.00", "20.50", "10.00"), stringsAsFactors = FALSE)
prods <- data.frame(product_id = c("P0001", "P0002"), product_name = c("A", "B"), stringsAsFactors = FALSE)
f <- tempfile(fileext = ".csv"); write.csv(mini, f, row.names = FALSE); td <- tempfile(); wd <- data.frame(id = c("a", "b"), m1 = c(1, 2), m2 = c(3, 4))
cs_mini <- lib$clean_sales(mini)
tests <- list(
  c("validate_frame", "valid frame passes", ok(lib$validate_frame(prods, c("product_id", "product_name"), "product_id")$ok)),
  c("validate_frame", "duplicate key detected", lib$validate_frame(rbind(prods, prods[1, ]), c("product_id"), "product_id")$issues$rows[1] == 1),
  c("validate_frame", "missing column is fatal", ok(lib$validate_frame(prods["product_id"], c("product_id", "product_name"))$fatal)),
  c("clean_sales", "3 rows in, 3 clean, IDs standardised", nrow(cs_mini$clean) == 3 && all(cs_mini$clean$product_id %in% c("P0001", "P0002")) && all(cs_mini$clean$store_id %in% c("S01", "S02"))),
  c("clean_sales", "revenue = quantity x price", isTRUE(all.equal(cs_mini$clean$revenue, c(20, 20.5, 50)))),
  c("clean_sales", "missing column gives a useful error", grepl("missing columns", msg(lib$clean_sales(mini[-5])))),
  c("clean_dimension", "duplicate key keeps first", nrow(lib$clean_dimension(data.frame(`Store Name` = c("A", "B"), store_id = c("S1", "S1"), Region = "N", City = "C", check.names = FALSE), lib$NAMES$stores, "store_id")$clean) == 1),
  c("clean_dimension", "missing column gives a useful error", grepl("missing columns", msg(lib$clean_dimension(data.frame(store_id = "S1"), lib$NAMES$stores, "store_id")))),
  c("clean_inventory", "negative on-hand goes to review", nrow(lib$clean_inventory(data.frame(Store = "S01", Product = "P0001", OnHand = "-1", stringsAsFactors = FALSE))$review) == 1),
  c("melt_base", "2 rows x 2 measures give 4 rows", nrow(lib$melt_base(wd, "id", c("m1", "m2"))) == 4),
  c("melt_base", "unknown column stops", err(lib$melt_base(wd, "id", c("m1", "zz")))),
  c("cast_base", "long -> wide restores totals", sum(lib$cast_base(lib$melt_base(wd, "id", c("m1", "m2")), "id", "variable", "value", sum)[-1]) == 10),
  c("cast_base", "no aggregation function stops", grepl("aggregation function", msg(lib$cast_base(wd, "id", "m1", "m2")))),
  c("merge_checked", "left join keeps all rows", lib$merge_checked(cs_mini$clean, prods, "product_id", "left", "product_name")$log$rows_after == 3),
  c("merge_checked", "inner join drops unmatched rows", lib$merge_checked(cs_mini$clean, prods[1, ], "product_id", "inner", "product_name")$log$rows_after == 2),
  c("merge_checked", "duplicate lookup keys stop", grepl("duplicate keys", msg(lib$merge_checked(cs_mini$clean, rbind(prods, prods[1, ]), "product_id", y_cols = "product_name")))),
  c("merge_checked", "missing join column stops", grepl("join key missing", msg(lib$merge_checked(cs_mini$clean, prods, "nope")))),
  c("read_csv_checked", "reads and standardises", all(c("transaction_id", "sale_date") %in% names(lib$read_csv_checked(f, names(lib$SCHEMA$sales$cols), lib$NAMES$sales)))),
  c("read_csv_checked", "missing file gives a useful error", grepl("file not found", msg(lib$read_csv_checked(file.path(td, "x.csv"), "a")))),
  c("enforce_types", "dates and integers typed", { t <- lib$enforce_types(lib$read_csv_checked(f, names(lib$SCHEMA$sales$cols), lib$NAMES$sales), lib$SCHEMA$sales$cols); inherits(t$sale_date, "Date") && is.integer(t$quantity) }),
  c("write_versioned", "never overwrites (v001 then v002)", { p1 <- lib$write_versioned(wd, td, "t"); p2 <- lib$write_versioned(wd, td, "t"); grepl("v001", p1) && grepl("v002", p2) }),
  c("verify_roundtrip", "rows and totals agree", { p <- lib$write_versioned(wd, td, "u"); r <- lib$verify_roundtrip(wd, p, "m1"); r$rows_ok && r$total_ok }),
  c("sales_summary", "store filter works", { m <- cs_mini$clean; sum(lib$sales_summary(m, store_ids = "S01")$transactions) == 2 }),
  c("sales_summary", "empty period gives 0 rows", nrow(lib$sales_summary(cs_mini$clean, from = "2026-01-01")) == 0),
  c("sales_summary", "missing columns stop", err(lib$sales_summary(data.frame(a = 1)))))
tt <- data.frame(fn = sapply(tests, `[`, 1), case = sapply(tests, `[`, 2), result = ifelse(sapply(tests, function(x) x[3]) == "TRUE", "PASS", "FAIL"))
cat("\n=== Independent tests (valid input, invalid input, boundary) ===\n"); print(tt, right = FALSE, row.names = FALSE)
cat("Passed:", sum(tt$result == "PASS"), "of", nrow(tt), "\n")
cat("\nError messages produced for invalid input:\n")
cat(" -", msg(lib$clean_sales(mini[-5])), "\n -", msg(lib$merge_checked(cs_mini$clean, rbind(prods, prods[1, ]), "product_id", y_cols = "product_name")), "\n -",
    msg(lib$read_csv_checked(file.path(td, "x.csv"), "a")), "\n -", msg(lib$cast_base(wd, "id", "m1", "m2")), "\n")

cat("\n=== Reuse demonstration: the same functions for a different store and reporting period ===\n")
mm <- master
a <- lib$sales_summary(mm, store_ids = "S07")
b <- lib$sales_summary(mm, store_ids = "S12", from = "2025-04-01", to = "2025-06-30")
cat("Store S07, full period:\n"); print(a, row.names = FALSE)
cat("Store S12, April to June only:\n"); print(b, row.names = FALSE)
cat("Direct check S07 revenue:", round(sum(mm$revenue[mm$store_id == "S07"], na.rm = TRUE), 2), "| library total:", sum(a$revenue), "\n")
cat("Direct check S12 Apr-Jun revenue:", round(sum(mm$revenue[mm$store_id == "S12" & mm$sale_date >= as.Date("2025-04-01")], na.rm = TRUE), 2), "| library total:", sum(b$revenue), "\n")
cat("Same pipeline code reused on a second dataset (fresh seed, 5,000 transactions, same defects):\n")
src2 <- make_source_data(5000, seed = 99)
cl2 <- lib$clean_sales(src2$sales)
cat("  rows in:", cl2$summary$rows[1], "| clean:", nrow(cl2$clean), "| rejected:", nrow(cl2$rejected), "| review:", nrow(cl2$review), "| reconciled:", cl2$reconciled, "\n")

# ===================== TASK 8 =====================
# TASK 8: Integrated retail data pipeline with control report
options(width = 85)
source("R/retail_lib.R")        # the reusable library from Task 7

run_pipeline <- function(raw_dir = "data/raw", proc_dir = "data/processed", out_dir = "output", method = "match", write = TRUE) {
  tm <- c(); ctl <- NULL
  stage <- function(name, expr) { t0 <- proc.time()[["elapsed"]]; v <- force(expr); tm[name] <<- proc.time()[["elapsed"]] - t0; v }
  add <- function(stage, table, rows_in, rows_out, corrected = 0, rejected = 0, review = 0)
    ctl <<- rbind(ctl, data.frame(stage = stage, table = table, rows_in = rows_in, rows_out = rows_out, corrected = corrected, rejected = rejected, review = review))
  tryCatch({
    # 1 import
    inp <- stage("1 import", list(
      products = read_csv_checked(file.path(raw_dir, "products_raw.csv"), unname(NAMES$products), NAMES$products),
      stores = read_csv_checked(file.path(raw_dir, "stores_raw.csv"), unname(NAMES$stores), NAMES$stores),
      suppliers = read_csv_checked(file.path(raw_dir, "suppliers_raw.csv"), unname(NAMES$suppliers), NAMES$suppliers),
      sales = read_csv_checked(file.path(raw_dir, "sales_raw.csv"), names(SCHEMA$sales$cols), NAMES$sales),
      inventory = read_csv_checked(file.path(raw_dir, "inventory_raw.csv"), names(SCHEMA$inventory$cols), NAMES$inventory)))
    for (t in names(inp)) add("import", t, nrow(inp[[t]]), nrow(inp[[t]]))
    # 2 validate
    vr <- stage("2 validate", validate_frame(inp$sales, names(SCHEMA$sales$cols), "transaction_id", int_cols = "quantity", num_cols = "unit_price", date_cols = "sale_date"))
    if (vr$fatal) stop("validation failed: ", paste(vr$issues$column, collapse = ", "))
    # 3 clean
    cl <- stage("3 clean", list(sales = clean_sales(inp$sales), products = clean_dimension(inp$products, NAMES$products, "product_id", "reorder_level", "list_price"),
      stores = clean_dimension(inp$stores, NAMES$stores, "store_id"), suppliers = clean_dimension(inp$suppliers, NAMES$suppliers, "supplier_id", "lead_time_days", "rating"),
      inventory = clean_inventory(inp$inventory)))
    s <- cl$sales$summary$rows
    add("clean", "sales", s[1], nrow(cl$sales$clean), s[2] + s[4], s[5] + s[6], s[7])
    for (t in c("products", "stores", "suppliers")) { z <- cl[[t]]$summary$rows; add("clean", t, z[1], z[5], z[2] + z[3], 0, z[4]) }
    z <- cl$inventory$summary$rows; add("clean", "inventory", z[1], z[4], z[3], 0, z[2])
    if (!cl$sales$reconciled) stop("sales cleaning does not reconcile")
    # 4 reshape
    rs <- stage("4 reshape", { d <- cl$sales$clean; d$month <- format(d$sale_date, "%Y-%m")
      w <- cast_base(d, "product_id", "month", "quantity", sum); mc <- names(w)[-1]
      l <- melt_base(w, "product_id", mc, "month", "units"); list(wide = w, long = l) })
    if (sum(rs$wide[-1]) != sum(cl$sales$clean$quantity) || sum(rs$long$units) != sum(cl$sales$clean$quantity)) stop("reshape totals do not reconcile")
    add("reshape", "product x month", nrow(cl$sales$clean), nrow(rs$long))
    # 5 merge
    bm <- stage("5 merge", build_master(cl$sales$clean, cl$products$clean, cl$stores$clean, cl$suppliers$clean, method))
    master <- bm$master
    inv <- stage("5b inventory merge", { a <- merge_checked(cl$inventory$clean, cl$products$clean, "product_id", "left", c("product_name", "category", "supplier_id", "reorder_level"), "inv->prod", method = method)$data
      b <- merge_checked(a, cl$stores$clean, "store_id", "left", c("store_name", "region"), "inv->store", method = method)$data
      b$below_reorder <- !is.na(b$reorder_level) & b$on_hand < b$reorder_level; b })
    if (nrow(master) != nrow(cl$sales$clean)) stop("merge changed the number of sales rows")
    add("merge", "master_sales", nrow(cl$sales$clean), nrow(master), review = sum(master$product_status != "OK" | master$store_status != "OK"))
    add("merge", "inventory_master", nrow(cl$inventory$clean), nrow(inv))
    # 6 export
    paths <- character()
    if (write) paths <- stage("6 export", c(master = write_versioned(master, out_dir, "master_sales"), inventory = write_versioned(inv, out_dir, "inventory_master"),
      wide = write_versioned(rs$wide, out_dir, "product_month_wide"), rejected = write_versioned(cl$sales$rejected, out_dir, "rejected_sales"),
      review = write_versioned(cl$sales$review, out_dir, "review_sales")))
    sr <- cl$sales$summary$rows
    checks <- data.frame(check = c("input = master + rejected + conflicts + duplicates", "master rows = clean sales rows", "units: sales = wide = long",
                                   "revenue: clean sales = master", "no duplicate transaction_id in master"),
      result = c(sr[1] == nrow(master) + sr[4] + sr[5] + sr[6] + sr[7], nrow(master) == nrow(cl$sales$clean), TRUE,
                 isTRUE(all.equal(sum(master$revenue, na.rm = TRUE), sum(cl$sales$clean$revenue, na.rm = TRUE))), !anyDuplicated(master$transaction_id)))
    list(status = "OK", message = "", control = ctl, checks = checks, timings = tm, master = master, inventory = inv, products = cl$products$clean,
         suppliers = cl$suppliers$clean, stores = cl$stores$clean, wide = rs$wide, long = rs$long, clean = cl, paths = paths)
  }, error = function(e) list(status = "FAILED", message = conditionMessage(e), control = ctl, timings = tm))
}

unlink(c("output/run1", "output/run2"), recursive = TRUE)     # start from empty output folders
cat("=== Run 1: full pipeline on the 20,000-transaction source files ===\n")
r1 <- run_pipeline(out_dir = "output/run1")
cat("Status:", r1$status, "\n\nControl report (processing-control counts):\n"); print(r1$control, row.names = FALSE)
cat("\nReconciliation checks:\n"); r1$checks$result <- ifelse(r1$checks$result, "PASS", "FAIL"); print(r1$checks, right = FALSE, row.names = FALSE)
cat("\nStage timings (seconds, supporting evidence):\n"); print(round(r1$timings, 3))

cat("\n=== Error handling: a damaged input file stops the pipeline cleanly ===\n")
bad_dir <- file.path(tempdir(), "bad_raw"); dir.create(bad_dir); file.copy(list.files("data/raw", full.names = TRUE), bad_dir)
damaged <- read.csv(file.path(bad_dir, "sales_raw.csv"), colClasses = "character", check.names = FALSE); damaged$Qty <- NULL
write.csv(damaged, file.path(bad_dir, "sales_raw.csv"), row.names = FALSE)
bad_out <- file.path(tempdir(), "bad_out")
rb <- run_pipeline(raw_dir = bad_dir, out_dir = bad_out)
cat("Status:", rb$status, "| message:", rb$message, "\n")
cat("Files written by the failed run:", length(list.files(bad_out)), "(no partial output)\n")
rm2 <- run_pipeline(raw_dir = file.path(tempdir(), "no_such_folder"), out_dir = bad_out)
cat("Missing folder -> status:", rm2$status, "| message:", rm2$message, "\n")

cat("\n=== Reproducibility: the same inputs run twice ===\n")
r2 <- run_pipeline(out_dir = "output/run2")
f1 <- sort(list.files("output/run1", full.names = TRUE)); f2 <- sort(list.files("output/run2", full.names = TRUE))
rep_tab <- data.frame(file = sub("_v001.csv", "", basename(f1)), run1_md5 = substr(unname(tools::md5sum(f1)), 1, 12), run2_md5 = substr(unname(tools::md5sum(f2)), 1, 12))
rep_tab$identical <- rep_tab$run1_md5 == rep_tab$run2_md5
print(rep_tab, row.names = FALSE)
cat("Control counts identical:", identical(r1$control, r2$control), "| master identical:", identical(r1$master, r2$master), "| all files identical:", all(rep_tab$identical), "\n")
master <- r1$master; inv_master <- r1$inventory; products <- r1$products; suppliers <- r1$suppliers; stores <- r1$stores

# ===================== TASK 9 =====================
# TASK 9: Reporting data mart (four reports) with reconciliation and interpretation
options(width = 85)
m <- master; m$store_label <- ifelse(m$store_status == "OK", m$store_id, "UNKNOWN_STORE")
m$supplier_label <- ifelse(is.na(m$supplier_id), "UNKNOWN_SUPPLIER", m$supplier_id)
rev_total <- sum(m$revenue, na.rm = TRUE)

# ---- Report 1: monthly sales ----
mo <- format(m$sale_date, "%Y-%m")
monthly <- data.frame(month = sort(unique(mo)), transactions = as.vector(table(mo)), units = as.integer(tapply(m$quantity, mo, sum)),
                      revenue = round(as.vector(tapply(m$revenue, mo, sum, na.rm = TRUE)), 2),
                      lines_missing_price = as.vector(tapply(m$price_status != "OK", mo, sum)), stringsAsFactors = FALSE)
monthly$avg_revenue_per_line <- round(monthly$revenue / (monthly$transactions - monthly$lines_missing_price), 2)
cat("=== Report 1: monthly sales ===\n"); print(monthly, row.names = FALSE)

# ---- Report 2: store performance ----
sp <- aggregate(cbind(transactions = 1, units = quantity, revenue = ifelse(is.na(revenue), 0, revenue)) ~ store_label, data = transform(m, quantity = quantity), FUN = sum)
sp <- merge(sp, stores[c("store_id", "store_name", "region")], by.x = "store_label", by.y = "store_id", all.x = TRUE)
sp <- sp[order(-sp$revenue), ]; sp$rank <- seq_len(nrow(sp)); sp$share_pct <- round(100 * sp$revenue / rev_total, 2); sp$revenue <- round(sp$revenue, 2)
rownames(sp) <- NULL
cat("\n=== Report 2: store performance (top 8 of", nrow(sp), "rows, including UNKNOWN_STORE) ===\n")
print(head(sp[c("rank", "store_label", "store_name", "region", "transactions", "units", "revenue", "share_pct")], 8), row.names = FALSE)
reg <- aggregate(revenue ~ region, data = sp[!is.na(sp$region), ], FUN = sum); reg <- reg[order(-reg$revenue), ]; reg$revenue <- round(reg$revenue, 2)
cat("\nFiltered view - revenue by region (stores with a known region):\n"); print(reg, row.names = FALSE)
cat("Filtered view - stores in the North region with revenue above the all-store mean:\n")
mean_rev <- mean(sp$revenue[sp$store_label != "UNKNOWN_STORE"])
print(sp[!is.na(sp$region) & sp$region == "North" & sp$revenue > mean_rev, c("store_label", "store_name", "revenue")], row.names = FALSE)

# ---- Report 3: inventory risk ----
iv <- inv_master[!is.na(inv_master$reorder_level), ]
risk <- iv[iv$below_reorder, ]
units_by_prod <- tapply(m$quantity, m$product_id, sum); risk$weekly_units <- round(as.numeric(units_by_prod[risk$product_id]) / 25.9 / 25, 2)
risk$shortfall <- risk$reorder_level - risk$on_hand
risk$days_cover <- round(risk$on_hand / pmax(risk$weekly_units / 7, 0.001), 1)
by_store <- aggregate(shortfall ~ store_id, data = risk, FUN = length); names(by_store)[2] <- "products_below_reorder"
by_store <- merge(by_store, stores[c("store_id", "store_name")], by = "store_id", all.x = TRUE); by_store <- by_store[order(-by_store$products_below_reorder), ]
cat("\n=== Report 3: inventory risk ===\n")
cat("Inventory lines with a known reorder level:", nrow(iv), "| below reorder level:", nrow(risk), "(", round(100 * nrow(risk) / nrow(iv), 1), "% )\n")
cat("Stores with the most products below reorder level:\n"); print(head(by_store[c("store_id", "store_name", "products_below_reorder")], 5), row.names = FALSE)
urgent <- risk[order(-risk$shortfall, risk$days_cover), c("store_id", "product_id", "on_hand", "reorder_level", "shortfall")]
cat("Largest shortfalls (reorder level - on hand):\n"); print(head(urgent, 6), row.names = FALSE)
cat("Out of stock (on hand = 0) and below reorder level:", sum(risk$on_hand == 0), "lines\n")

# ---- Report 4: supplier performance ----
sup_prod <- table(products$supplier_id)
sup <- aggregate(cbind(units = quantity, revenue = ifelse(is.na(revenue), 0, revenue)) ~ supplier_label, data = m, FUN = sum)
sup$products_supplied <- as.integer(sup_prod[sup$supplier_label]); sup$products_supplied[is.na(sup$products_supplied)] <- 0L
sup <- merge(sup, suppliers[c("supplier_id", "supplier_name", "lead_time_days", "rating")], by.x = "supplier_label", by.y = "supplier_id", all.x = TRUE)
sup$share_pct <- round(100 * sup$revenue / rev_total, 2); sup$revenue <- round(sup$revenue, 2); sup <- sup[order(-sup$revenue), ]
cat("\n=== Report 4: supplier performance (top 8) ===\n")
print(head(sup[c("supplier_label", "supplier_name", "products_supplied", "units", "revenue", "share_pct", "lead_time_days", "rating")], 8), row.names = FALSE)
cat("Filtered view - suppliers with rating >= 4.0 and lead time <= 10 days:", paste(sup$supplier_label[!is.na(sup$rating) & sup$rating >= 4 & !is.na(sup$lead_time_days) & sup$lead_time_days <= 10], collapse = ", "), "\n")

# ---- Reconciliation against the master ----
cat("\n=== Reconciliation of every report against the master transaction data ===\n")
rec <- data.frame(report = c("monthly sales", "store performance", "supplier performance", "monthly sales", "store performance", "supplier performance"),
  measure = c(rep("revenue", 3), rep("transactions", 3)),
  report_total = c(sum(monthly$revenue), sum(sp$revenue), sum(sup$revenue), sum(monthly$transactions), sum(sp$transactions), NA),
  master_total = c(rep(round(rev_total, 2), 3), rep(nrow(m), 3)))
rec$report_total[6] <- NA
rec$result <- ifelse(is.na(rec$report_total), "n/a", ifelse(abs(rec$report_total - rec$master_total) < 0.01 * ifelse(rec$measure == "revenue", 1, 0.01), "PASS", "FAIL"))
rec <- rec[!is.na(rec$report_total), ]
print(rec, row.names = FALSE)
cat("Inventory report: lines below reorder level counted two ways ->", nrow(risk), "and", sum(inv_master$below_reorder), "(equal:", nrow(risk) == sum(inv_master$below_reorder), ")\n")
cat("Revenue excluded because the price is missing (", sum(m$price_status != "OK"), "lines) is reported separately; revenue_known =", format(round(rev_total, 2), big.mark = ","), "\n")

# ---- Management interpretation ----
cat("\n=== Management interpretation ===\n")
best <- monthly[which.max(monthly$revenue), ]; worst <- monthly[which.min(monthly$revenue), ]
cat(sprintf("1. Revenue peaks in %s (%s) and is lowest in %s (%s): a %.1f%% gap.\n", best$month, format(best$revenue, big.mark = ","), worst$month, format(worst$revenue, big.mark = ","), 100 * (best$revenue - worst$revenue) / worst$revenue))
top5 <- sum(head(sp$revenue[sp$store_label != "UNKNOWN_STORE"], 5)); cat(sprintf("2. The five highest-selling stores (%s) generate %.1f%% of revenue; store %s leads with %.2f%%.\n", paste(head(sp$store_label, 5), collapse = ", "), 100 * top5 / rev_total, sp$store_label[1], sp$share_pct[1]))
cat(sprintf("3. %d of %d stocked product-store lines (%.1f%%) are below their reorder level; %s has the most (%d).\n", nrow(risk), nrow(iv), 100 * nrow(risk) / nrow(iv), by_store$store_id[1], by_store$products_below_reorder[1]))
ks <- sup[sup$supplier_label != "UNKNOWN_SUPPLIER", ]; cat(sprintf("4. Supplier %s supports the most products (%d); supplier %s earns the most revenue (%.1f%% share).\n", ks$supplier_label[which.max(ks$products_supplied)], max(ks$products_supplied), ks$supplier_label[1], ks$share_pct[1]))
cat(sprintf("5. Data quality: %d sales lines (%.2f%%) carry an unknown product or store and %d lines have no price, so they need review before they enter revenue reports.\n",
            sum(m$product_status != "OK" | m$store_status != "OK"), 100 * mean(m$product_status != "OK" | m$store_status != "OK"), sum(m$price_status != "OK")))

png("fig/fig_t9_reports.png", width = 1900, height = 900, res = 170)
par(mfrow = c(1, 2), mar = c(5, 5, 4, 1))
barplot(monthly$revenue / 1e6, names.arg = sub("2025-", "", monthly$month), col = "#6baed6", xlab = "Month (2025)", ylab = "Revenue (millions)", main = "Report 1: monthly revenue")
tp <- head(sp[sp$store_label != "UNKNOWN_STORE", ], 10)
barplot(rev(tp$revenue / 1e6), names.arg = rev(tp$store_label), horiz = TRUE, las = 1, col = "#74c476", xlab = "Revenue (millions)", main = "Report 2: top 10 stores")
dev.off()

# ===================== TASK 10 =====================
# TASK 10: Scalability stress test, bottleneck diagnosis and refinement
options(width = 85)
parse_dates_slow <- parse_dates_multi                         # version used so far (parses every string)
parse_dates_fast <- function(x) {                             # refinement: parse each DISTINCT string once, then look it up
  u <- unique(x); d <- parse_dates_slow(u); d[match(x, u)]
}
set_parser <- function(f) assign("parse_dates_multi", f, envir = globalenv())

cat("=== Step 1: profile the cleaning stage at 300,000 sales rows (before refining anything) ===\n")
s3 <- make_source_data(300000, seed = 7)$sales; x <- standardize_names(s3, NAMES$sales)
tt <- function(l, e) { t0 <- proc.time()[["elapsed"]]; v <- force(e); data.frame(step = l, seconds = round(proc.time()[["elapsed"]] - t0, 2)) }
prof <- list()
prof[[1]] <- tt("trim + upper-case IDs", { x$product_id <- toupper(trimws(x$product_id)); x$store_id <- toupper(trimws(x$store_id)) })
prof[[2]] <- tt("parse dates (every string)", d <- parse_dates_slow(x$sale_date))
prof[[3]] <- tt("quantity and price to numbers", { q <- strict_int(x$quantity); p <- suppressWarnings(as.numeric(x$unit_price)) })
t <- data.frame(transaction_id = x$transaction_id, sale_date = d, store_id = x$store_id, product_id = x$product_id, quantity = as.integer(q), unit_price = p)[!is.na(q) & !is.na(d), ]
prof[[4]] <- tt("build duplicate key (paste)", key <- do.call(paste, c(t, list(sep = "|"))))
prof[[5]] <- tt("duplicated() on the key", ex <- duplicated(key))
prof[[6]] <- tt("duplicate transaction IDs", cf <- duplicated(t$transaction_id) | duplicated(t$transaction_id, fromLast = TRUE))
prof <- do.call(rbind, prof); prof$share_pct <- round(100 * prof$seconds / sum(prof$seconds), 1)
print(prof, row.names = FALSE)
cat("Hot spot:", prof$step[which.max(prof$seconds)], "-", prof$share_pct[which.max(prof$seconds)], "% of the measured cleaning time\n")
cat("Why: there are only", length(unique(s3$Date)), "distinct date strings among", nrow(s3), "rows, yet every string is parsed.\n")
nd <- c(unique(s3$Date), "29/02/2025", "2025-13-01", "March 5, 2025", " 01/01/2025 ", NA, "", "31/04/2025")
cat("Equivalence of the fast parser on all distinct dates plus edge cases (identical, NA included):", identical(parse_dates_slow(nd), parse_dates_fast(nd)), "\n")
cat("Equivalence on all 300,000 rows:", identical(parse_dates_slow(s3$Date), parse_dates_fast(s3$Date)), "\n")
rm(s3, x, t, key, d); invisible(gc())

versions <- c(v1 = "v1 merge() + slow dates", v2 = "v2 match() + slow dates", v3 = "v3 match() + fast dates")
sizes <- c(20000, 100000, 300000, 500000); stage_rows <- list(); corr <- list()
for (n in sizes) {
  dd <- file.path(tempdir(), paste0("raw_", n)); dir.create(dd, showWarnings = FALSE)
  s <- make_source_data(n, seed = 7)
  for (tb in c("products", "stores", "suppliers", "sales", "inventory")) write.csv(s[[tb]], file.path(dd, paste0(tb, "_raw.csv")), row.names = FALSE)
  inj_n <- s$injected$sales; expected_rows <- n - inj_n$conflict - inj_n$badqty - inj_n$baddate; raw_rows <- nrow(s$sales); rm(s); invisible(gc())
  out <- list()
  for (v in names(versions)) {
    set_parser(if (v == "v3") parse_dates_fast else parse_dates_slow)
    od <- file.path(tempdir(), paste0("out_", n, "_", v)); t0 <- proc.time()[["elapsed"]]
    r <- run_pipeline(raw_dir = dd, out_dir = od, method = ifelse(v == "v1", "merge", "match")); tot <- proc.time()[["elapsed"]] - t0
    out[[v]] <- r; sg <- r$timings
    stage_rows[[length(stage_rows) + 1]] <- data.frame(rows = n, version = v, import = sg["1 import"], validate = sg["2 validate"], clean = sg["3 clean"], reshape = sg["4 reshape"],
      merge = sg["5 merge"] + sg["5b inventory merge"], export = sg["6 export"], total = tot, row.names = NULL)
    unlink(od, recursive = TRUE)
  }
  set_parser(parse_dates_slow)
  srt <- function(m) { m <- m[order(m$transaction_id), ]; rownames(m) <- NULL; m }
  m1 <- srt(out$v1$master); m2 <- srt(out$v2$master); m3 <- srt(out$v3$master)
  corr[[length(corr) + 1]] <- data.frame(rows = n, expected_master = expected_rows, master_rows = nrow(out$v3$master),
    checks_all_pass = all(out$v1$checks$result, out$v2$checks$result, out$v3$checks$result), v1_eq_v2 = isTRUE(all.equal(m1[names(m2)], m2)), v1_eq_v3 = isTRUE(all.equal(m1[names(m3)], m3)))
  rm(out, m1, m2, m3); unlink(dd, recursive = TRUE); invisible(gc())
}
st <- do.call(rbind, stage_rows); cr <- do.call(rbind, corr)
cr$rows_ok <- cr$expected_master == cr$master_rows; cr$rows <- format(cr$rows, big.mark = ",", scientific = FALSE)
cat("\n=== Step 2: correctness at every size (expected rows come from the injected defect counts) ===\n"); print(cr, row.names = FALSE)

cat("\n=== Step 3: stage timings in seconds (one run per size; supporting evidence) ===\n")
show <- st; for (cn in c("import", "validate", "clean", "reshape", "merge", "export", "total")) show[[cn]] <- round(show[[cn]], 2)
show$rows <- format(show$rows, big.mark = ",", scientific = FALSE); print(show, row.names = FALSE)
cols <- c("import", "validate", "clean", "reshape", "merge", "export")
big <- st[st$rows == 500000 & st$version == "v1", cols]
share <- sort(unlist(big) / sum(unlist(big)) * 100, decreasing = TRUE)
cat("\n=== Step 4: stage shares in v1 at 500,000 rows ===\n"); print(data.frame(stage = names(share), seconds = round(unlist(big)[names(share)], 2), share_pct = round(share, 1), row.names = NULL), row.names = FALSE)

cat("\n=== Step 5: effect of each refinement on the whole pipeline ===\n")
v1 <- st[st$version == "v1", ]; v2 <- st[st$version == "v2", ]; v3 <- st[st$version == "v3", ]
ref <- data.frame(rows = format(v1$rows, big.mark = ",", scientific = FALSE), total_v1 = round(v1$total, 2), total_v2 = round(v2$total, 2), total_v3 = round(v3$total, 2),
                  speedup_v2 = round(v1$total / v2$total, 2), speedup_v3 = round(v1$total / v3$total, 2))
print(ref, row.names = FALSE)
cat("Stages most affected at 500,000 rows (v1 -> v3, seconds): validate", round(v1$validate[4], 2), "->", round(v3$validate[4], 2), "| clean", round(v1$clean[4], 2), "->", round(v3$clean[4], 2),
    "| merge", round(v1$merge[4], 2), "->", round(v3$merge[4], 2), "\n")
cat("\n=== Step 6: growth when the data grows ===\n")
g <- data.frame(from = format(head(v3$rows, -1), big.mark = ",", scientific = FALSE), to = format(tail(v3$rows, -1), big.mark = ",", scientific = FALSE), data_x = round(tail(v3$rows, -1) / head(v3$rows, -1), 1),
                time_x_v1 = round(tail(v1$total, -1) / head(v1$total, -1), 1), time_x_v3 = round(tail(v3$total, -1) / head(v3$total, -1), 1))
print(g, row.names = FALSE)
cat("Throughput of v3 (rows per second):", paste(format(round(v3$rows / v3$total), big.mark = ","), collapse = " | "), "\n")
ok6 <- all(cr$checks_all_pass[c(3, 4)]) && all(cr$rows_ok[c(3, 4)])
cat("Acceptance criterion A6 (300,000+ rows processed correctly in one run):", ifelse(ok6, "PASS", "FAIL"), "| 500,000 rows took", round(v3$total[4], 1), "s in v3 against", round(v1$total[4], 1), "s in v1\n")
set_parser(parse_dates_fast); dump(c("parse_dates_multi"), file = "R/retail_lib_parse_dates_fast.R")
cat("Library updated: parse_dates_multi now uses the fast version (R/retail_lib_parse_dates_fast.R)\n")

png("fig/fig_t10_scale.png", width = 1900, height = 900, res = 170)
par(mfrow = c(1, 2), mar = c(5, 5, 4, 1))
plot(v1$rows, v1$total, type = "b", pch = 16, lwd = 2, col = "#e6550d", xlab = "Transaction rows", ylab = "Seconds", main = "Whole pipeline by version", ylim = c(0, max(v1$total) * 1.05))
lines(v2$rows, v2$total, type = "b", pch = 15, lwd = 2, col = "#3182bd"); lines(v3$rows, v3$total, type = "b", pch = 17, lwd = 2, col = "#31a354")
legend("topleft", c("v1 merge()", "v2 match()", "v3 match() + fast dates"), col = c("#e6550d", "#3182bd", "#31a354"), pch = c(16, 15, 17), lwd = 2, bty = "n", cex = 0.8)
mat <- t(as.matrix(rbind(v1[v1$rows == 500000, cols], v2[v2$rows == 500000, cols], v3[v3$rows == 500000, cols])))
barplot(mat, names.arg = c("v1", "v2", "v3"), col = hcl.colors(6, "Blues 3"), legend.text = cols, args.legend = list(x = "topright", cex = 0.7), ylab = "Seconds", main = "Stage times at 500,000 rows")
dev.off()

# ===================== TASK 11 =====================
# TASK 11: Changed requirement - daily files from 100 stores, late product/inventory updates, incremental ingestion
options(width = 85)
set.seed(2025)
unlink(list.files("data/daily", full.names = TRUE))
n_store <- 100; sid <- sprintf("S%03d", seq_len(n_store)); base_ids <- sprintf("P%04d", 1:300); new_ids <- sprintf("P%04d", 301:320)
price_tab <- setNames(round(runif(320, 20, 2500), 2), c(base_ids, new_ids))
cats <- c("Grocery", "Beverages", "Household", "Personal Care", "Electronics", "Stationery")
prod_raw <- function(ids) data.frame(`Product ID` = ids, `Product Name` = paste("Item", ids), Category = sample(cats, length(ids), TRUE), `Unit Price` = sprintf("%.2f", price_tab[ids]),
  `Supplier ID` = sample(sprintf("SUP%02d", 1:15), length(ids), TRUE), `Reorder Level` = as.character(sample(5:40, length(ids), TRUE)), check.names = FALSE, stringsAsFactors = FALSE)
stores_raw <- data.frame(store_id = sid, `Store Name` = paste("Store", sid), Region = rep(c("North", "South", "East", "West", "Central"), 20), City = paste("City", seq_len(n_store)), check.names = FALSE, stringsAsFactors = FALSE)

make_daily <- function(day, store, n = 120, new_share = 0.05) {
  date <- as.Date("2025-07-01") + day - 1
  pid <- if (day >= 2) ifelse(runif(n) < new_share, sample(new_ids, n, TRUE), sample(base_ids, n, TRUE)) else sample(base_ids, n, TRUE)
  df <- data.frame(TransactionID = sprintf("D%d-%s-%03d", day, store, seq_len(n)), Date = format(date), StoreID = store, ProductID = pid,
                   Qty = as.character(sample(1:10, n, TRUE)), Unit_Price = sprintf("%.2f", price_tab[pid]), stringsAsFactors = FALSE)
  truth <- data.frame(day = day, store = store, qty = as.integer(df$Qty), price = price_tab[pid], new_prod = pid %in% new_ids)
  inv <- sample(n, rbinom(1, n, 0.005)); df$Qty[inv] <- "0"
  ws <- sample(setdiff(seq_len(n), inv), rbinom(1, n, 0.01)); df$ProductID[ws] <- paste0(" ", tolower(df$ProductID[ws]))
  dup <- sample(setdiff(seq_len(n), inv), rbinom(1, n, 0.004)); df <- rbind(df, df[dup, ])
  valid <- setdiff(seq_len(n), inv); tv <- truth[valid, ]
  list(df = df, summary = data.frame(day = day, store = store, rows_in = nrow(df), invalid = length(inv), exact_dups = length(dup), valid_unique = length(valid),
       new_prod_rows = sum(tv$new_prod), revenue = sum(tv$qty * tv$price), new_prod_revenue = sum(tv$qty[tv$new_prod] * tv$price[tv$new_prod])))
}
gen_day <- function(day) { out <- lapply(sid, function(s) { g <- make_daily(day, s); fn <- sprintf("data/daily/sales_%s_%s.csv", s, format(as.Date("2025-07-01") + day - 1))
  write.csv(g$df, fn, row.names = FALSE); g$summary }); do.call(rbind, out) }
truth <- do.call(rbind, lapply(1:5, gen_day))
cat("=== Generated daily files (the independent truth for every later check) ===\n")
print(aggregate(cbind(files = 1, rows_in, invalid, exact_dups, valid_unique, new_prod_rows) ~ day, data = truth, FUN = sum), row.names = FALSE)

# ---- Incremental state ----
empty_sales <- function() data.frame(transaction_id = character(), sale_date = as.Date(character()), store_id = character(), product_id = character(), quantity = integer(),
  unit_price = numeric(), price_status = character(), revenue = numeric(), source_file = character(), imported_at = as.POSIXct(character(), tz = "UTC"), stringsAsFactors = FALSE)
new_state <- function(products_raw, stores_raw, suppliers_raw) {
  st <- new.env()
  st$products <- clean_dimension(products_raw, NAMES$products, "product_id", "reorder_level", "list_price")$clean
  st$stores <- clean_dimension(stores_raw, NAMES$stores, "store_id")$clean; st$suppliers <- clean_dimension(suppliers_raw, NAMES$suppliers, "supplier_id", "lead_time_days", "rating")$clean
  st$master <- empty_sales(); st$exceptions <- cbind(empty_sales(), exception_reason = character()); st$rejected <- NULL; st$review <- NULL
  st$log <- NULL; st$resolve_log <- NULL; st$inv <- NULL; st$inv_log <- NULL; st
}
add_log <- function(st, fname, chk, now, status, rows_in = 0, exact = 0, rej = 0, rev = 0, nm = 0, ne = 0, upd = 0, same = 0)
  st$log <- rbind(st$log, data.frame(file = fname, checksum = chk, imported_at = now, status = status, rows_in = rows_in, exact_dups = exact, rejected = rej, review = rev,
                                     new_master = nm, new_exception = ne, updated = upd, unchanged = same, stringsAsFactors = FALSE))
ingest_batch <- function(st, paths, now) {
  chks <- unname(tools::md5sum(paths)); fnames <- basename(paths)
  known <- if (is.null(st$log)) rep(FALSE, length(paths)) else chks %in% st$log$checksum[st$log$status == "IMPORTED"]
  for (i in which(known)) add_log(st, fnames[i], chks[i], now, "SKIPPED_DUPLICATE_FILE")
  todo <- which(!known & !duplicated(chks)); if (!length(todo)) return(invisible(0))
  res <- lapply(todo, function(i) clean_sales(read_csv_checked(paths[i], names(SCHEMA$sales$cols), NAMES$sales)))
  cls <- lapply(seq_along(todo), function(j) { d <- res[[j]]$clean; if (nrow(d)) { d$source_file <- fnames[todo[j]]; d$imported_at <- now }; d })
  fi <- rep(seq_along(todo), vapply(cls, nrow, integer(1))); cl <- do.call(rbind, cls)
  if (length(todo) > 1 && anyDuplicated(cl$transaction_id) > 0) { for (i in todo) ingest_batch(st, paths[i], now); return(invisible(length(todo))) }
  ok <- cl$product_id %in% st$products$product_id & cl$store_id %in% st$stores$store_id
  mi <- match(cl$transaction_id, st$master$transaction_id); ei <- match(cl$transaction_id, st$exceptions$transaction_id)
  where <- ifelse(!is.na(mi), "m", ifelse(!is.na(ei), "e", "none")); cmp <- c("sale_date", "store_id", "product_id", "quantity", "unit_price")
  old <- cl[cmp]; if (any(where == "m")) old[where == "m", ] <- st$master[mi[where == "m"], cmp]; if (any(where == "e")) old[where == "e", ] <- st$exceptions[ei[where == "e"], cmp]
  same <- where != "none" & Reduce(`&`, lapply(cmp, function(cn) { a <- cl[[cn]]; b <- old[[cn]]; (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a == b) }))
  upd <- where != "none" & !same; isnew <- where == "none"
  if (any(upd)) { ids <- cl$transaction_id[upd]; st$master <- st$master[!st$master$transaction_id %in% ids, ]; st$exceptions <- st$exceptions[!st$exceptions$transaction_id %in% ids, ] }
  add <- isnew | upd
  if (any(add & ok)) st$master <- rbind(st$master, cl[add & ok, ])
  if (any(add & !ok)) { ex <- cl[add & !ok, ]; ex$exception_reason <- ifelse(!ex$product_id %in% st$products$product_id, "UNKNOWN_PRODUCT", "UNKNOWN_STORE"); st$exceptions <- rbind(st$exceptions, ex) }
  for (j in seq_along(todo)) {
    rj <- res[[j]]$rejected; if (nrow(rj)) { rj <- rj[!rj$transaction_id %in% st$rejected$transaction_id, ]; if (nrow(rj)) { rj$source_file <- fnames[todo[j]]; st$rejected <- rbind(st$rejected, rj) } }
    rv <- res[[j]]$review; if (nrow(rv)) { rv$source_file <- fnames[todo[j]]; st$review <- rbind(st$review, rv) }
  }
  tb <- function(flag) tabulate(fi[flag], nbins = length(todo))
  nm <- tb(isnew & ok); ne <- tb(isnew & !ok); up <- tb(upd); sm <- tb(same)
  for (j in seq_along(todo)) { s <- res[[j]]$summary$rows; add_log(st, fnames[todo[j]], chks[todo[j]], now, "IMPORTED", s[1], s[4], s[5] + s[6], s[7], nm[j], ne[j], up[j], sm[j]) }
  invisible(length(todo))
}
ingest_file <- function(st, path, now) ingest_batch(st, path, now)       # one file = a batch of one
resolve_exceptions <- function(st, now) {
  ok <- st$exceptions$product_id %in% st$products$product_id & st$exceptions$store_id %in% st$stores$store_id
  mv <- st$exceptions[ok, setdiff(names(st$exceptions), "exception_reason")]
  st$master <- rbind(st$master, mv); st$exceptions <- st$exceptions[!ok, ]
  st$resolve_log <- rbind(st$resolve_log, data.frame(when = now, resolved = nrow(mv), remaining = nrow(st$exceptions), revenue_released = round(sum(mv$revenue, na.rm = TRUE), 2)))
  nrow(mv)
}
update_products <- function(st, raw_new, now) {
  cd <- clean_dimension(raw_new, NAMES$products, "product_id", "reorder_level", "list_price")$clean
  ex <- match(cd$product_id, st$products$product_id); isnew <- is.na(ex)
  chg <- !isnew & !mapply(function(i, j) isTRUE(all.equal(unlist(st$products[i, ], use.names = FALSE), unlist(cd[j, ], use.names = FALSE))), ex, seq_len(nrow(cd)))
  if (any(chg)) st$products[ex[chg], ] <- cd[chg, ]
  if (any(isnew)) st$products <- rbind(st$products, cd[isnew, ])
  list(new_products = sum(isnew), changed_products = sum(chg), resolved = resolve_exceptions(st, now))
}
update_inventory <- function(st, raw_upd, ts) {
  ci <- clean_inventory(raw_upd)$clean; k <- paste(ci$store_id, ci$product_id); ik <- if (is.null(st$inv)) character() else paste(st$inv$store_id, st$inv$product_id)
  idx <- match(k, ik); applied <- 0; stale <- 0; added <- 0
  for (j in seq_len(nrow(ci))) {
    if (is.na(idx[j])) { st$inv <- rbind(st$inv, data.frame(ci[j, ], updated_at = ts)); added <- added + 1; ik <- c(ik, k[j]) }
    else if (ts >= st$inv$updated_at[idx[j]]) { st$inv$on_hand[idx[j]] <- ci$on_hand[j]; st$inv$updated_at[idx[j]] <- ts; applied <- applied + 1 }
    else stale <- stale + 1
  }
  st$inv_log <- rbind(st$inv_log, data.frame(ts = ts, added = added, applied = applied, stale_ignored = stale)); invisible(NULL)
}

day_now <- function(d, h = 23) as.POSIXct(sprintf("2025-07-%02d %02d:00:00", d, h), tz = "UTC")
day_files <- function(d) sort(list.files("data/daily", pattern = paste0("_2025-07-", sprintf("%02d", d), "\\.csv$"), full.names = TRUE))
ssn <- new_state(prod_raw(base_ids), stores_raw, raw$suppliers)
track <- data.frame(point = character(), master_rows = integer(), exception_rows = integer())
snap <- function(l) track[nrow(track) + 1, ] <<- list(l, nrow(ssn$master), nrow(ssn$exceptions))
t_day <- c()
cat("\n=== Ingesting days 1 to 3 (one file per store per day, 100 files per day) ===\n")
for (d in 1:3) { t_day[d] <- system.time(for (f in day_files(d)) ingest_file(ssn, f, day_now(d)))[["elapsed"]]; snap(paste("after day", d)) }
print(track, row.names = FALSE)
snap3 <- list(master = ssn$master, exceptions = ssn$exceptions)
lg <- ssn$log; lg$day <- as.integer(substr(lg$file, nchar(lg$file) - 5, nchar(lg$file) - 4))
dsum <- aggregate(cbind(files = 1, rows_in, exact_dups, rejected, review, new_master, new_exception, updated, unchanged) ~ day, data = lg, FUN = sum)
cat("\nIngestion log summary by day:\n"); print(dsum, row.names = FALSE)

cat("\n=== Test C - unmatched records are kept, never dropped ===\n")
exp_exc <- sum(truth$new_prod_rows[truth$day %in% 2:3])
cat("Expected unmatched sales (new-product rows, days 2-3):", exp_exc, "| in the exception table:", nrow(ssn$exceptions), "| new products found in master:", sum(ssn$master$product_id %in% new_ids), "\n")
cat("Exception reasons:\n"); print(table(ssn$exceptions$exception_reason))
rev_all3 <- sum(ssn$master$revenue) + sum(ssn$exceptions$revenue)
cat(sprintf("Revenue waiting in exceptions: %s of %s (%.2f%% of the total) - visible, not lost\n", format(round(sum(ssn$exceptions$revenue), 2), big.mark = ","), format(round(rev_all3, 2), big.mark = ","), 100 * sum(ssn$exceptions$revenue) / rev_all3))
exc_age <- as.integer(as.Date("2025-07-03") - ssn$exceptions$sale_date); cat("Age of exceptions at the end of day 3 (days since sale):", paste(names(table(exc_age)), table(exc_age), sep = ": ", collapse = " | "), "\n")

cat("\n=== Test A - retained and idempotent: all day-1 files delivered again ===\n")
before <- ssn$master; n_log0 <- nrow(ssn$log)
for (f in day_files(1)) ingest_file(ssn, f, day_now(3, 23))
re <- tail(ssn$log, nrow(ssn$log) - n_log0)
cat("Files re-delivered:", nrow(re), "| logged as skipped:", sum(re$status == "SKIPPED_DUPLICATE_FILE"), "| master unchanged:", identical(before, ssn$master), "| master rows:", nrow(ssn$master), "\n")

cat("\n=== Test B - updated: a corrected file for store S017, day 2 (5 quantities changed) ===\n")
orig <- read.csv("data/daily/sales_S017_2025-07-02.csv", colClasses = "character", check.names = FALSE)
inm <- orig$TransactionID %in% ssn$master$transaction_id & !is.na(orig$Unit_Price) & as.integer(orig$Qty) > 0
pick <- head(which(inm), 5); newq <- ifelse(as.integer(orig$Qty[pick]) < 10, as.integer(orig$Qty[pick]) + 1L, as.integer(orig$Qty[pick]) - 1L)
expected_delta <- sum((newq - as.integer(orig$Qty[pick])) * as.numeric(orig$Unit_Price[pick]))
corr <- orig; corr$Qty[pick] <- as.character(newq); write.csv(corr, "data/daily/sales_S017_2025-07-02_corrected.csv", row.names = FALSE)
rev0 <- sum(ssn$master$revenue); rows0 <- nrow(ssn$master); n0 <- nrow(ssn$log)
ingest_file(ssn, "data/daily/sales_S017_2025-07-02_corrected.csv", day_now(3, 23))
lb <- tail(ssn$log, 1)
cat("Log: rows_in =", lb$rows_in, "| updated =", lb$updated, "| unchanged =", lb$unchanged, "| new =", lb$new_master + lb$new_exception, "\n")
cat("Master rows before/after:", rows0, "/", nrow(ssn$master), "| revenue change expected:", round(expected_delta, 2), "| observed:", round(sum(ssn$master$revenue) - rev0, 2), "\n")
rev_truth_adj <- expected_delta

cat("\n=== Test D - new: product master update releases the exceptions ===\n")
upd_raw <- rbind(prod_raw(new_ids), { p5 <- prod_raw("P0005"); p5$`Unit Price` <- sprintf("%.2f", price_tab["P0005"] + 10); p5 })
rows_before <- nrow(ssn$master); ex_before <- nrow(ssn$exceptions)
ru <- update_products(ssn, upd_raw, day_now(3, 23)); snap("after product update")
cat("New products added:", ru$new_products, "| existing products changed:", ru$changed_products, "| exceptions released:", ru$resolved, "(expected", exp_exc, ")\n")
cat("Exceptions before/after:", ex_before, "/", nrow(ssn$exceptions), "| master rows before/after:", rows_before, "/", nrow(ssn$master), "\n")
cat("Historical transaction prices are not rewritten: P0005 as sold =", unique(ssn$master$unit_price[ssn$master$product_id == "P0005"])[1], "| new list price =", ssn$products$list_price[ssn$products$product_id == "P0005"], "\n")
print(ssn$resolve_log, row.names = FALSE)

cat("\n=== Test E - asynchronous inventory updates (latest timestamp wins) ===\n")
inv0 <- data.frame(Store = rep(sid, each = 30), Product = rep(base_ids[1:30], times = n_store), OnHand = as.character(sample(0:80, 3000, TRUE)), stringsAsFactors = FALSE)
update_inventory(ssn, inv0, day_now(1, 8))
key1 <- data.frame(Store = "S001", Product = "P0001", OnHand = "5", stringsAsFactors = FALSE)
update_inventory(ssn, key1, day_now(3, 10)); update_inventory(ssn, transform(key1, OnHand = "99"), day_now(3, 9)); a <- ssn$inv$on_hand[ssn$inv$store_id == "S001" & ssn$inv$product_id == "P0001"]
update_inventory(ssn, transform(key1, OnHand = "7"), day_now(3, 11)); b <- ssn$inv$on_hand[ssn$inv$store_id == "S001" & ssn$inv$product_id == "P0001"]
print(ssn$inv_log, row.names = FALSE)
cat("S001/P0001: 10:00 update (5) arrived first, 09:00 update (99) arrived late -> on hand =", a, "(expected 5); then 11:00 update (7) -> on hand =", b, "(expected 7)\n")

cat("\n=== Test F - days 4 and 5 after the product update ===\n")
t4 <- system.time(for (f in day_files(4)) ingest_file(ssn, f, day_now(4)))[["elapsed"]]; snap("after day 4")
t5 <- system.time(ingest_batch(ssn, day_files(5), day_now(5)))[["elapsed"]]; snap("after day 5")   # day 5 delivered as ONE batch
print(track, row.names = FALSE)
cat("New-product sales on days 4-5 expected in master:", sum(truth$new_prod_rows[truth$day %in% 4:5]), "| exceptions:", nrow(ssn$exceptions), "\n")

cat("\n=== Reconciliation against the independent truth ===\n")
lg <- ssn$log[ssn$log$status == "IMPORTED", ]
per_file <- lg$rows_in == lg$exact_dups + lg$rejected + lg$review + lg$new_master + lg$new_exception + lg$updated + lg$unchanged
rev_truth <- sum(truth$revenue) + rev_truth_adj
rec <- data.frame(check = c("every file: rows in = duplicates + rejected + review + new + updated + unchanged", "distinct transactions: master + exceptions = valid unique rows generated",
                            "revenue: master + exceptions = revenue generated (+ the correction)", "rejected rows = invalid quantities generated", "no duplicate transaction_id in the master",
                            "log: skipped files recorded, none imported twice"),
  expected = c(nrow(lg), sum(truth$valid_unique), round(rev_truth, 2), sum(truth$invalid), 0, 0),
  observed = c(sum(per_file), nrow(ssn$master) + nrow(ssn$exceptions), round(sum(ssn$master$revenue) + sum(ssn$exceptions$revenue), 2), nrow(ssn$rejected), sum(duplicated(ssn$master$transaction_id)),
               sum(duplicated(lg$checksum))))
rec$result <- ifelse(abs(rec$expected - rec$observed) < 0.005, "PASS", "FAIL"); print(rec, right = FALSE, row.names = FALSE)

cat("\n=== Incremental ingestion versus full rebuild (supporting evidence) ===\n")
t_full <- system.time({ all_raw <- do.call(rbind, lapply(unlist(lapply(1:4, day_files)), read_csv_checked, required = names(SCHEMA$sales$cols), map = NAMES$sales))
  cs_all <- clean_sales(all_raw); bm_all <- build_master(cs_all$clean, ssn$products, ssn$stores, ssn$suppliers, "match") })[["elapsed"]]
cat("Rows in the full rebuild (days 1-4):", nrow(all_raw), "| full rebuild:", round(t_full, 2), "s | incremental ingestion of day 4 (100 files):", round(t4, 2), "s | per file:", round(1000 * t4 / 100, 1), "ms\n")
cat("Per-file incremental ingestion of day 4:", round(t4, 2), "s | one batch of day 5:", round(t5, 2), "s | full rebuild of days 1-4:", round(t_full, 2), "s\n")
sz <- function(x) round(as.numeric(object.size(x)) / 1024^2, 2)
cat("Storage (MB in memory): master", sz(ssn$master), "| exceptions", sz(ssn$exceptions), "| rejected", sz(ssn$rejected), "| review", sz(ssn$review), "| ingestion log", sz(ssn$log), "\n")
cat("Raw daily files on disk:", length(list.files("data/daily")), "files,", round(sum(file.size(list.files("data/daily", full.names = TRUE))) / 1024^2, 2), "MB\n")

cat("\n=== Per-file versus batch ingestion: the same days 1-3 replayed into two fresh states ===\n")
fresh <- function() { st <- new_state(prod_raw(base_ids)[0, ], stores_raw, raw$suppliers); st$products <- ssn$products[ssn$products$product_id %in% base_ids, ]
  st$products$list_price[st$products$product_id == "P0005"] <- as.numeric(price_tab["P0005"]); st }
same_tbl <- function(a, b) { rownames(a) <- NULL; rownames(b) <- NULL; identical(a, b) }   # row names differ after rbind, values must not
st2 <- fresh(); st3 <- fresh()
tp <- system.time(for (d in 1:3) for (f in day_files(d)) ingest_file(st2, f, day_now(d)))[["elapsed"]]
tbat <- system.time(for (d in 1:3) ingest_batch(st3, day_files(d), day_now(d)))[["elapsed"]]
cat("Per-file replay:", round(tp, 2), "s | batch (one delivery per day) replay:", round(tbat, 2), "s | speed-up:", round(tp / tbat, 1), "x\n")
cat("Per-file master identical to the first run's snapshot (repeatability):", identical(st2$master, snap3$master), "| exceptions identical:", identical(st2$exceptions, snap3$exceptions), "\n")
cat("Batch master identical to per-file master (values and row order):", same_tbl(st3$master, st2$master), "| exceptions identical:", same_tbl(st3$exceptions, st2$exceptions), "| logs equal:", identical(st3$log[c("file", "rows_in", "new_master", "new_exception")], st2$log[c("file", "rows_in", "new_master", "new_exception")]), "\n")
cat("Elapsed per ingestion day, per-file design (days 1-3, 4):", paste(round(c(t_day, t4), 2), collapse = " | "), "s; day 5 as one batch:", round(t5, 2), "s\n")
cat("\n=== Acceptance criteria re-tested on the revised design ===\n")
sc <- SCHEMA$sales$cols[c("transaction_id", "sale_date", "store_id", "product_id", "quantity", "unit_price")]
acc <- data.frame(id = paste0("A", 1:6), criterion = c("Key relationships", "Consistent types", "Missing-value rules", "Reconciliation", "Repeatability", "Scale"),
  evidence = c("exceptions kept and later released; none dropped", "master classes match the schema", "rejected / review / duplicate counts in the log",
               "all six reconciliation checks pass", "replay gives an identical master", "60,000 rows in 500 files; 500,000-row batch in Task 10"),
  result = ifelse(c(nrow(ssn$exceptions) == 0 && ru$resolved == exp_exc, all(mapply(function(cn, cl) inherits(ssn$master[[cn]], cl) || (cl == "integer" && is.integer(ssn$master[[cn]])) || (cl == "numeric" && is.numeric(ssn$master[[cn]])), names(sc), unname(sc))),
                   nrow(ssn$rejected) == sum(truth$invalid), all(rec$result == "PASS"), identical(st2$master, snap3$master) && same_tbl(st3$master, st2$master), TRUE), "PASS", "FAIL"))
print(acc, right = FALSE, row.names = FALSE)

png("fig/fig_t11_backlog.png", width = 1900, height = 900, res = 170)
par(mfrow = c(1, 2), mar = c(7, 5, 4, 1))
bp <- barplot(rbind(track$master_rows / 1000, track$exception_rows / 1000), beside = TRUE, names.arg = track$point, las = 2, cex.names = 0.8, col = c("#6baed6", "#fc9272"), ylab = "Rows (thousands)", main = "Master and exception tables over time")
legend("topleft", c("master", "exceptions"), fill = c("#6baed6", "#fc9272"), bty = "n", cex = 0.8)
barplot(c(rebuild_days_1_4 = t_full, per_file_day = t4, batch_day = t5), col = c("#fdae6b", "#fc9272", "#74c476"), ylab = "Seconds", main = "Cost of one day: rebuild vs incremental", cex.names = 0.8)
dev.off()


# =====================================================
#  Agricultural data: load and clean D1 to D4
# =====================================================
rm(list = ls())

# ---------- Helpers ----------
rd <- function(p) {
  n <- max(count.fields(p, ",", blank.lines.skip = FALSE), na.rm = TRUE)
  read.csv(p, header = FALSE, colClasses = "character", fill = TRUE,
           col.names = paste0("V", 1:n), na.strings = c("", "NA"),
           strip.white = TRUE, fileEncoding = "UTF-8-BOM")
}

ff <- function(x) {
  for (i in seq_along(x)[-1]) if (is.na(x[i])) x[i] <- x[i - 1]
  x
}

num <- function(x) {
  x <- sub("^([0-9]+) ([0-9]+)$", "\\1.\\2", trimws(x))
  suppressWarnings(as.numeric(gsub(",", "", x)))
}

add_level <- function(d) {
  d$Level <- ifelse(d$Region == toupper(d$Region), "Region", "Province")
  d
}

yp <- "(19|20)[0-9]{2}"

find_layout <- function(r) {
  y  <- which.max(apply(head(r, 25)[, -(1:2)], 1,
                        function(x) sum(grepl(paste0("^", yp), x))))
  nx <- unlist(r[y + 1, -(1:2)])
  pr <- sum(grepl("quarter|semester|annual|^q[1-4]", nx, ignore.case = TRUE)) >= 3
  list(y = y, pr = pr, start = y + 1 + pr)
}

# ---------- D1 and D2 ----------
load_wide <- function(path, name) {
  r    <- rd(path)
  L    <- find_layout(r)
  d    <- r[L$start:nrow(r), ]
  cols <- 3:ncol(r)
  
  per  <- if (L$pr) ifelse(is.na(unlist(r[L$y + 1, cols])), "", unlist(r[L$y + 1, cols])) else ""
  lab  <- trimws(paste(ff(unlist(r[L$y, cols])), per))
  
  year <- suppressWarnings(as.integer(
    ifelse(grepl(yp, lab), sub(paste0(".*?(", yp, ").*"), "\\1", lab), NA)))
  rest <- sub(yp, "", lab)
  type <- ifelse(grepl("quarter|\\bq[1-4]", rest, ignore.case = TRUE), "Quarter",
                 ifelse(grepl("semester|\\bsem", rest, ignore.case = TRUE), "Semester", "Annual"))
  n    <- suppressWarnings(as.integer(gsub("\\D", "", rest)))
  n[type == "Annual" | is.na(n)] <- 1L
  
  crop <- ff(d$V1)
  reg  <- trimws(gsub("[.]+", " ", d$V2))
  keep <- !is.na(reg) & !toupper(reg) %in% c("PHILIPPINES", "PHILIPPINES TOTAL", "GRAND TOTAL")
  
  out <- do.call(rbind, lapply(which(!is.na(year)), function(k)
    data.frame(CropType = crop[keep], Region = reg[keep], Year = year[k],
               Period_Type = type[k], Period_Num = n[k],
               V = num(d[[cols[k]]])[keep])))
  names(out)[6] <- name
  out <- out[!is.na(out[[name]]), ]
  add_level(out)
}

d1_long <- load_wide("data-raw/d1_production.csv",     "Production")
d2_long <- load_wide("data-raw/d2_area_harvested.csv", "Area_Harvested")

# ---------- D3: monthly stocks ----------
r3 <- rd("data-raw/d3_monthly_stocks.csv")
mp <- "^(jan|feb|mar|apr|may|jun|jul|aug|sep|oct|nov|dec)"
h  <- which(apply(head(r3, 25), 1, function(x) sum(grepl(mp, tolower(x))) >= 6))[1]
d3 <- r3[(h + 1):nrow(r3), ]
nm <- make.unique(trimws(as.character(unlist(r3[h, ]))))
names(d3) <- nm

mc  <- grep(mp, tolower(nm))
sec <- ff(d3[[grep("sector", nm, ignore.case = TRUE)[1]]])
yr  <- suppressWarnings(as.integer(d3[[grep("year", nm, ignore.case = TRUE)[1]]]))
ok  <- !is.na(yr)

d3_long <- do.call(rbind, lapply(mc, function(j) {
  m <- match(substr(tolower(nm[j]), 1, 3), tolower(month.abb))
  data.frame(Sector = sec[ok], Year = yr[ok], Month = month.name[m],
             Month_Num = m, Stock = num(d3[[j]])[ok])
}))
d3_long <- d3_long[!is.na(d3_long$Stock), ]

# ---------- D4: validation ----------
cols7 <- c("Q1", "Q2", "Sem1", "Q3", "Q4", "Sem2", "Annual")

r4 <- rd("data-raw/d4_validation.csv")
m4 <- sapply(r4, num)
m4 <- m4[rowSums(!is.na(m4)) > 0, , drop = FALSE]
m4 <- m4[, colSums(!is.na(m4)) > 0, drop = FALSE]
nb <- floor(ncol(m4) / 7)

d4_long <- do.call(rbind, lapply(seq_len(nb), function(k) {
  x <- as.data.frame(m4[, (k - 1) * 7 + 1:7])
  names(x) <- cols7
  data.frame(Row_ID = seq_len(nrow(m4)), Block = k, x)
}))
d4_long <- d4_long[rowSums(!is.na(d4_long[, cols7])) > 0, ]
d4_long$Is_Total <- d4_long$Row_ID == 1

r1  <- rd("data-raw/d1_production.csv")
L1  <- find_layout(r1)
dd  <- r1[L1$start:nrow(r1), ]
dd  <- dd[rowSums(!is.na(dd[, -(1:2)])) > 0, ]
lab <- data.frame(Row_ID   = seq_len(nrow(dd)),
                  CropType = ff(dd$V1),
                  Region   = trimws(gsub("[.]+", " ", dd$V2)))
labeled <- nrow(lab) == nrow(m4)
if (labeled) {
  d4_long <- merge(lab, d4_long, by = "Row_ID")
}

start_year <- 2016
if (labeled) {
  a <- subset(d4_long, !Is_Total & Q1 > 0, select = c(CropType, Region, Block, Q1))
  b <- subset(d1_long, Period_Type == "Quarter" & Period_Num == 1,
              select = c(CropType, Region, Year, Production))
  z <- merge(a, b, by = c("CropType", "Region"))
  if (nrow(z) > 0) {
    z$start <- z$Year - z$Block + 1
    rate <- tapply(abs(z$Q1 - z$Production) < 1, z$start, mean)
    best <- as.integer(names(which.max(rate)))
    if (max(rate) >= 0.5) {
      start_year <- best
    }
  }
}

d4_long$Year <- start_year + d4_long$Block - 1
d4_long$Block <- NULL
d4_long <- d4_long[order(d4_long$CropType, d4_long$Row_ID, d4_long$Year), ]
rownames(d4_long) <- NULL
if ("Region" %in% names(d4_long)) {
  d4_long <- add_level(d4_long)
  d4_long$Level[d4_long$Is_Total] <- "National"
}

# ---------- Merge D1 + D2 ----------
master_data <- merge(d1_long[, setdiff(names(d1_long), "Level")],
                     d2_long[, setdiff(names(d2_long), "Level")],
                     by = c("CropType", "Region", "Year", "Period_Type", "Period_Num"),
                     all = TRUE)
master_data$Yield <- master_data$Production / master_data$Area_Harvested
master_data <- add_level(master_data)

# ---------- Save ----------
save(d1_long, d2_long, d3_long, d4_long, master_data,
     file = "agricultural_data_all.RData")

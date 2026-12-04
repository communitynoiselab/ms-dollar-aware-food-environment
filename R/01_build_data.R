# Classify establishments, assign them to 2020 census tracts and build the tract-year index panel.
source("R/00_setup.R")

files <- sort(list.files(raw_dir, pattern = "\\.csv$", full.names = TRUE))
m <- rbindlist(lapply(files, function(f) {
  d <- fread(f, colClasses = "character", showProgress = FALSE, encoding = "UTF-8")
  d[, data_year := as.integer(regmatches(basename(f), regexpr("\\d{4}", basename(f))))]
}), use.names = TRUE, fill = TRUE)
say(nrow(m), "records read from", length(files), "files")
m[, `:=`(Parent_Number = as.character(Parent_Number), ABI = as.character(ABI))]

co <- trimws(toupper(m$Company)); pn <- m$Parent_Number
naics <- m$Primary_NAICS_Code; sic <- m$Primary_SIC_Code

## dollar stores: chain name, corporate parent, NAICS as a confirming signal
is_dg <- grepl("DOLLAR GENERAL", co, fixed = TRUE) | co %in% c("DG MARKET", "POPSHELF", "DGCO")
is_fd <- grepl("FAMILY DOLLAR", co, fixed = TRUE)
is_dt <- grepl("DOLLAR TREE", co, fixed = TRUE)
freds_name  <- (grepl("FRED'S", co, fixed = TRUE) | grepl("FREDS ", co, fixed = TRUE)) & grepl("DOLLAR|DISCOUNT", co)
freds_pharm <- grepl("PHARMACY|PHARMACIES|DRUG STORE|XPRESS|GETWELL", co) & !grepl("DOLLAR|DISCOUNT|SUPER DOLLAR|DISCOUNT STORE", co)
is_freds    <- (pn == "441479185" | freds_name) & !freds_pharm
is_biglots  <- grepl("BIG LOTS", co, fixed = TRUE)
is_five     <- grepl("FIVE BELOW", co, fixed = TRUE)
is_ollies   <- grepl("OLLIE", co, fixed = TRUE) & grepl("BARGAIN", co)
is_super10  <- co %in% c("SUPER TEN STORES", "SUPER 10", "SUPER10", "SUPER TEN")
is_dirt     <- grepl("DIRT CHEAP", co, fixed = TRUE)
is_local    <- co %in% c("DOLLAR WORLD", "DOLLAR PLUS", "DOLLAR MARKET", "DOLLAR EXPRESS", "DOLLAR DEPOT", "DOLLAR STORE",
                         "PEOPLE DOLLAR STORE", "RAINBOW DOLLAR STORE", "SILL'S DOLLAR STORES", "DOLLAR GENERAL MARKET",
                         "DOLLAR GENERAL STORES", "ROSES EXPRESS", "SUPER DOLLAR STORE", "SUPER DOLLAR INC", "SUPER DOLLAR",
                         "SUPER DOLLAR MANIA & BEAUTY", "BILL'S DOLLAR STORE INC", "BILL'S DOLLAR STORE", "BILLS STORE")
p_dg <- pn %in% c("435663703", "8730657"); p_fd <- pn %in% "401249578"; p_dt <- pn %in% "436955413"; p_sh <- pn %in% "678851924"
naics_ollies <- naics == "45521939"

dg <- is_dg | (p_dg & !is_fd & !is_dt)
fd <- is_fd | (p_fd & !is_dg) | (p_sh & is_fd)
dt <- is_dt | (p_dt & !is_dg & !is_fd) | (p_sh & !is_fd & !is_dg & m$data_year >= 2009)
is_dollar <- (dg | fd | dt | is_freds | is_biglots | is_five | is_ollies | is_super10 | is_local) & !is_dirt

m[, dollar_store_chain := fcase(
  dg & !fd & !dt, "Dollar General", fd & !dg & !dt, "Family Dollar", dt & !dg & !fd, "Dollar Tree",
  is_freds, "Fred's", is_biglots, "Big Lots", is_five, "Five Below", is_ollies | naics_ollies, "Ollie's Bargain Outlet",
  is_super10, "Super 10", is_local, "Local Dollar Store", is_dirt, "Dirt Cheap", default = NA_character_)]
m[, `:=`(is_dollar_chain = is_dollar, is_dirt_cheap = is_dirt)]
m[is_dollar_chain & (is.na(dollar_store_chain) | dollar_store_chain == ""), dollar_store_chain := "Other Dollar Store"]

## signals behind each dollar-store record (Table S1)
name_sig  <- is_dg | is_fd | is_dt | (freds_name & !freds_pharm) | is_biglots | is_five | is_ollies | is_super10 | is_local
par_sig   <- p_dg | p_fd | p_dt | p_sh | (pn == "441479185" & !freds_pharm)
nc        <- trimws(naics)
naics_sig <- nc == "45521903" | nc == "45299013" | startsWith(nc, "452990") | startsWith(nc, "45211")
m[, `:=`(sig_name = name_sig, sig_parent = par_sig, sig_naics = naics_sig,
         n_chains = dg + fd + dt + is_freds + is_biglots + is_five + is_ollies + is_super10)]

## grocery stores and supercentres
naics_grocery <- naics %in% c("44511003", "44511002", "44511001", "44511005", "44511006", "44511007", "44511008",
                              "44511009", "44511010", "44511011", "44511012", "445110")
sic_grocery   <- sic %in% c("541101", "541102", "541104", "541105")
grocery_names <- grepl("PIGGLY WIGGLY|WINN.DIXIE|SAVE.A.LOT|SUPERVALU|SUNFLOWER FOOD|KEITH'S SUPER|FOOD WORLD|RAMEY'S|BROOKSHIRE|FOOD GIANT|C-TOWN|IGA |SACK & SAVE|CORNER MARKET GROCERY|FRESH MARKET|WHOLE FOODS", co) &
                 !grepl("PHARMACY|GAS|FUEL|EXPRESS|QUICK|STOP|MART$|MINI", co)
kroger_main   <- grepl("KROGER", co) & !grepl("PHARMACY|BAKERY|DELI|FLORAL|FUEL|VISION|OPTICAL|SUSHI|LITTLE CLINIC|JEWELRY", co)
gas_pharmacy  <- grepl("PHARMACY|PHARMACIES|GAS|FUEL|MURPHY|CIRCLE K|KANGAROO|SPRINT MART|CEFCO|CHEVRON|SHELL|EXXON|BP |SUNOCO|MARATHON|LOVE'S|PILOT |FLYING J|CASEYS|TEXACO|SUNOCO", co) |
                 grepl("TIRE|LUBE|VISION|GLASSES|PHOTO CENTER|CONNECTION CTR|OPTICAL|MONEY CENTER|HAIR|NAIL|ONE HOUR PHOTO|JACKSON HEWITT|PORTRAIT|OPTOMETRIST", co)
conv_names    <- grepl("QUICK STOP|QUIK STOP|MINIT MART|FAST TRAC|FAST TRACK|TRIPLE STOP|DOUBLE QUICK|SUPER STOP|EXPRESS SHOP|B-QUIK|B-KWIK|PACESETTER|DANDY DAN|PIT STOP|STOP N GO|C STORE$|MINI MART|FOOD MART$|SHORT STOP|FLEET MORRIS|SPACEWAY OIL|SANDERS OIL", co)
super_dept    <- grepl("PHARMACY|BAKERY|TIRE|BATTERY|OPTICAL|PHOTO|VISION|DELI|FUEL|GAS|HEARING|PORTRAIT|MONEY|NAIL|HAIR|AUTO", co)
super_any     <- grepl("WALMART SUPERCENTER|WAL.MART SUPERCENTER|WALMART NEIGHBORHOOD|WAL-MART SUPERCENTER|SAM'S CLUB", co) |
                 naics == "45521101" | naics == "45231101" | startsWith(naics, "455211") | startsWith(naics, "452311")
is_super      <- super_any & !super_dept
desc          <- toupper(ifelse(is.na(m$NAICS8_Descriptions), "", m$NAICS8_Descriptions))
nonfood_desc  <- grepl("FLORIST|PHARMAC|DRUG STORE|RESTAURANT|GASOLINE|GAS STATION|USED CAR|CAR DEALER|INSURANCE|WHOLESALER|WHOLESALE|HARDWARE|FLORAL|BAKERY|FUNERAL|REPAIR|SALON|HEALTH.*SUPPLEMENT|FROZEN FOOD MERCHANT", desc)
nonfood_name  <- grepl("HARDWARE|TOBACCO|VAPE|LIQUOR|FEED STORE|FEED & SEED|AUTO|FUNERAL", co)

m[, is_grocery := (naics_grocery | sic_grocery | grocery_names | kroger_main) & !gas_pharmacy & !conv_names &
                  !nonfood_desc & !nonfood_name & !is_super & !is_dollar_chain]
m[, is_supercenter := is_super & !is_dollar_chain]
m[, super_before_dedup := super_any & !is_dollar_chain]

## convenience stores (gas stations with a store are added when the index is built)
naics_conv <- startsWith(naics, "445131") | startsWith(naics, "445120")
sic_conv   <- sic %in% c("591201", "591202", "591203", "541200")
supermkt   <- grepl("SUPERMARKET", co)
m[, is_convenience := (naics_conv | sic_conv) & !supermkt & !is_dollar_chain & !is_grocery & !is_supercenter]
m[supermkt & (naics_conv | sic_conv) & !is_dollar_chain & !is_supercenter, is_grocery := TRUE]

m[, `:=`(Latitude = suppressWarnings(as.numeric(Latitude)), Longitude = suppressWarnings(as.numeric(Longitude)))]

## fast-food outlets: limited-service restaurants, excluding counters inside other stores
nm <- toupper(trimws(as.character(m$Company))); nc8 <- as.character(m$Primary_NAICS_Code); sc6 <- as.character(m$Primary_SIC_Code)
eating <- grepl("^7225", nc8) | (grepl("^5812", sc6) & !grepl("^7223|^7224|^4922", nc8))
ff_chains <- paste("MC ?DONALD", "BURGER KING", "WENDY", "HARDEE", "SONIC", "KRYSTAL", "CHECKERS", "RALLY", "WHATABURGER",
  "BACK ?YARD BURGER", "JACK IN THE BOX", "\\bKFC\\b", "KENTUCKY FRIED", "POPEYE", "CHICK.?FIL.?A", "CHURCH.?S CHICKEN",
  "BOJANGLE", "ZAXBY", "RAISING CANE", "WINGSTOP", "WING STREET", "LEE.?S FAMOUS", "DOMINO", "PIZZA HUT", "PAPA JOHN",
  "LITTLE CAESAR", "PAPA MURPHY", "SUBWAY", "FIREHOUSE SUB", "JIMMY JOHN", "JERSEY MIKE", "QUIZNO", "MC ?ALISTER", "\\bNEWK",
  "TACO BELL", "DEL TACO", "TACO CASA", "MOE.?S SOUTHWEST", "CAPTAIN D", "LONG JOHN SILVER", "ARBY", "DAIRY QUEEN", "\\bDQ\\b",
  "FIVE GUYS", "STEAK ?.?N ?SHAKE", "CULVER", "COOK ?OUT", "HUNGRY HOWIE", "MARCO.?S PIZZA", "CICI", "BUMPERS", "\\bWARD'?S",
  "LENNY.?S SUB", "FOX.?S PIZZA", sep = "|")
sc_chains <- paste("STARBUCKS", "DUNKIN", "KRISPY KREME", "BASKIN", "\\bTCBY\\b", "CINNABON", "AUNTIE ANNE", "JAMBA",
  "SMOOTHIE KING", "TROPICAL SMOOTHIE", "SHIPLEY", "DAYLIGHT DONUT", "DONUT PALACE", "GREAT AMERICAN COOKIE", "MARBLE SLAB",
  "DIPPIN", sep = "|")
instore <- eating & grepl("KRISPY KRUNCHY|HUNT BROTHERS|HUNT BRO|CHESTER.?S CHICKEN|CHAMPS CHICKEN|HOT STUFF", nm)
rtype <- rep(NA_character_, nrow(m))
rtype[eating] <- "full_service"
rtype[eating & (grepl(sc_chains, nm) | grepl("^722213|^722515", nc8))] <- "snack_coffee"
rtype[eating & (grepl(ff_chains, nm) | grepl("^722211|^722513", nc8) | instore)] <- "fast_food"
rtype[grepl("KROGER|WAL.?MART|WALMART|SAM.?S CLUB|COSTCO|WINN.?DIXIE", nm)] <- NA_character_
m[, is_fast_food := !is.na(rtype) & rtype == "fast_food" & !instore]

keep_cols <- c("ABI", "data_year", "Company", "Parent_Number", "Primary_NAICS_Code", "Primary_SIC_Code", "NAICS8_Descriptions",
               "SIC6_Descriptions", "Latitude", "Longitude", "Employee_Size_Location", "Year_Established",
               "is_grocery", "is_supercenter", "is_convenience", "is_dollar_chain", "is_dirt_cheap", "is_fast_food", "dollar_store_chain",
               "super_before_dedup", "sig_name", "sig_parent", "sig_naics", "n_chains")
write_parquet(m[, ..keep_cols], out("establishments.parquet"))
say("establishments classified")

## the five index categories (one record per establishment, year and category)
m[, naics_c := as.character(Primary_NAICS_Code)]
cats <- rbindlist(list(
  m[is_grocery == TRUE, .(ABI, data_year, lon = Longitude, lat = Latitude, cat = "grocery")],
  m[is_supercenter == TRUE, .(ABI, data_year, lon = Longitude, lat = Latitude, cat = "super")],
  m[is_convenience == TRUE | grepl("^447", naics_c) | grepl("^4571", naics_c), .(ABI, data_year, lon = Longitude, lat = Latitude, cat = "conv")],
  m[is_dollar_chain == TRUE, .(ABI, data_year, lon = Longitude, lat = Latitude, cat = "dollar")],
  m[is_fast_food == TRUE, .(ABI = sprintf("%09d", as.integer(ABI)), data_year, lon = Longitude, lat = Latitude, cat = "fast_food")]))
fwrite(unique(cats, by = c("ABI", "data_year", "cat")), out("categories.csv"))

food <- unique(cats[!is.na(lon) & !is.na(lat)], by = c("ABI", "data_year", "cat"))
tr <- tracts()
food[, geoid := in_tract(lon, lat, tr)]
food <- food[!is.na(geoid)]
say("retailers assigned to tracts")

cnt <- dcast(food, geoid + data_year ~ cat, value.var = "ABI", fun.aggregate = length)
cnt <- cnt[CJ(geoid = unique(tr$geoid), data_year = sort(unique(food$data_year))), on = .(geoid, data_year)]
for (v in c("grocery", "super", "conv", "dollar", "fast_food")) cnt[is.na(get(v)), (v) := 0L]
cnt[, healthy := grocery + super]
cnt[, lesshealthy := fast_food + conv]
cnt[, denom_std := healthy + lesshealthy]
cnt[, denom_da := healthy + lesshealthy + dollar]
cnt[, index_std := fifelse(denom_std > 0, 100 * healthy / denom_std, NA_real_)]
cnt[, index_da := fifelse(denom_da > 0, 100 * healthy / denom_da, NA_real_)]
cnt[, gap := index_std - index_da]

## tract characteristics: ACS 2018-2022 and CDC/ATSDR SVI 2022
acs <- fread(pub("acs_2022_tract.csv"), colClasses = list(character = "geoid"))
svi <- fread(pub("svi_2022_tract.csv"), colClasses = "character")
svi <- svi[, .(geoid = FIPS, rpl_themes = suppressWarnings(as.numeric(RPL_THEMES)))]
svi[rpl_themes < 0, rpl_themes := NA]
tc <- merge(acs[, .(geoid, population, pct_black, pct_poverty, median_income, pct_under18)], svi, by = "geoid", all.x = TRUE)
cnt <- merge(cnt, tc, by = "geoid", all.x = TRUE)
cnt[, n_child := population * pct_under18 / 100]
fwrite(cnt, out("index_panel.csv"))
say("index panel written")

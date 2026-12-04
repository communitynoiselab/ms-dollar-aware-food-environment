# Downloads the ACS 2018-2022 five-year tract estimates used for tract characteristics.
# Needs a Census API key in the environment variable CENSUS_API_KEY.
library(tidycensus)
vars <- c(total = "B01003_001", black = "B02001_003", poverty = "B17001_002", medinc = "B19013_001", under18 = "B09001_001")
acs <- get_acs(geography = "tract", state = "MS", year = 2022, survey = "acs5", variables = vars, output = "wide",
               key = Sys.getenv("CENSUS_API_KEY"))
acs <- data.frame(geoid = acs$GEOID, population = acs$totalE, pct_black = 100 * acs$blackE / acs$totalE,
                  pct_poverty = 100 * acs$povertyE / acs$totalE, median_income = acs$medincE,
                  pct_under18 = 100 * acs$under18E / acs$totalE)
write.csv(acs, file.path("data", "public", "acs_2022_tract.csv"), row.names = FALSE)

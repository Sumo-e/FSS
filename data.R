## ------------------------------------------------------------------------------------------------------
#| echo: false
options(timeout = 5*60)
rm(list=ls())


## ------------------------------------------------------------------------------------------------------
#| output: false
library(dplyr)
library(readr)    # read .csv files
library(jsonlite) # json manipulation
library(stringr)  # string manipulation
library(ggplot2)  # graphing
library(ragg)   # dependency


## ------------------------------------------------------------------------------------------------------
read.csv('kos_data.csv', header=TRUE, sep=',') |> head() |> print()


## ------------------------------------------------------------------------------------------------------
#| warning: false
data <- read.csv('kos_data.csv', header=TRUE, sep=',', skip=1)
# Drop the geographic predecessor districts
data <- data.frame(incumbent = data$Incumbent.s.,
                   party = data$Party,
                   district_old = data$District.1,
                   district_new = data$District,
                   biden_old = data$Biden.1,
                   biden_new = data$Biden,
                   trump_old = data$Trump.1,
                   trump_new = data$Trump)
# Coerce everything that should be numbers to numeric
data$biden_old <- as.numeric(data$biden_old)
data$trump_old <- as.numeric(data$trump_old)
data$biden_new <- as.numeric(data$biden_new)
data$trump_new <- as.numeric(data$trump_new)


## ------------------------------------------------------------------------------------------------------
# Drop any districts with missing data
data <- data[!is.na(data$biden_old),]
data <- data[!is.na(data$trump_old),]
data <- data[!is.na(data$biden_new),]
data <- data[!is.na(data$trump_new),]

# Get rid of vacant/open seats (maybe should review later)
data <- filter(data, incumbent != "VACANT")
data <- filter(data, incumbent != "OPEN")


## ------------------------------------------------------------------------------------------------------
data$dem2p_old <- 100 * data$biden_old / (data$biden_old + data$trump_old)
data$dem2p_new <- 100 * data$biden_new / (data$biden_new + data$trump_new)
data$compet_old <- ifelse(data$party == "(D)", 50 - data$dem2p_old, data$dem2p_old - 50)
data$compet_new <- ifelse(data$party == "(D)", 50 - data$dem2p_new, data$dem2p_new - 50)
data$change_compet <- data$compet_new - data$compet_old

## ------------------------------------------------------------------------------------------------------
data <- subset(data, select = c('incumbent',
                          'party',
                          'district_old',
                          'district_new',
                          'compet_old',
                          'change_compet'))
head(data) |> print()


## ------------------------------------------------------------------------------------------------------
data[data$compet_old < 0,] |>
  subset(select = c('incumbent',
                    'party',
                    'district_old',
                    'district_new',
                    'change_compet')) |>
  print()

incumbents_all <- data$incumbent

## ------------------------------------------------------------------------------------------------------
API_KEY <- ''
if(API_KEY ==  '') stop("Need to obtain and supply an API key from https://api.congress.gov:443")
# Make multiple requests b/c limited to 250 entries/request
# Only need 117th Congress b/c we're only looking at incumbents
member_data1 = fromJSON(paste0('https://api.congress.gov/v3/member/congress/117?format=json&offset=000&limit=250&api_key=', API_KEY)) |>
  as.data.frame()
member_data1 <- data.frame(bioguideId = member_data1$members.bioguideId,
                           district   = member_data1$members.district,
                           name       = member_data1$members.name,
                           party      = member_data1$members.partyName,
                           state      = member_data1$members.state)
member_data2 = fromJSON(paste0('https://api.congress.gov/v3/member/congress/117?format=json&offset=250&limit=250&api_key=', API_KEY)) |>
  as.data.frame()
member_data2 <- data.frame(bioguideId = member_data2$members.bioguideId,
                           district   = member_data2$members.district,
                           name       = member_data2$members.name,
                           party      = member_data2$members.partyName,
                           state      = member_data2$members.state)
member_data3 = fromJSON(paste0('https://api.congress.gov/v3/member/congress/117?format=json&offset=500&limit=250&api_key=', API_KEY)) |>
  as.data.frame()
member_data3 <- data.frame(bioguideId = member_data3$members.bioguideId,
                           district   = member_data3$members.district,
                           name       = member_data3$members.name,
                           party      = member_data3$members.partyName,
                           state      = member_data3$members.state)
member_data <- rbind(member_data1, member_data2, member_data3)

# Don't need these anymore
rm(list='member_data1')
rm(list='member_data2')
rm(list='member_data3')

# Get rid of members whose district is NA
member_data <- member_data[!is.na(member_data$district),]


## ------------------------------------------------------------------------------------------------------
head(member_data) |> print()


## ------------------------------------------------------------------------------------------------------
#| echo: false
state  = c('Alabama'      , 'Alaska'     , 'Arizona'       , 'Arkansas'     , 'California'    ,
           'Colorado'     , 'Connecticut', 'Delaware'      , 'Florida'      , 'Georgia'       ,
           'Hawaii'       , 'Idaho'      , 'Illinois'      , 'Indiana'      , 'Iowa'          ,
           'Kansas'       , 'Kentucky'   , 'Louisiana'     , 'Maine'        , 'Maryland'      ,
           'Massachusetts', 'Michigan'   , 'Minnesota'     , 'Mississippi'  , 'Missouri'      ,
           'Montana'      , 'Nebraska'   , 'Nevada'        , 'New Hampshire', 'New Jersey'    ,
           'New Mexico'   , 'New York'   , 'North Carolina', 'North Dakota' , 'Ohio'          ,
           'Oklahoma'     , 'Oregon'     , 'Pennsylvania'  , 'Rhode Island' , 'South Carolina',
           'South Dakota' , 'Tennessee'  , 'Texas'         , 'Utah'         , 'Vermont'       ,
           'Virginia'     , 'Washington' , 'West Virginia' , 'Wisconsin'    , 'Wyoming')
postal = c('AL'           , 'AK'         , 'AZ'            , 'AR'           , 'CA',
           'CO'           , 'CT'         , 'DE'            , 'FL'           , 'GA',
           'HI'           , 'ID'         , 'IL'            , 'IN'           , 'IA',
           'KS'           , 'KY'         , 'LA'            , 'ME'           , 'MD',
           'MA'           , 'MI'         , 'MN'            , 'MS'           , 'MO',
           'MT'           , 'NE'         , 'NV'            , 'NH'           , 'NJ',
           'NM'           , 'NY'         , 'NC'            , 'ND'           , 'OH',
           'OK'           , 'OR'         , 'PA'            , 'RI'           , 'SC',
           'SD'           , 'TN'         , 'TX'            , 'UT'           , 'VT',
           'VA'           , 'WA'         , 'WV'            , 'WI'           , 'WY')
postal_code_data <- data.frame(state, postal)
rm(list=c('postal', 'state'))

## ------------------------------------------------------------------------------------------------------
head(postal_code_data) |> print()


## ------------------------------------------------------------------------------------------------------
member_data <- merge(member_data, postal_code_data, by='state')
member_data[member_data$district == 0,]$district <- 'AL'
member_data$district <- str_pad(member_data$district, 2, side='left', pad='0')
member_data$district <- paste0(member_data$postal, '-', member_data$district)

# Don't need this anymore
rm(list='postal_code_data')


## ------------------------------------------------------------------------------------------------------
# Capital P for party to distinguish it for later
member_data <- data.frame(name       = member_data$name,
                          Party      = member_data$party,
                          bioguideId = member_data$bioguideId,
                          district   = member_data$district)
head(member_data) |> print()


## ------------------------------------------------------------------------------------------------------
# Do the merge
data <- merge(data, member_data, by.x='district_old', by.y='district')
head(data) |> print()


## ------------------------------------------------------------------------------------------------------
head(member_data, 15) |> print()


## ------------------------------------------------------------------------------------------------------
# Sometimes there are duplicate members, so get rid of them (e.g. Alaska, b/c of
# the death of the previous house member)
norm <- function(x) stringi::stri_trans_general(tolower(x), "Latin-ASCII")
last_name_name <- word(data$name, 1, sep = ',')
keep <- str_detect(norm(data$incumbent), fixed(norm(last_name_name)))
data <- data[keep, ]

# Reorder the columns
data <- subset(data, select = c(incumbent, bioguideId, party, district_old, compet_old, change_compet))
data$state <- substr(data$district_old, 1, 2)

print(setdiff(incumbents_all, data$incumbent))   # incumbent persi nell'abbinamento


## ------------------------------------------------------------------------------------------------------
#| output: false
voting_data_115 <- read_csv('https://voteview.com/static/data/out/votes/H115_votes.csv')
voting_data_116 <- read_csv('https://voteview.com/static/data/out/votes/H116_votes.csv')
voting_data_117 <- read_csv('https://voteview.com/static/data/out/votes/H117_votes.csv')
voting_data_118 <- read_csv('https://voteview.com/static/data/out/votes/H118_votes.csv')
voting_data <- rbind(voting_data_115, voting_data_116, voting_data_117, voting_data_118)

# Don't need these anymore
rm(list='voting_data_115')
rm(list='voting_data_116')
rm(list='voting_data_117')
rm(list='voting_data_118')

## Remove votes that aren't votes
voting_data <- voting_data |> filter(cast_code %in% 1:6)


## ------------------------------------------------------------------------------------------------------
# Make the cast code binary, easier to deal with (0=voted no, 1=voted yes)
voting_data$binary_cast_code <- voting_data$cast_code
voting_data$binary_cast_code[voting_data$binary_cast_code <= 3] <- 1
voting_data$binary_cast_code[voting_data$binary_cast_code >= 4] <- 0


## ------------------------------------------------------------------------------------------------------
head(voting_data) |> print()


## ------------------------------------------------------------------------------------------------------
date_data_117 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H117_rollcalls.json') |>
  as.data.frame()
date_data_118 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H118_rollcalls.json') |>
  as.data.frame()
date_data_115 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H115_rollcalls.json') |>
  as.data.frame()
date_data_116 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H116_rollcalls.json') |>
  as.data.frame()
keep_rc <- c("congress", "rollnumber", "date", "bill_number", "vote_question")
date_data <- bind_rows(date_data_115[keep_rc], date_data_116[keep_rc],
                       date_data_117[keep_rc], date_data_118[keep_rc])

# Don't need these anymore
rm(list='date_data_115')
rm(list='date_data_116')
rm(list='date_data_117')
rm(list='date_data_118')
rm(list='keep_rc')

# Make the dataset smaller
date_data <- subset(date_data, select = c(congress,
                                          rollnumber,
                                          date,
                                          bill_number,
                                          vote_question))


## ------------------------------------------------------------------------------------------------------
voting_data <- merge(voting_data, date_data, by=c('congress', 'rollnumber'))
voting_data <- subset(voting_data, select = c(icpsr, congress, rollnumber,
                                              bill_number, date,
                                              binary_cast_code))
head(voting_data) |> print()


## ------------------------------------------------------------------------------------------------------
linking_data <- rbind(read.csv('https://voteview.com/static/data/out/members/H115_members.csv'),
                      read.csv('https://voteview.com/static/data/out/members/H116_members.csv'),
                      read.csv('https://voteview.com/static/data/out/members/H117_members.csv'),
                      read.csv('https://voteview.com/static/data/out/members/H118_members.csv'))
linking_data <- linking_data[linking_data$chamber == "House", ]                       # House members only
linking_data <- linking_data[!duplicated(linking_data[c("congress", "icpsr")]), ]     # one row per member and Congress

# Make the dataset smaller
linking_data <- subset(linking_data, select = c(congress, bioguide_id, icpsr, bioname, party_code))
linking_data$party_code[linking_data$party_code == 100] <- "Democrat"
linking_data$party_code[linking_data$party_code == 200] <- "Republican"

# Merge the data
voting_data <- merge(voting_data, linking_data, by = c('congress', 'icpsr'))
voting_data <- subset(voting_data, select = c(bioguide_id, icpsr, bioname,
                                              party_code, congress, rollnumber,
                                              bill_number, date,
                                              binary_cast_code))
voting_data <- arrange(voting_data, congress, rollnumber, bioguide_id)


## ------------------------------------------------------------------------------------------------------
head(voting_data) |> print()


## ------------------------------------------------------------------------------------------------------
#| output: false
# Get the % of party that voted for the rollnumber
voting_data <- voting_data |>
  group_by(congress, rollnumber, party_code) |>
  mutate(mean_votes_yes = mean(binary_cast_code))

# Constant that defines the least percentage in order to determine whether a
# party was voting together (weak inequality)
PARTY_UNITY_MINIMUM = 0.50
voting_data$unity <- voting_data$mean_votes_yes >= PARTY_UNITY_MINIMUM

# Party-unity roll calls: majority of Democrats vs majority of Republicans
party_unity_rollcalls <- voting_data |>
  ungroup() |>
  distinct(congress, rollnumber, party_code, mean_votes_yes) |>
  group_by(congress, rollnumber) |>
  summarise(dem = mean(mean_votes_yes[party_code == "Democrat"]),
            rep = mean(mean_votes_yes[party_code == "Republican"]),
            .groups = "drop") |>
  filter(dem != 0.5, rep != 0.5,            # exclude ties (no clear majority)
         (dem > 0.5) != (rep > 0.5)) |>     # majorities on opposite sides
  select(congress, rollnumber)

## ------------------------------------------------------------------------------------------------------
voting_data <- subset(voting_data, select = c(bioguide_id, icpsr, bioname,
                                              party_code, congress, rollnumber,
                                              bill_number, date,
                                              binary_cast_code, unity))
voting_data <- arrange(voting_data, congress, rollnumber, bioguide_id)
head(voting_data) |> print()


## ------------------------------------------------------------------------------------------------------
# Normalize the labels before matching. Do not classify by vote_result:
# failed substantive votes belong in the sample too.
substantive_question_pattern <- paste0(
  "^(?:on (?:the )?(?:",
  "passage\\b|",
  "agreeing to (?:the )?(?:(?:house |senate )?amendments?|conference report)\\b|",
  "(?:motion to )?(?:concur(?:ring)?|recede and concur)\\b|",
  "motion to suspend the rules and (?:pass|agree|concur)\\b",
  ")|passage, objections of the president)"
)

rollcall_classification <- date_data |>
  as_tibble() |>
  mutate(
    bill_id = str_remove_all(str_to_upper(coalesce(bill_number, "")),
                             "[^A-Z0-9]"),
    question = str_squish(str_to_lower(coalesce(vote_question, ""))),
    is_substantive =
      str_detect(bill_id, "^(HR|S|HJRES|SJRES)[0-9]+$") &
      str_detect(question, substantive_question_pattern)
  )

# One metadata record per roll call; roll numbers restart each Congress.
stopifnot(!anyDuplicated(rollcall_classification[c("congress", "rollnumber")]))

# Report roll-call counts, rather than counts of individual member votes.
substantive_vote_audit <- rollcall_classification |>
  count(congress, vote_question, is_substantive, name = "n_rollcalls") |>
  arrange(congress, desc(is_substantive), vote_question)
print(substantive_vote_audit, n = Inf)

substantive_rollcalls <- rollcall_classification |>
  filter(is_substantive) |>
  select(congress, rollnumber)

# Keep every member's record for each selected roll call. Joining on both
# columns prevents a vote in one Congress from selecting another's votes.
voting_data <- voting_data |>
  ungroup() |>
  semi_join(substantive_rollcalls, by = c("congress", "rollnumber"))

# Keep only substantive party-unity roll calls
voting_data <- voting_data |>
  semi_join(party_unity_rollcalls, by = c("congress", "rollnumber"))


## ------------------------------------------------------------------------------------------------------
# Voted with own party's majority
voting_data$unity_vote <- !xor(voting_data$binary_cast_code, voting_data$unity)
# Y^V: voted with the other party's majority (equivalent on party-unity votes)
voting_data$with_other <- !voting_data$unity_vote

# Observation windows: 3 Jan - 11 Aug 2021 (before the Census release on
# 12 Aug 2021) and the same dates in 2023 + same period for 2017 and 2019 (to test pre-trends)
voting_data$date <- as.Date(voting_data$date)
voting_data$period <- NA
voting_data$period[voting_data$date >= as.Date("2017-01-03") &
                     voting_data$date <= as.Date("2017-08-11")] <- 2017
voting_data$period[voting_data$date >= as.Date("2019-01-03") &
                     voting_data$date <= as.Date("2019-08-11")] <- 2019
voting_data$period[voting_data$date >= as.Date("2021-01-03") &
                     voting_data$date <= as.Date("2021-08-11")] <- 2021
voting_data$period[voting_data$date >= as.Date("2023-01-03") &
                     voting_data$date <= as.Date("2023-08-11")] <- 2023

# One value per member and period
yv <- voting_data |>
  filter(!is.na(period)) |>
  group_by(bioguide_id, period) |>
  summarise(yv = 100 * mean(with_other),   # % of party-unity votes with the other party
            n_votes = n(),                 # number of party-unity votes cast
            .groups = "drop")


## ------------------------------------------------------------------------------------------------------
#| output: false
# One row per member: values in 2021 and 2023, and the change
yv_2021 <- yv |> filter(period == 2021) |>
  select(bioguideId = bioguide_id, yv_2021 = yv, n_2021 = n_votes)
yv_2023 <- yv |> filter(period == 2023) |>
  select(bioguideId = bioguide_id, yv_2023 = yv, n_2023 = n_votes)
yv_wide <- inner_join(yv_2021, yv_2023, by = "bioguideId")   # members who voted in both windows
yv_wide$dY <- yv_wide$yv_2023 - yv_wide$yv_2021




## ------------------------------------------------------------------------------------------------------
data <- merge(data, yv_wide, by = 'bioguideId')
head(data) |> print()


## ------------------------------------------------------------------------------------------------------
#  Full-committee chairs during the 2021 window (Jan-Aug 2021), 117th Congress
chairs_117 <- c(
  "S001157", # David Scott: Agriculture
  "D000216", # Rosa DeLauro: Appropriations
  "S000510", # Adam Smith: Armed Services
  "Y000062", # John Yarmuth: Budget
  "S000185", # Bobby Scott: Education and Labor
  "P000034", # Frank Pallone: Energy and Commerce
  "D000610", # Ted Deutch: Ethics (chair until Sept 2022)
  "W000187", # Maxine Waters: Financial Services
  "M001137", # Gregory Meeks: Foreign Affairs
  "T000193", # Bennie Thompson: Homeland Security and January 6 Select Committee
  "L000397", # Zoe Lofgren: House Administration
  "N000002", # Jerrold Nadler: Judiciary
  "G000551", # Raul Grijalva: Natural Resources
  "M000087", # Carolyn Maloney: Oversight and Reform
  "M000312", # Jim McGovern: Rules
  "J000126", # Eddie Bernice Johnson: Science, Space, and Technology
  "V000081", # Nydia Velazquez: Small Business
  "D000191", # Peter DeFazio: Transportation and Infrastructure
  "T000472", # Mark Takano: Veterans' Affairs
  "N000015", # Richard Neal: Ways and Means
  "S001150", # Adam Schiff: Intelligence
  "C001066", # Kathy Castor: Climate Crisis
  "H001047", # Jim Himes: Economic Disparity and Fairness in Growth
  "K000381"  # Derek Kilmer: Modernization of Congress
)

# Full-committee chairs early in the 118th Congress
chairs_118 <- c(
  "T000467", # Glenn Thompson: Agriculture
  "G000377", # Kay Granger: Appropriations
  "R000575", # Mike Rogers: Armed Services
  "A000375", # Jodey Arrington: Budget
  "F000450", # Virginia Foxx: Education and the Workforce
  "M001159", # Cathy McMorris Rodgers: Energy and Commerce
  "G000591", # Michael Guest: Ethics
  "M001156", # Patrick McHenry: Financial Services
  "M001157", # Michael McCaul: Foreign Affairs
  "G000590", # Mark Green: Homeland Security
  "S001213", # Bryan Steil: House Administration
  "J000289", # Jim Jordan: Judiciary
  "W000821", # Bruce Westerman: Natural Resources
  "C001108", # James Comer: Oversight and Accountability
  "C001053", # Tom Cole: Rules
  "L000491", # Frank Lucas: Science, Space, and Technology
  "W000816", # Roger Williams: Small Business
  "G000546", # Sam Graves: Transportation and Infrastructure
  "B001295", # Mike Bost: Veterans' Affairs
  "S001195", # Jason Smith: Ways and Means
  "T000463", # Mike Turner: Intelligence
  "G000579"  # Mike Gallagher: Strategic Competition with the CCP
)


## ------------------------------------------------------------------------------------------------------
chair_117 <- data$bioguideId %in% chairs_117
chair_118 <- data$bioguideId %in% chairs_118

# Convert the TRUE/FALSE comparisons into 1/0 dummy variables
data$gained_chair <- as.integer(!chair_117 & chair_118)
data$lost_chair <- as.integer(chair_117 & !chair_118)


## ------------------------------------------------------------------------------------------------------
data |>
  filter(gained_chair == 1 | lost_chair == 1) |>
  select(incumbent, bioguideId, party, gained_chair, lost_chair) |>
  print()


## ------------------------------------------------------------------------------------------------------
head(data) |> print()




## ------------------------------------------------------------------------------------------------------
# COSPONSORSHIP OUTCOME (Y^C)
# Y^C = % of a member's cosponsorships of hr + hjres that went to bills sponsored
# by the other party. Each cosponsorship is dated by its sign-on date
# (sponsorshipDate); withdrawn cosponsorships are excluded. Same windows as Y^V:
# 3 Jan - 11 Aug 2021 and 3 Jan - 11 Aug 2023. (+ same period in 2017 and 2019 for controls)
# Robustness (yc_all): also counts cosponsorships of hres + hconres.
# Source: local GovInfo BILLSTATUS files (one XML file per bill).

library(xml2)   # install.packages("xml2") if missing

# Read one BILLSTATUS file: one row per cosponsor, with the sponsor's party
read_billstatus <- function(file) {
  doc  <- read_xml(file)
  bill <- xml_find_first(doc, "/billStatus/bill")
  cos  <- xml_find_all(bill, "./cosponsors/item")
  if (length(cos) == 0) return(NULL)          # bill with no cosponsors

  tibble(
    congress         = as.integer(xml_text(xml_find_first(bill, "./congress"))),
    bill_type        = xml_text(xml_find_first(bill, "./type")),
    bill_number      = xml_text(xml_find_first(bill, "./number")),
    sponsor_party    = xml_text(xml_find_first(bill, "./sponsors/item/party")),
    bioguideId       = xml_text(xml_find_first(cos, "./bioguideId")),
    cosponsor_party  = xml_text(xml_find_first(cos, "./party")),
    sponsorship_date = as.Date(xml_text(xml_find_first(cos, "./sponsorshipDate"))),
    withdrawn_date   = as.Date(xml_text(xml_find_first(cos, "./sponsorshipWithdrawnDate")))
  )
}

# Reading ~30,000 files takes several minutes: do it once and save the result
COSP_FILE <- "cosponsorships_117_118.csv"

if (file.exists(COSP_FILE)) {
  cosponsorships <- read_csv(COSP_FILE, show_col_types = FALSE,
                             col_types = cols(sponsorship_date = col_date(),
                                              withdrawn_date   = col_date(),
                                              .default         = col_guess()))
} else {
  folders <- paste0("BILLSTATUS-", rep(117:118, each = 4), "-",
                    c("hr", "hjres", "hres", "hconres"))
  stopifnot(all(dir.exists(folders)))   # all 8 folders must be in the working directory
  files <- unlist(lapply(folders, list.files, pattern = "\\.xml$", full.names = TRUE))
  message("Files to read: ", length(files))

  out <- vector("list", length(files))
  for (i in seq_along(files)) {
    if (i %% 2000 == 0) message("Read ", i, " of ", length(files))
    out[[i]] <- read_billstatus(files[i])
  }
  cosponsorships <- bind_rows(out)
  write_csv(cosponsorships, COSP_FILE)
}

# 115th-116th Congress (event study only): hr + hjres, own cache file
COSP_FILE_PRE <- "cosponsorships_115_116.csv"

if (file.exists(COSP_FILE_PRE)) {
  cosp_pre <- read_csv(COSP_FILE_PRE, show_col_types = FALSE,
                       col_types = cols(sponsorship_date = col_date(),
                                        withdrawn_date   = col_date(),
                                        .default         = col_guess()))
} else {
  folders_pre <- paste0("BILLSTATUS-", rep(115:116, each = 2), "-", c("hr", "hjres"))
  stopifnot(all(dir.exists(folders_pre)))   # the 4 folders must be in the working directory
  files_pre <- unlist(lapply(folders_pre, list.files, pattern = "\\.xml$", full.names = TRUE))
  message("Files to read: ", length(files_pre))
  cosp_pre <- bind_rows(lapply(files_pre, read_billstatus))
  write_csv(cosp_pre, COSP_FILE_PRE)
}

# Combine with the 117th-118th cosponsorships (bill_number as text in both,
# so the two tables can always be joined)
cosponsorships <- bind_rows(mutate(cosponsorships, bill_number = as.character(bill_number)),
                            mutate(cosp_pre,       bill_number = as.character(bill_number)))



# Checks on the raw data
print(count(cosponsorships, congress, bill_type))
cosponsorships |> group_by(congress) |>
  summarise(withdrawn = sum(!is.na(withdrawn_date))) |> print()


## ------------------------------------------------------------------------------------------------------
# Keep sample members, D/R sponsors and cosponsors, non-withdrawn cosponsorships
# signed within the four windows
cosp <- cosponsorships |>
  filter(is.na(withdrawn_date),
         sponsor_party %in% c("D", "R"),
         cosponsor_party %in% c("D", "R"),
         bioguideId %in% data$bioguideId) |>
  mutate(
    period = case_when(
      sponsorship_date >= as.Date("2017-01-03") & sponsorship_date <= as.Date("2017-08-11") ~ 2017,
      sponsorship_date >= as.Date("2019-01-03") & sponsorship_date <= as.Date("2019-08-11") ~ 2019,
      sponsorship_date >= as.Date("2021-01-03") & sponsorship_date <= as.Date("2021-08-11") ~ 2021,
      sponsorship_date >= as.Date("2023-01-03") & sponsorship_date <= as.Date("2023-08-11") ~ 2023
    ),
    cross_party = cosponsor_party != sponsor_party,     # bill sponsored by the other party
    main        = bill_type %in% c("HR", "HJRES")       # main measure: hr + hjres only
  ) |>
  filter(!is.na(period))

# One value per member and period
yc <- cosp |>
  group_by(bioguideId, period) |>
  summarise(
    yc         = 100 * sum(cross_party & main) / sum(main),  # main: hr + hjres
    n_cosp     = sum(main),                                  # number of hr + hjres cosponsorships
    yc_all     = 100 * mean(cross_party),                    # robustness: + hres + hconres
    n_cosp_all = n(),
    .groups = "drop"
  )

yc_2021 <- yc |> filter(period == 2021) |>
  select(bioguideId, yc_2021 = yc, n_cosp_2021 = n_cosp, yc_all_2021 = yc_all)
yc_2023 <- yc |> filter(period == 2023) |>
  select(bioguideId, yc_2023 = yc, n_cosp_2023 = n_cosp, yc_all_2023 = yc_all)

# Keep all members of the Y^V sample; Y^C is NA for a member with no
# cosponsorships in a window (share undefined), and such members drop out of
# the Y^C regression
data <- data |>
  select(-any_of(c("yc_2021", "n_cosp_2021", "yc_all_2021", "yc_2023", "n_cosp_2023",
                   "yc_all_2023", "dYc", "dYc_all"))) |>   # avoids duplicates if the block is re-run
  left_join(full_join(yc_2021, yc_2023, by = "bioguideId"), by = "bioguideId") |>
  mutate(dYc     = yc_2023 - yc_2021,
         dYc_all = yc_all_2023 - yc_all_2021)

cat("Members with Y^C in both windows:", sum(!is.na(data$dYc)), "of", nrow(data), "\n")
print(summary(data[, c("yc_2021", "yc_2023", "dYc", "n_cosp_2021", "n_cosp_2023")]))



write_csv(data, "analysis_data.csv")



# Share of members whose party carried the district under both maps (M < 0 in 2021 and 2023)
data$compet_new = data$change_compet + data$compet_old
with(data, table(both_negative = compet_old < 0 & compet_new < 0))
with(data, mean(compet_old < 0 & compet_new < 0)) * 100
# Reset
data <- data[,setdiff(colnames(data), "compet_new")]


## ------------------------------------------------------------------------------------------------------
## DIFF-IN-DIFF (first differences): change 2021 -> 2023 regressed on dM,
## party indicator and chair indicators; SE clustered by state

library(fixest)
data$rep <- as.integer(data$party == "(R)")

# Average outcomes by party (the majority switch moves the parties in opposite directions)
aggregate(cbind(yv_2021, yv_2023, dY, yc_2021, yc_2023, dYc) ~ party, data = data, FUN = mean)

# Balance check: does the change in competitive pressure (dM) depend on members'
# pre-redistricting characteristics? Regress dM on 2021 outcomes (yv_2021, yc_2021),
# 2021 competitive pressure (compet_old) and party.
# Result (Y^V version): no relation with yv_2021; higher baseline pressure ->
# smaller increase in pressure.

m_bal <- feols(change_compet ~ yv_2021 + yc_2021 + compet_old + rep,
               data = data, cluster = ~state)
summary(m_bal)

with(data, tapply(change_compet, cut(compet_old, c(-Inf, -20, -10, -5, Inf)), mean))
with(data, table(cut(compet_old, c(-Inf, -20, -10, -5, Inf))))
with(data, tapply(change_compet, cut(compet_old, seq(-50, 50, 10)), mean))

# Main regressions
# Y^V: votes with the other party's majority (substantive party-unity roll calls)
m_yv <- feols(dY ~ change_compet + rep + lost_chair + gained_chair,
                data = data, cluster = ~state)
# Y^C: cosponsorships of the other party's hr + hjres bills
m_yc <- feols(dYc ~ change_compet + rep + lost_chair + gained_chair,
              data = data, cluster = ~state)
# Y^C robustness: also hres + hconres
m_yc_all <- feols(dYc_all ~ change_compet + rep + lost_chair + gained_chair,
                  data = data, cluster = ~state)
etable(m_yv, m_yc, m_yc_all)



# Robustness: controlling for baseline competitive pressure (compet_old = M_2021),
# since the balance check shows dM is correlated with it.

#centering compet_old
data$compet_old_c <- data$compet_old - mean(data$compet_old)



m_yv_ctrl <- feols(dY ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data, cluster = ~state)
m_yc_ctrl <- feols(dYc ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data, cluster = ~state)
etable(m_yv, m_yv_ctrl, m_yc, m_yc_ctrl)

etable(m_yv, m_yv_ctrl, m_yc, m_yc_ctrl,
       dict = c(change_compet = "$\\Delta M_i$", rep = "Republican",
                lost_chair = "Lost chair", gained_chair = "Gained chair",
                compet_old_c = "$\\tilde{M}_i$",
                dY = "$\\Delta Y^V$", dYc = "$\\Delta Y^C$"),
       drop = "%Intercept",
       fitstat = ~ n + r2,
       title = "Difference-in-differences estimates: change in competitive pressure and change in bipartisanship",
       label = "tab:did",
       tex = TRUE, file = "tab_did.tex", replace = TRUE)


## DESCRIPTIVE CROSS-SECTIONS: levels of Y on levels of M, same samples as the within models
data$compet_new <- data$compet_old + data$change_compet   # M_2023 (dropped earlier, rebuilt here)
summary(data[, c("compet_old", "compet_new")])

cs_yc <- subset(data, !is.na(dYc))   # members in the within Y^C regression

m_cs_yv21 <- feols(yv_2021 ~ compet_old + rep, data = data,  cluster = ~state)
m_cs_yv23 <- feols(yv_2023 ~ compet_new + rep, data = data,  cluster = ~state)
m_cs_yc21 <- feols(yc_2021 ~ compet_old + rep, data = cs_yc, cluster = ~state)
m_cs_yc23 <- feols(yc_2023 ~ compet_new + rep, data = cs_yc, cluster = ~state)

etable(m_cs_yv21, m_cs_yv23, m_cs_yc21, m_cs_yc23,
       dict = c(compet_old = "$M_{it}$", compet_new = "$M_{it}$", rep = "Republican",
                yv_2021 = "$Y^V$", yv_2023 = "$Y^V$", yc_2021 = "$Y^C$", yc_2023 = "$Y^C$"),
       drop = "%Intercept",
       headers = c("2021", "2023", "2021", "2023"),
       fitstat = ~ n + r2,
       title = "Cross-sectional association between competitive pressure and bipartisanship",
       label = "tab:cs",
       tex = TRUE, file = "tab_cs.tex", replace = TRUE)

## SCATTERPLOTS OF THE CROSS-SECTIONS: Y on M, 2021 and 2023, lines = fitted values of m_cs_* models
cs_plot <- bind_rows(
  data.frame(year = "2021", M = data$compet_old, yv = data$yv_2021, yc = data$yc_2021, rep = data$rep,
             fit_yv = predict(m_cs_yv21, newdata = data),
             fit_yc = predict(m_cs_yc21, newdata = data)),
  data.frame(year = "2023", M = data$compet_new, yv = data$yv_2023, yc = data$yc_2023, rep = data$rep,
             fit_yv = predict(m_cs_yv23, newdata = data),
             fit_yc = predict(m_cs_yc23, newdata = data))
) |>
  mutate(party = ifelse(rep == 1, "Republican", "Democrat"))

party_cols <- c(Democrat = "#1F4E9C", Republican = "#C0282D")
cs_caption <- paste("Lines: fitted values from OLS of the outcome on M and a Republican indicator.",
                    "Dotted line: evenly split district (M = 0). N = 351.")

p_cs_yv <- ggplot(cs_plot, aes(x = M, colour = party)) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "grey40") +
  geom_point(aes(y = yv), alpha = 0.55, size = 1.6) +
  geom_line(aes(y = fit_yv), linewidth = 1) +
  facet_wrap(~ year) +
  scale_colour_manual(values = party_cols) +
  labs(x = "Competitive pressure M (percentage points)",
       y = "Votes with the other party's majority (%)",
       colour = NULL, caption = cs_caption) +
  theme_bw() +
  theme(legend.position = "bottom")

p_cs_yc <- ggplot(cs_plot, aes(x = M, colour = party)) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "grey40") +
  geom_point(aes(y = yc), alpha = 0.55, size = 1.6) +
  geom_line(aes(y = fit_yc), linewidth = 1) +
  facet_wrap(~ year) +
  scale_colour_manual(values = party_cols) +
  labs(x = "Competitive pressure M (percentage points)",
       y = "Cosponsorships of the other party's bills (%)",
       colour = NULL, caption = cs_caption) +
  theme_bw() +
  theme(legend.position = "bottom")

print(p_cs_yv)
print(p_cs_yc)
ggsave("cs_yv.png", p_cs_yv, width = 9, height = 4.2, dpi = 300)
ggsave("cs_yv.pdf", p_cs_yv, width = 9, height = 4.2)
ggsave("cs_yc.png", p_cs_yc, width = 9, height = 4.2, dpi = 300)
ggsave("cs_yc.pdf", p_cs_yc, width = 9, height = 4.2)

## Combined 2x2 figure: rows = outcome, columns = year
cs_plot2 <- bind_rows(
  transmute(cs_plot, year, M, party, outcome = "Cross-party voting, Y^V (%)",       y = yv, fit = fit_yv),
  transmute(cs_plot, year, M, party, outcome = "Cross-party cosponsorship, Y^C (%)", y = yc, fit = fit_yc)
) |>
  mutate(outcome = factor(outcome, levels = unique(outcome)))

p_cs <- ggplot(cs_plot2, aes(x = M, colour = party)) +
  geom_vline(xintercept = 0, linetype = "dotted", colour = "grey40") +
  geom_point(aes(y = y), alpha = 0.55, size = 1.2) +
  geom_line(aes(y = fit), linewidth = 0.9) +
  facet_grid(outcome ~ year, scales = "free_y", switch = "y") +
  scale_colour_manual(values = party_cols) +
  labs(x = "Competitive pressure M (percentage points)", y = NULL, colour = NULL) +
  theme_bw() +
  theme(legend.position = "bottom", strip.placement = "outside")
print(p_cs)
ggsave("cs_both.png", p_cs, width = 8, height = 5.5)


## ------------------------------------------------------------------------------------------------------
## EVENT STUDY: windows 2017, 2019, 2021 (reference) and 2023
## Sample members excluding NC (new map in 2020) and PA (new map in 2018),
## whose districts changed before 2021. Balanced panel: members with the
## outcome in all four windows. Controls: party x period, M_2021 x period,
## M_2021 x Rep x period (no chair dummies).
## beta_2017 and beta_2019 are placebos (should be ~0); beta_2023 is the effect.

es <- yv |>
  select(bioguideId = bioguide_id, period, yv) |>
  full_join(select(yc, bioguideId, period, yc), by = c("bioguideId", "period")) |>
  inner_join(select(data, bioguideId, change_compet, compet_old_c, rep, state),
             by = "bioguideId") |>
  filter(!state %in% c("NC", "PA")) |>
  mutate(cr = compet_old_c * rep)

# Balanced panel: members with the outcome in all four windows
balanced <- function(df, y) df |>
  filter(!is.na(.data[[y]])) |>
  group_by(bioguideId) |>
  filter(n_distinct(period) == 4) |>
  ungroup()
es_yv <- balanced(es, "yv")
es_yc <- balanced(es, "yc")

# Members per window: all four windows, same count
table(es_yv$period)
table(es_yc$period)
stopifnot("a window is missing in the Y^V panel" = all(c(2017, 2019, 2021, 2023) %in% es_yv$period),
          "a window is missing in the Y^C panel" = all(c(2017, 2019, 2021, 2023) %in% es_yc$period))

# Event-study regressions
m_es_yv <- feols(yv ~ i(period, change_compet, ref = 2021) + i(period, rep, ref = 2021) +
                   i(period, compet_old_c, ref = 2021) + i(period, cr, ref = 2021) |
                   bioguideId + period,
                 data = es_yv, cluster = ~state)
m_es_yc <- feols(yc ~ i(period, change_compet, ref = 2021) + i(period, rep, ref = 2021) +
                   i(period, compet_old_c, ref = 2021) + i(period, cr, ref = 2021) |
                   bioguideId + period,
                 data = es_yc, cluster = ~state)
etable(m_es_yv, m_es_yc, keep_raw = "change_compet")

# Joint test: both placebo betas (2017, 2019) = 0
wald(m_es_yv, keep = "period::201[79]:change_compet")
wald(m_es_yc, keep = "period::201[79]:change_compet")

# Event-study graph: beta on dM by window, 95% CIs, 2021 = 0 by construction
es_coefs <- function(m, label) {
  ci <- confint(m)
  ci <- ci[grepl(":change_compet$", rownames(ci)), ]
  data.frame(outcome = label,
             period  = as.numeric(str_extract(rownames(ci), "\\d{4}")),
             beta    = coef(m)[rownames(ci)],
             lo      = ci[, 1],
             hi      = ci[, 2])
}
lab <- c(paste0("Cross-party voting (Y^V), N = ", n_distinct(es_yv$bioguideId)),
         paste0("Cross-party cosponsorship (Y^C), N = ", n_distinct(es_yc$bioguideId)))
es_plot <- bind_rows(es_coefs(m_es_yv, lab[1]),
                     es_coefs(m_es_yc, lab[2]),
                     data.frame(outcome = lab, period = 2021, beta = 0, lo = 0, hi = 0)) |>
  mutate(outcome = factor(outcome, levels = lab))
print(es_plot)

p_es <- ggplot(es_plot, aes(x = period, y = beta)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = 2022, linetype = "dotted", colour = "grey40") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.3) +
  geom_point(size = 2.5) +
  facet_wrap(~ outcome, scales = "free_y") +
  scale_x_continuous(breaks = c(2017, 2019, 2021, 2023)) +
  labs(x = "Window (3 January - 11 August)",
       y = "Coefficient on change in pressure\n(pp per point)",
       caption = paste("Reference window: 2021. Dotted line: 2022 redistricting.",
                       "95% CIs, SE clustered by state. NC and PA excluded; balanced panel.")) +
  theme_bw()
print(p_es)
ggsave("event_study.png", p_es, width = 9, height = 3.8, dpi = 300)
ggsave("event_study.pdf", p_es, width = 9, height = 3.8)




#Trying to explain 2017 coefficient: allowing for fully flexible pre-trends by baseline safety and party

# Safety groups (same bins as the balance table), added to both panels
data$bin_old <- cut(data$compet_old, c(-Inf, -20, -10, -5, Inf))
es_yv <- left_join(es_yv, select(data, bioguideId, bin_old), by = "bioguideId")
es_yc <- left_join(es_yc, select(data, bioguideId, bin_old), by = "bioguideId")

# Members per safety group and party (one window, so each member counts once)
with(filter(es_yc, period == 2021), table(bin_old, rep))

# Event study with a separate path for each safety group x party
m_es_yv_flex <- feols(yv ~ i(period, change_compet, ref = 2021) |
                        bioguideId + period^bin_old^rep,
                      data = es_yv, cluster = ~state)
m_es_yc_flex <- feols(yc ~ i(period, change_compet, ref = 2021) |
                        bioguideId + period^bin_old^rep,
                      data = es_yc, cluster = ~state)

etable(m_es_yv, m_es_yv_flex, m_es_yc, m_es_yc_flex, keep_raw = "change_compet")
wald(m_es_yc_flex, keep = "period::201[79]:change_compet")


#checking potential ideology role
np <- read.csv('https://voteview.com/static/data/out/members/H116_members.csv') |>
  filter(chamber == "House") |>
  distinct(bioguide_id, .keep_all = TRUE) |>
  select(bioguideId = bioguide_id, np1 = nokken_poole_dim1)

summary(np$np1)   # roughly -1 to +1, Democrats negative

# Add the 116th-Congress Nokken-Poole score to the Y^C panel (run once)
es_yc <- left_join(es_yc, np, by = "bioguideId") |>
  mutate(np1_rep = np1 * rep)          # lets the ideology path differ by party

# Flexible event study + ideology x window, separately by party
m_es_yc_ideo <- feols(yc ~ i(period, change_compet, ref = 2021) +
                        i(period, np1, ref = 2021) + i(period, np1_rep, ref = 2021) |
                        bioguideId + period^bin_old^rep,
                      data = es_yc, cluster = ~state)

etable(m_es_yc, m_es_yc_flex, m_es_yc_ideo, keep = "change_compet|np1")
wald(m_es_yc_ideo, keep = "period::201[79]:change_compet")


# Gap between the 2023 effect and the 2017 placebo, with SE and 95% CI
gap_23_17 <- function(m) {
  b <- coef(m); V <- vcov(m)
  k <- c("period::2023:change_compet", "period::2017:change_compet")
  d  <- unname(b[k[1]] - b[k[2]])
  se <- sqrt(V[k[1], k[1]] + V[k[2], k[2]] - 2 * V[k[1], k[2]])
  round(c(gap = d, se = se, lo = d - 1.96 * se, hi = d + 1.96 * se), 3)
}
rbind(linear   = gap_23_17(m_es_yc),
      flexible = gap_23_17(m_es_yc_flex),
      ideology = gap_23_17(m_es_yc_ideo))


p_placebo <- function(m) wald(m, keep = "period::201[79]:change_compet", print = FALSE)$p
es_models <- list(m_es_yv, m_es_yc, m_es_yc_flex, m_es_yc_ideo)

etable(es_models,
       keep = "%change_compet",
       dict = c("period::2017:change_compet" = "$\\beta_{2017}$",
                "period::2019:change_compet" = "$\\beta_{2019}$",
                "period::2023:change_compet" = "$\\beta_{2023}$",
                yv = "$Y^V$", yc = "$Y^C$"),
       depvar = FALSE,
       headers = c("$Y^V$: baseline", "$Y^C$: baseline", "$Y^C$: flexible", "$Y^C$: flexible + ideology"),
       drop.section = "fixef",
       extralines = list("Placebo test, $p$-value" = round(sapply(es_models, p_placebo), 3),
                         "Safety controls"          = c("Linear", "Linear", "Flexible", "Flexible"),
                         "Ideology $\\times$ period" = c("No", "No", "No", "Yes")),
       fitstat = ~ n,
       notes = paste("Placebo test: joint test of $\\beta_{2017}=\\beta_{2019}=0$.",
                     "All models include member fixed effects and party-by-period effects.",
                     "Balanced panel of 207 members (828 member-periods), excluding NC and PA."),
       title = "Event-study estimates: coefficients on the change in competitive pressure by period",
       label = "tab:es",
       tex = TRUE, file = "tab_es.tex", replace = TRUE)



specs <- c("Linear safety control", "Flexible safety control", "Flexible safety + ideology")
es_comp <- bind_rows(es_coefs(m_es_yc,      specs[1]),
                     es_coefs(m_es_yc_flex, specs[2]),
                     es_coefs(m_es_yc_ideo, specs[3]),
                     data.frame(outcome = specs, period = 2021, beta = 0, lo = 0, hi = 0)) |>
  mutate(spec = factor(outcome, levels = specs))

p_comp <- ggplot(es_comp, aes(x = period, y = beta, colour = spec, shape = spec)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = 2022, linetype = "dotted", colour = "grey40") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.3,
                position = position_dodge(width = 0.8)) +
  geom_point(size = 2.5, position = position_dodge(width = 0.8)) +
  scale_x_continuous(breaks = c(2017, 2019, 2021, 2023)) +
  labs(x = "Window (3 January - 11 August)",
       y = "Coefficient on change in pressure\n(pp per point)",
       colour = NULL, shape = NULL,
       title = "Cross-party cosponsorship (Y^C): event study by specification",
       caption = "Reference window: 2021. 95% CIs, SE clustered by state. NC and PA excluded; balanced panel.") +
  theme_bw() +
  theme(legend.position = "bottom")
print(p_comp)
ggsave("event_study_yc_specs.png", p_comp, width = 8, height = 4.5, dpi = 300)
ggsave("event_study_yc_specs.pdf", p_comp, width = 8, height = 4.5)


## Combined event-study figure: Y^V (baseline) and Y^C (three specifications)
es_specs <- c("Linear safety controls", "Flexible safety controls", "Flexible safety + ideology")
es_all <- bind_rows(
  es_coefs(m_es_yv,      "Cross-party voting (Y^V)")        |> mutate(spec = es_specs[1]),
  es_coefs(m_es_yc,      "Cross-party cosponsorship (Y^C)") |> mutate(spec = es_specs[1]),
  es_coefs(m_es_yc_flex, "Cross-party cosponsorship (Y^C)") |> mutate(spec = es_specs[2]),
  es_coefs(m_es_yc_ideo, "Cross-party cosponsorship (Y^C)") |> mutate(spec = es_specs[3])
)
es_all <- bind_rows(es_all,
                    distinct(es_all, outcome, spec) |> mutate(period = 2021, beta = 0, lo = 0, hi = 0)) |>
  mutate(spec    = factor(spec, levels = es_specs),
         outcome = factor(outcome, levels = c("Cross-party voting (Y^V)", "Cross-party cosponsorship (Y^C)")))

p_es_all <- ggplot(es_all, aes(x = period, y = beta, colour = spec, shape = spec)) +
  geom_hline(yintercept = 0, linetype = "dashed", colour = "grey40") +
  geom_vline(xintercept = 2022, linetype = "dotted", colour = "grey40") +
  geom_errorbar(aes(ymin = lo, ymax = hi), width = 0.3, position = position_dodge(width = 0.8)) +
  geom_point(size = 2.3, position = position_dodge(width = 0.8)) +
  facet_wrap(~ outcome, scales = "free_y") +
  scale_x_continuous(breaks = c(2017, 2019, 2021, 2023)) +
  scale_colour_manual(values = c("black", "grey55", "darkorange3")) +
  labs(x = "Window (3 January - 11 August)", y = "Coefficient on change in pressure\n(pp per point)",
       colour = NULL, shape = NULL) +
  theme_bw() +
  theme(legend.position = "bottom")
print(p_es_all)
ggsave("event_study_all.pdf", p_es_all, width = 9, height = 4.2)


# Have to run the version 2 code first to get the data we use in the namespace

## ------------------------------------------------------------------------------------------------------
#| echo: false
rm(list=setdiff(ls(), "data"))


## ------------------------------------------------------------------------------------------------------
#| output: false
library(dplyr)
library(readr)    # read .csv files
library(jsonlite) # json manipulation
library(stringr)  # string manipulation
library(ggplot2)  # graphing
library(ragg)       # dependency
library(ggdist)   # graphing


## ------------------------------------------------------------------------------------------------------

read.csv('kos_data.csv', header=TRUE, sep=',') |> head() |> print()


## ------------------------------------------------------------------------------------------------------
#| warning: false
kos_data <- read.csv('kos_data.csv', header=TRUE, sep=',', skip=1)
# Use political predecessors; geographic predecessors are not used.
# KOS's incumbent and party labels need not describe the member in our row.
kos_data <- data.frame(district_old = kos_data$District.1,
                       district_new = kos_data$District,
                       biden_old = kos_data$Biden.1,
                       biden_new = kos_data$Biden,
                       trump_old = kos_data$Trump.1,
                       trump_new = kos_data$Trump)

# KOS uses "---" for missing districts/vote shares. Keep those rows.
kos_data$district_old[kos_data$district_old == "---"] <- NA_character_
kos_data$biden_old <- suppressWarnings(as.numeric(kos_data$biden_old))
kos_data$trump_old <- suppressWarnings(as.numeric(kos_data$trump_old))
kos_data$biden_new <- suppressWarnings(as.numeric(kos_data$biden_new))
kos_data$trump_new <- suppressWarnings(as.numeric(kos_data$trump_new))

# One row per political predecessor. In the supplied KOS file, WV-03 occurs
# twice: prefer the row with observed new-district votes over the empty row.
# Stop if a predecessor has multiple successors with observed vote shares.
kos_old_observed <- kos_data |>
  filter(!is.na(district_old), !is.na(biden_new), !is.na(trump_new))
stopifnot(!anyDuplicated(kos_old_observed$district_old))
kos_old <- kos_data |>
  filter(!is.na(district_old)) |>
  arrange(is.na(biden_new) | is.na(trump_new)) |>
  distinct(district_old, .keep_all = TRUE)
stopifnot(!anyDuplicated(kos_data$district_new))


## ------------------------------------------------------------------------------------------------------
# Use the Voteview member files already needed below. Unlike matching KOS
# incumbent names, these give IDs and districts for each Congress separately.
# The Congress.gov API and the name-matching filter are no longer needed.
linking_data_all <- rbind(read.csv('https://voteview.com/static/data/out/members/H117_members.csv'),
                      read.csv('https://voteview.com/static/data/out/members/H118_members.csv'))
linking_data_all <- linking_data_all |>
  filter(chamber == "House", !is.na(bioguide_id), bioguide_id != "")

# Keep representatives from the 50 states, as in the original state lookup.
# Names in incumbent use Voteview's surname-first format for all member types.
member_data_all <- linking_data_all |>
  filter(state_abbrev %in% state.abb) |>
  transmute(
    congress,
    bioguideId = bioguide_id,
    incumbent = bioname,
    party = case_when(party_code == 100 ~ "(D)",
                      party_code == 200 ~ "(R)",
                      TRUE ~ NA_character_),
    state = state_abbrev,
    # Montana was at-large in the 117th Congress but had two seats in the 118th.
    district = if_else(state_abbrev %in% c("AK", "DE", "ND", "SD", "VT", "WY") |
                         (state_abbrev == "MT" & congress == 117),
                       "AL", str_pad(district_code, 2, side = "left", pad = "0"))
  ) |>
  mutate(district = paste0(state, "-", district)) |>
  distinct(congress, bioguideId, .keep_all = TRUE)

members_117 <- member_data_all |> filter(congress == 117)
members_118 <- member_data_all |> filter(congress == 118)

# Membership types refer to service anywhere in each Congress, not just the
# Jan-Aug outcome windows. Type 3 also includes members returning after a gap.
member_types <- member_data_all |>
  group_by(bioguideId) |>
  summarise(in_117 = any(congress == 117),
            in_118 = any(congress == 118), .groups = "drop") |>
  mutate(type = case_when(in_117 & in_118 ~ 2L,
                          in_117 ~ 1L,
                          TRUE ~ 3L))
print(count(member_types, type))


## ------------------------------------------------------------------------------------------------------
# Types 1 and 2: use the member's actual 117th district, and attach its KOS
# political successor as in the original code. Keep members without a match.
data_all_117 <- members_117 |>
  rename(district_old = district) |>
  left_join(kos_old, by = "district_old")

# Type 3: use the 118th district to find its KOS political predecessor.
# A newly created district with no political predecessor has district_old = NA.
data_all_118_new <- members_118 |>
  anti_join(members_117, by = "bioguideId") |>
  rename(district_new = district) |>
  left_join(kos_data, by = "district_new")

data_all <- bind_rows(data_all_117, data_all_118_new)

# Preserve the original competition definitions, now using each member's party.
# For types 1/2 this is the 117th party; for type 3 it is the 118th party.
data_all$dem2p_old <- 100 * data_all$biden_old / (data_all$biden_old + data_all$trump_old)
data_all$dem2p_new <- 100 * data_all$biden_new / (data_all$biden_new + data_all$trump_new)
data_all$compet_old <- ifelse(data_all$party == "(D)", 50 - data_all$dem2p_old, data_all$dem2p_old - 50)
data_all$compet_new <- ifelse(data_all$party == "(D)", 50 - data_all$dem2p_new, data_all$dem2p_new - 50)
data_all$change_compet <- data_all$compet_new - data_all$compet_old

data_all <- subset(data_all, select = c(incumbent, bioguideId, party, district_old,
                                compet_old, change_compet, state))

# Check that district matching neither dropped nor duplicated any members.
stopifnot(!anyDuplicated(data_all$bioguideId),
          setequal(data_all$bioguideId, member_types$bioguideId))
# The supplied KOS file has no WV-01 political-predecessor entry; such members
# remain in data_all with their actual old district and missing competition values.
print(data_all |> filter(is.na(compet_old) | is.na(change_compet)) |>
        select(bioguideId, incumbent, district_old, compet_old, change_compet))


## ------------------------------------------------------------------------------------------------------
#| output: false
voting_data_117 <- read_csv('https://voteview.com/static/data/out/votes/H117_votes.csv')
voting_data_118 <- read_csv('https://voteview.com/static/data/out/votes/H118_votes.csv')
voting_data <- rbind(voting_data_117, voting_data_118)

# Don't need these anymore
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
date_data_all_117 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H117_rollcalls.json') |>
  as.data.frame()
date_data_all_118 <- fromJSON('https://voteview.com/static/data/out/rollcalls/H118_rollcalls.json') |>
  as.data.frame()
date_data_all <- rbind(date_data_all_117, date_data_all_118)

# Don't need these anymore
rm(list='date_data_all_117')
rm(list='date_data_all_118')

# Make the data_allset smaller
date_data_all <- subset(date_data_all, select = c(congress,
                                          rollnumber,
                                          date,
                                          bill_number,
                                          vote_question))


## ------------------------------------------------------------------------------------------------------
voting_data <- merge(voting_data, date_data_all, by=c('congress', 'rollnumber'))
voting_data <- subset(voting_data, select = c(icpsr, congress, rollnumber,
                                              bill_number, date,
                                              binary_cast_code))
head(voting_data) |> print()


## ------------------------------------------------------------------------------------------------------
# Reuse the member files loaded above. Keep the Congress in the voting key,
# so the member's party is taken from the same Congress as the vote.
linking_data_all <- linking_data_all |>
  select(congress, bioguide_id, icpsr, bioname, party_code) |>
  distinct(congress, icpsr, .keep_all = TRUE)
linking_data_all$party_code[linking_data_all$party_code == 100] <- "Democrat"
linking_data_all$party_code[linking_data_all$party_code == 200] <- "Republican"

# Merge the data_all
voting_data <- merge(voting_data, linking_data_all, by=c('congress', 'icpsr'))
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

rollcall_classification <- date_data_all |>
  as_tibble() |>
  mutate(
    bill_id = str_remove_all(str_to_upper(coalesce(bill_number, "")),
                             "[^A-Z0-9]"),
    question = str_squish(str_to_lower(coalesce(vote_question, ""))),
    is_substantive =
      str_detect(bill_id, "^(HR|S|HJRES|SJRES)[0-9]+$") &
      str_detect(question, substantive_question_pattern)
  )

# One metadata_all record per roll call; roll numbers restart each Congress.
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
#| include: false
# Preserve the filtered sample for the sensitivity graph below.
voting_data_tmp <- voting_data


## ------------------------------------------------------------------------------------------------------
# Voted with own party's majority
voting_data$unity_vote <- !xor(voting_data$binary_cast_code, voting_data$unity)
# Y^V: voted with the other party's majority (equivalent on party-unity votes)
voting_data$with_other <- !voting_data$unity_vote

# Observation windows: 3 Jan - 11 Aug 2021 (before the Census release on
# 12 Aug 2021) and the same dates in 2023
voting_data$date <- as.Date(voting_data$date)
voting_data$period <- NA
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
#| echo: false
# Build a vector quantifying how many members of each party vote in unity when
# changing the definition of unity
SAMPLES <- seq(0.50, 1.00, by=0.005)
df <- data.frame(party_unity_minimum=numeric(0),
                 congress=numeric(0),
                 party=character(0),
                 unity=numeric(0))


for(i in seq_along(SAMPLES)) {
  PARTY_UNITY_MINIMUM <- SAMPLES[i]

  # Re-construct the voting data_all
  voting_data_i <- voting_data_tmp |>
    # calculate mean number of yes votes by party for each rollnumber
    group_by(congress, rollnumber, party_code) |>
    mutate(mean_votes_yes = mean(binary_cast_code)) |>
    ungroup() |>
    # if the mean number of votes is greater than `PARTY_UNITY_MINIMUM`, it
    # means that they voted in unison (`unity`)
    mutate(unity = `>=`(mean_votes_yes, PARTY_UNITY_MINIMUM)) |>
    mutate(unity_vote = !xor(binary_cast_code, unity)) |>
    # Count how many unity votes there are total, for all rollnumbers
    group_by(congress, party_code) |>
    summarize(num_unity = sum(unity_vote),
              .groups = 'drop')

  df <- rbind(df, voting_data_i)

  paste0('Finished ', i, ' of ', length(SAMPLES))
}

df <- cbind(party_unity_minimum = rep(SAMPLES, each=4), df)


## ------------------------------------------------------------------------------------------------------
#| echo: false
#| title: Number of Members that Voted in Unity
p <- ggplot(df, aes(x=party_unity_minimum, y=num_unity, color=party_code)) +
  facet_grid(rows = vars(congress)) +
  geom_line() +
  scale_color_manual(values = c(Democrat = "blue", Republican = "red")) +
  labs(x = "PARTY_UNITY_MINIMUM",
       y = "Number of votes\n(total, for all rollnumbers)",
       title = "Number of Members that Voted in Unity") +
  coord_cartesian(ylim=c(0, NA)) +
  scale_x_continuous(labels = scales::label_percent()) +
  scale_y_continuous(labels = scales::label_comma()) +
  theme_bw()
print(p)
#ggsave("unity.pdf", width=8, height=4.5, dpi=300)


## ------------------------------------------------------------------------------------------------------
#| output: false
# One row per member: values in 2021 and 2023, and the change
yv_2021 <- yv |> filter(period == 2021) |>
  select(bioguideId = bioguide_id, yv_2021 = yv, n_2021 = n_votes)
yv_2023 <- yv |> filter(period == 2023) |>
  select(bioguideId = bioguide_id, yv_2023 = yv, n_2023 = n_votes)
yv_wide <- full_join(yv_2021, yv_2023, by = "bioguideId")   # either window is sufficient
yv_wide$dY <- yv_wide$yv_2023 - yv_wide$yv_2021




## ------------------------------------------------------------------------------------------------------
data_all <- left_join(data_all, yv_wide, by = 'bioguideId')
# Counts are zero if the member served in that Congress but cast no eligible
# votes in the window; they stay NA if the member did not serve in that Congress.
# A vote share remains NA when there were no eligible votes.
data_all$n_2021[is.na(data_all$n_2021) & data_all$bioguideId %in% members_117$bioguideId] <- 0L
data_all$n_2023[is.na(data_all$n_2023) & data_all$bioguideId %in% members_118$bioguideId] <- 0L
head(data_all) |> print()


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
chair_117 <- data_all$bioguideId %in% chairs_117
chair_118 <- data_all$bioguideId %in% chairs_118

# Convert the TRUE/FALSE comparisons into 1/0 dummy variables
data_all$gained_chair <- as.integer(!chair_117 & chair_118)
data_all$lost_chair <- as.integer(chair_117 & !chair_118)


## ------------------------------------------------------------------------------------------------------
data_all |>
  filter(gained_chair == 1 | lost_chair == 1) |>
  select(incumbent, bioguideId, party, gained_chair, lost_chair) |>
  print()


## ------------------------------------------------------------------------------------------------------
head(data_all) |> print()




## ------------------------------------------------------------------------------------------------------
# COSPONSORSHIP OUTCOME (Y^C)
# Y^C = % of a member's cosponsorships of hr + hjres that went to bills sponsored
# by the other party. Each cosponsorship is dated by its sign-on date
# (sponsorshipDate); withdrawn cosponsorships are excluded. Same windows as Y^V:
# 3 Jan - 11 Aug 2021 and 3 Jan - 11 Aug 2023.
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

# Checks on the raw data_all
print(count(cosponsorships, congress, bill_type))
cat("Withdrawn cosponsorships:", sum(!is.na(cosponsorships$withdrawn_date)), "\n")

## ------------------------------------------------------------------------------------------------------
# Keep sample members, D/R sponsors and cosponsors, non-withdrawn cosponsorships
# signed within the two windows
cosp <- cosponsorships |>
  filter(is.na(withdrawn_date),
         sponsor_party %in% c("D", "R"),
         cosponsor_party %in% c("D", "R"),
         bioguideId %in% data_all$bioguideId) |>
  mutate(
    period = case_when(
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
    yc         = if (sum(main) > 0) 100 * sum(cross_party & main) / sum(main) else NA_real_,
    n_cosp     = sum(main),                                  # number of hr + hjres cosponsorships
    yc_all     = 100 * mean(cross_party),                    # robustness: + hres + hconres
    n_cosp_all = n(),
    .groups = "drop"
  )

yc_2021 <- yc |> filter(period == 2021) |>
  select(bioguideId, yc_2021 = yc, n_cosp_2021 = n_cosp, yc_all_2021 = yc_all)
yc_2023 <- yc |> filter(period == 2023) |>
  select(bioguideId, yc_2023 = yc, n_cosp_2023 = n_cosp, yc_all_2023 = yc_all)

# Keep the complete member roster. Y^C is NA when there are no eligible
# cosponsorships; counts are zero for members who served in that Congress.
data_all <- data_all |>
  select(-any_of(c("yc_2021", "n_cosp_2021", "yc_all_2021", "yc_2023", "n_cosp_2023",
                   "yc_all_2023", "dYc", "dYc_all"))) |>   # avoids duplicates if the block is re-run
  left_join(full_join(yc_2021, yc_2023, by = "bioguideId"), by = "bioguideId") |>
  mutate(dYc     = yc_2023 - yc_2021,
         dYc_all = yc_all_2023 - yc_all_2021)

data_all$n_cosp_2021[is.na(data_all$n_cosp_2021) & data_all$bioguideId %in% members_117$bioguideId] <- 0L
data_all$n_cosp_2023[is.na(data_all$n_cosp_2023) & data_all$bioguideId %in% members_118$bioguideId] <- 0L

cat("Members with Y^C in both windows:", sum(!is.na(data_all$dYc)), "of", nrow(data_all), "\n")
print(summary(data_all[, c("yc_2021", "yc_2023", "dYc", "n_cosp_2021", "n_cosp_2023")]))



# Create the last two requested columns before exporting the complete data_all.
# na.rm is needed because some KOS predecessor measures are unavailable.
data_all$rep <- as.integer(data_all$party == "(R)")
data_all$compet_old_c <- data_all$compet_old - mean(data_all$compet_old, na.rm = TRUE)

final_columns <- c(
  "bioguideId", "incumbent", "party", "district_old", "compet_old", "change_compet",
  "state", "yv_2021", "n_2021", "yv_2023", "n_2023", "dY",
  "gained_chair", "lost_chair", "yc_2021", "n_cosp_2021", "yc_all_2021", "yc_2023",
  "n_cosp_2023", "yc_all_2023", "dYc", "dYc_all", "rep", "compet_old_c"
)
data_all <- data_all |> select(all_of(final_columns)) |> arrange(bioguideId)
stopifnot(identical(names(data_all), final_columns),
          !anyDuplicated(data_all$bioguideId),
          setequal(data_all$bioguideId, member_types$bioguideId))
print(colnames(data_all))
write_csv(data_all, "analysis_data_all.csv")




## ------------------------------------------------------------------------------------------------------
## DIFF-IN-DIFF (first differences): change 2021 -> 2023 regressed on dM,
## party indicator and chair indicators; SE clustered by state

library(fixest)
# Preserve the incumbent focus of the regressions. The full data_all object above
# still includes all three types; each model also omits its missing variables.
data_all_both <- data_all |>
  filter(bioguideId %in% member_types$bioguideId[member_types$type == 2L])

# Average outcomes by party (the majority switch moves the parties in opposite directions)
aggregate(cbind(yv_2021, yv_2023, dY, yc_2021, yc_2023, dYc) ~ party, data = data_all_both, FUN = mean)

# Balance check: does the change in competitive pressure (dM) depend on members'
# pre-redistricting characteristics? Regress dM on 2021 outcomes (yv_2021, yc_2021),
# 2021 competitive pressure (compet_old) and party.
# Result (Y^V version): no relation with yv_2021; higher baseline pressure ->
# smaller increase in pressure.

m_bal <- feols(change_compet ~ yv_2021 + yc_2021 + compet_old + rep,
               data = data_all_both, cluster = ~state)
summary(m_bal)

with(data_all_both, tapply(change_compet, cut(compet_old, c(-Inf, -20, -10, -5, Inf)), mean))
with(data_all_both, table(cut(compet_old, c(-Inf, -20, -10, -5, Inf))))
with(data_all_both, tapply(change_compet, cut(compet_old, seq(-50, 50, 10)), mean))

# Main regressions
# Y^V: votes with the other party's majority (substantive party-unity roll calls)
m_yv <- feols(dY ~ change_compet + rep + lost_chair + gained_chair,
                data = data_all_both, cluster = ~state)
# Y^C: cosponsorships of the other party's hr + hjres bills
m_yc <- feols(dYc ~ change_compet + rep + lost_chair + gained_chair,
              data = data_all_both, cluster = ~state)
# Y^C robustness: also hres + hconres
m_yc_all <- feols(dYc_all ~ change_compet + rep + lost_chair + gained_chair,
                  data = data_all_both, cluster = ~state)
etable(m_yv, m_yc, m_yc_all)



# Robustness: controlling for baseline competitive pressure (compet_old = M_2021),
# since the balance check shows dM is correlated with it.

# compet_old_c was created above so it is also present in analysis_data_all.csv.



m_yv_ctrl <- feols(dY ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data_all_both, cluster = ~state)
m_yc_ctrl <- feols(dYc ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data_all_both, cluster = ~state)
etable(m_yv, m_yv_ctrl, m_yc, m_yc_ctrl)

## ------------------------------------------------------------------------------------------------------
## Balance checks
# In order for this to work you need to run the old v2 file before this to have
# the `data` dataframe in your global environment

# Drop the following because they don't have good data since they served
# outside of our observations period (Jan--Aug of 2021 and 2023)
data_all[is.na(data_all$yv_2021) & is.na(data_all$yv_2023), ] |> head()
data_all <- data_all |> filter_out(is.na(yv_2021), is.na(yv_2023))

# Drop the following because they have no political successor or political
# predecessor districts
data_all[data_all$change_compet |> is.na(), ] |> head()
data_all <- data_all |> filter_out(is.na(change_compet))

# Define a new dummy variable for finding those that we dropped from the initial
# analysis
data_all$kept <- ifelse(data_all$bioguideId %in% data$bioguideId, 1, 0)
# Define a new dummy variable to see if the representative was in 117th/118th

# Labels in tables (console and .tex exports) follow the paper's notation.
# compet_old_c is centered on all members here, so it is labelled M_{i,2021}
# (centered) rather than tilde M_i; the slope is unaffected by centering.
setFixest_dict(c(
  change_compet = "$\\Delta M_i$",
  rep           = "Republican",
  compet_old_c  = "$\\tilde{M}_{i}$",
  lost_chair    = "Lost chair",
  gained_chair  = "Gained chair",
  kept          = "Kept in sample",
  dY            = "$\\Delta Y^V$",
  dYc           = "$\\Delta Y^C$",
  dYc_all       = "$\\Delta Y^C$ (all measures)"
))

# Are we able to predict if a member is excluded or not? linprob
ols_kept <- feols(kept ~ change_compet + rep + change_compet*rep,
              data = data_all, cluster = ~state)
ols_kept_ctrl <- feols(kept ~ change_compet + rep + change_compet*rep + compet_old_c + compet_old_c*rep,
              data = data_all, cluster = ~state)
summary(ols_kept)
# Are we able to predict if a member is excluded or not? logit
logit_kept <- feglm(kept ~ change_compet + rep + change_compet*rep,
                  data = data_all, family='binomial')
logit_kept_ctrl <- feglm(kept ~ change_compet + rep + change_compet*rep + compet_old_c + compet_old_c*rep,
                  data = data_all, family='binomial')
summary(logit_kept)
etable(ols_kept, ols_kept_ctrl, logit_kept, logit_kept_ctrl)
etable(ols_kept, ols_kept_ctrl, logit_kept, logit_kept_ctrl, tex=TRUE, file='balance_figs/prob_models.tex')

# Distribution of independent variable
ggplot(data, aes(x=change_compet)) +
  stat_halfeye() +
  geom_boxplot(width=0.25) +
  stat_dots(side='right', slab_color="black", slab_linewidth=0.1, slab_fill=NA) +
  labs(x = expression(Delta*M[i]), y = NULL) +
  theme(axis.text.y = element_blank(), axis.ticks.y = element_blank())
ggsave('balance_figs/balance1.pdf', width=8, height=4.5)

ggplot(data, aes(x=change_compet)) +
  geom_histogram()
ggsave('balance_figs/balance2.pdf', width=8, height=4.5)



## Outliers
# Results without outliers (boxplot)
outliers <- boxplot.stats(data$change_compet)$out
data_outlierless <- data |> filter_out(change_compet %in% outliers)
cat("Members removed as outliers:", nrow(data) - nrow(data_outlierless), "\n")
# Main regressions
# Y^V: votes with the other party's majority (substantive party-unity roll calls)
m_o_yv <- feols(dY ~ change_compet + rep + lost_chair + gained_chair,
                data = data_outlierless, cluster = ~state)
m_o_yc <- feols(dYc ~ change_compet + rep + lost_chair + gained_chair,
              data = data_outlierless, cluster = ~state)
m_o_yv_ctrl <- feols(dY ~ change_compet + compet_old_c*rep + lost_chair + gained_chair + compet_old_c + compet_old_c*rep,
                   data = data_outlierless, cluster = ~state)
m_o_yc_ctrl <- feols(dYc ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data_outlierless, cluster = ~state)
etable(m_o_yv, m_o_yv_ctrl, m_o_yc, m_o_yc_ctrl)
etable(m_o_yv, m_o_yv_ctrl, m_o_yc, m_o_yc_ctrl, tex=TRUE, file='balance_figs/outlierless1.tex')

# Results without outliers (IQR)
outliers <- quantile(data$change_compet, c(0.25, 0.50, 0.75))
data_outlierless <- data |> filter(change_compet > head(outliers, 1),
                                   change_compet < tail(outliers, 1))
cat("Members removed as outliers:", nrow(data) - nrow(data_outlierless), "\n")

# Main regressions
# Y^V: votes with the other party's majority (substantive party-unity roll calls)
m_o_yv <- feols(dY ~ change_compet + rep + lost_chair + gained_chair,
                data = data_outlierless, cluster = ~state)
m_o_yc <- feols(dYc ~ change_compet + rep + lost_chair + gained_chair,
              data = data_outlierless, cluster = ~state)
m_o_yv_ctrl <- feols(dY ~ change_compet + compet_old_c*rep + lost_chair + gained_chair + compet_old_c + compet_old_c*rep,
                   data = data_outlierless, cluster = ~state)
m_o_yc_ctrl <- feols(dYc ~ change_compet + compet_old_c*rep + lost_chair + gained_chair,
                   data = data_outlierless, cluster = ~state)
etable(m_o_yv, m_o_yv_ctrl, m_o_yc, m_o_yc_ctrl)
etable(m_o_yv, m_o_yv_ctrl, m_o_yc, m_o_yc_ctrl, tex=TRUE, file='balance_figs/outlierless2.tex')

# Distribution of change_compet by dropped vs. non-dropped
ggplot(data_all, aes(x=change_compet, y=factor(kept))) +
  stat_halfeye() +
  geom_boxplot(width=0.25) +
  stat_dots(slab_color="black", slab_linewidth=0.1, slab_fill=NA) +
  scale_y_discrete(labels = c(
    paste0('kept\n(', sum(data_all$kept == '1'), ')'),
    paste0('dropped\n(', sum(data_all$kept == '0'), ')')
  ) |> rev()
  ) +
  labs(x = expression(Delta*M[i]), y = NULL) +
  guides(fill = "none")

ggsave('balance_figs/dropped1.pdf', device=grDevices::cairo_pdf, width=8, height=4.5)

# Separated by party
ggplot(data_all, aes(x=change_compet, y=interaction(party, kept, sep='-'))) +
  stat_halfeye(
    adjust = 0.5,
    .width = 0,
    point_color = NA
  ) +
  geom_boxplot(
    width = 0.12,
    outlier.color = NA,
    alpha = 0.5) +
  stat_dots(side='right', slab_color="black", slab_linewidth=0.1, slab_fill=NA) +
  scale_y_discrete(labels=c(
    paste0('(R)-kept\n(', sum( data_all$party == '(R)' & data_all$kept == '1'), ')' ),
    paste0('(D)-kept\n(', sum( data_all$party == '(D)' & data_all$kept == '1'), ')' ),
    paste0('(R)-dropped\n(', sum( data_all$party == '(R)' & data_all$kept == '0'), ')' ),
    paste0('(D)-dropped\n(', sum( data_all$party == '(D)' & data_all$kept == '0'), ')' )
  ) |> rev()
  ) +
  labs(x = expression(Delta*M[i]), y = NULL, fill = "Party")
ggsave('balance_figs/dropped2.pdf', device=grDevices::cairo_pdf, width=8, height=4.5)

# MAP DATA!!!
# Count dropped members by state
state_counts <- data_all |>
  group_by(state) |>
  summarize(n_total = n(),
            n_dropped = sum(kept == 0),
            share_dropped = n_dropped/n_total) |>
  # Match each abbreviation to its own state name (group_by sorts by
  # abbreviation, state.abb is sorted by name, so assigning by position is wrong)
  mutate(region = tolower(state.name[match(state, state.abb)]))

# Join counts to state boundaries
state_counts <- map_data("state") |>
  left_join(state_counts, by = "region")

ggplot(state_counts, aes(long, lat, group = group)) +
  geom_polygon(
    aes(fill = share_dropped),
    color = "white",
    linewidth = 0.25
  ) +
  scale_fill_continuous(labels = scales::label_percent()) +
  theme_void() +
  theme(legend.position = "bottom")
ggsave('balance_figs/map.pdf', device=grDevices::cairo_pdf, width=8, height=4.5)


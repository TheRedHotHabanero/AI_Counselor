# AI Counselor: integrated final analysis
# Run from this directory: Rscript analysis.R
# Input is the already-cleaned data/final_data.csv (202 respondents).
# The raw-data cleaning block is retained for reference but is not executed.
# Generated files go to output/ and may contain sensitive survey data.
# See README.md for installation, limitations and data protection.

required <- c("tidyverse", "broom", "MASS")
missing <- required[!vapply(required, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Missing R packages: ", paste(missing, collapse = ", "),
                          ". Install them as described in README.md.")
if (!file.exists(file.path("data", "final_data.csv")))
  stop("Run from the final directory and provide data/final_data.csv; see README.md.")
dir.create("output", showWarnings = FALSE, recursive = TRUE)
# Jitter changes plot coordinates randomly, but does not change model estimates.
set.seed(2026)
# Keep automatically printed plots out of the source directory.
options(device = function(...) {
  if (capabilities("cairo")) {
    grDevices::cairo_pdf(file.path("output", "plots.pdf"), ...)
  } else {
    grDevices::pdf(file.path("output", "plots.pdf"), ...)
  }
})

# ==============================================================================
# PART 1 - QUANTITATIVE ANALYSIS (scripts 1 to 7)
# ==============================================================================


# ##############################################################################
# SCRIPT 1 - DATA CLEANING (archived; not run on the cleaned input)
# Reads the raw questionnaire, cleans it and saves survey_final_clean.csv.
# ##############################################################################

# ==============================================================================
# DATA CLEANING (script 1 of the set) ----
# ==============================================================================
# This is the group's cleaning script (base R), kept exactly as it was written.
# Run it first: it creates survey_final_clean.csv, which the other scripts read.
#
# Goal: turn the raw export of the questionnaire into one tidy table and save
# it as survey_final_clean.csv, the reference file of the group. The raw file
# has typos, free-text answers and answers that cannot be used.
#
#   1.1 Import and rename the columns
#   1.2 Age and out-of-target respondents
#   1.3 "Prefer not to say" and blank cells become NA
#   1.4 Employment and text harmonisation
#   1.5 Support network
#   1.6 Barriers to therapy
#   1.7 Situations where AI was used
#   1.8 Reaction to a personal dilemma
#   1.9 Checks and save
#
## 1.1 Import and rename the columns ----

if (FALSE) { # The original raw export is not included; do not clean twice.
# Clean from all list and variables 
# remove every object from memory, so that the script starts from zero
rm(list =ls(all=TRUE))

# The working directory is the folder where R looks for files and saves them.
# Setwd("working directory")
# CHANGE THIS PATH to the folder on your computer that holds
# AI_Counselor_pulito.csv. The path below is the author's own: on another
# computer this line gives an error. (In RStudio you can also use
# Session > Set Working Directory > Choose Directory.)
# Original author-specific setwd removed.

# ggplot2 = plots, dplyr = data tables, tidyverse = the whole bundle of packages
# Load packages
library(ggplot2)
library(dplyr)
library(tidyverse)

# read the raw questionnaire file into a data frame called AI_Counselor
AI_Counselor <- read.csv("AI_Counselor_pulito.csv")
# open the table in a window, to look at it
view(AI_Counselor)

# Variables with multiple choice:
# Parents.education, Personal.support.network, Access.barriers.MHP, 
# Which.function.use.AI, AI.decision.role

# The 28 questions get short names. colnames() sets the names BY POSITION: the
# first name goes to the first question, and so on, so the order must not change.
# The columns are renamed by position, using the function colnames()
glimpse(AI_Counselor) # See current columns names
# (some names contain typos such as "fraquency"; they are kept on purpose,
# because every later line uses the same spelling)
colnames(AI_Counselor)<- c("Chronological.information", "Consent", 
                           "Nationality", "Main.occupation", "Gender",
                           "Year.of.birth", "Parents.education", 
                           "Personal.perception.of.social.status",
                           "AI.usage.fraquency", "Support.talk.fraquency.noAI",
                           "Personal.support.network", "Session.mental.health.profess",                            "Access.barrier.to.MHP", "MHP.budget.affordability",
                           "AI.used.for.emotional.support", 
                           "Frequency.AI.used.for.emotional.support",
                           "Which.situation.used.AI", 
                           "Perception.helpful.AI.support", "Prefer.AI.over.people",
                           "Regular.AI.coping", "No.judgment.AI.advice",
                           "AI.pleasing.bias", "AI.perceived.objectivity",
                           "Concerns.AI.privacy", "Unsafe.AI.risks",
                           "AI.decision.role", "Post.AI.human.sharing",
                           "Personal.dilemma.reaction") 
glimpse(AI_Counselor) # See new columns names

# Save a copy of the data with the new column names, before any cleaning
# Export the dataset in CSV 
library(readr)
write_csv(AI_Counselor, "survey_cleaned.csv")

# number of rows and of columns of the table
nrow(AI_Counselor) # Check rows and columns total number 
ncol(AI_Counselor)


## 1.2 Age and out-of-target respondents ----
# --- AGE AND OUT-OF-TARGET(remove those born before 1997) ---
# Keep only those born in 1997 or later 
# filter() keeps only the rows that satisfy the condition (this removes 2 people,
# leaving 202); mutate() creates the new column Age. |> means "and then".
AI_Counselor <- AI_Counselor |>
  filter(Year.of.birth >= 1997) |>
  mutate(Age = 2026 - Year.of.birth) # Create the new column with the age
nrow(AI_Counselor)


## 1.3 "Prefer not to say" and blank cells become NA ----
# NA is how R writes a missing answer. [ ] selects cells: here, all the cells
# of the table that are equal to "" (or to "Prefer not to say"), which get NA.
# --- "PREFER NOT TO SAY" AND BLANK SPACES -> NA ---
# Replace empty cells "" with NA 
AI_Counselor[AI_Counselor == ""] <- NA 
# Replace "Prefer not to say" with NA 
AI_Counselor[AI_Counselor == "Prefer not to say"] <- NA 


## 1.4 Employment and text harmonisation ----
# --- EMPLOYMENT AND TEXT HARMONIZATION ---
#  1. Businessman -> Employed  
AI_Counselor$Main.occupation[AI_Counselor$Main.occupation == "Businessman"] <- "Employed"
# 2. Change "in the past 12 months" to "over the past year" in the 3 relevant columns 
# gsub("old", "new", x) replaces a piece of text with another in a column
# (same text in the three questions, written in the same way)
AI_Counselor$Which.situation.used.AI <- gsub("in the past 12 months", "over the past year", AI_Counselor$Which.situation.used.AI)
AI_Counselor$AI.decision.role <- gsub("in the past 12 months", "over the past year", AI_Counselor$AI.decision.role) 
AI_Counselor$Post.AI.human.sharing <- gsub("in the past 12 months", "over the past year", AI_Counselor$Post.AI.human.sharing) 

# df is a shorter name for the same table
df <- AI_Counselor # Renaming the dataset for convenience


## 1.5 Support network ----
# ---CLEANING UP THE SUPPORT NETWORK --- 
# 1. Correct the typo "Artifical Intellligence"
df$Personal.support.network <- gsub("Artifical Intellligence", "Artificial Intelligence", df$Personal.support.network)
# 2. Correct the typo "Mental health professional (therapist, psychologist, counsellor)
# fixed = TRUE: the text is matched exactly, with no special meaning of the
# brackets and other symbols
df$Personal.support.network <- gsub("Mental health professional (therapist, psychologist, counsellor)", 
                                    "Mental health professional", df$Personal.support.network, fixed = TRUE)
# 2. Recode Colleagues -> Friends and My brother -> Family
df$Personal.support.network <- gsub("Colleagues", "Friends", df$Personal.support.network) 
df$Personal.support.network <- gsub("My brother", "Family", df$Personal.support.network) 
# 3. Clean up the response containing the invalid long text (leave only "Friends")
# grep() gives the row numbers whose answer contains that text; the next line
# uses them to replace the whole answer
long_row <- grep("When I'm faced a problem", df$Personal.support.network) 
df$Personal.support.network[long_row] <- "Friends"

# gsub() is used to replace a piece of text with another within the cells 
# of a column. It works like the "Find and replace" feature in Word or Excel, 
# but applies to the entire column at once.

# open the table, and only the changed row, to check that it worked
view(df)
view(df[long_row, ]) # Check if it worked

# an answer that cannot be used becomes NA (" " is a cell with only a space)
# 4. Transoform "All" in NA
df$Personal.support.network[df$Personal.support.network == "All"] <- NA
df$Personal.support.network[df$Personal.support.network == " "] <- NA


## 1.6 Barriers to therapy ----
# --- CLEARING BARRIERS TO THERAPY --- 
# 1. Old wording -> "None / I don’t need professional help" 
df$Access.barrier.to.MHP <- gsub("I did not feel I needed professional help during this period",                                   
                                 "None / I don’t need professional help", df$Access.barrier.to.MHP)  
# 2. Fear/Emotional cost -> Fear of judgement or social stigma
df$Access.barrier.to.MHP <- gsub("Fear/Emotional cost of commitment",                                   
                                 "Fear of judgement or social stigma", df$Access.barrier.to.MHP)  
# 3. Disorganisation -> Lack of time or availability
df$Access.barrier.to.MHP <- gsub("Disorganisation",                                                                    "Lack of time or availability", df$Access.barrier.to.MHP)
# the multiple-choice answers are written as "a;b;c"; here the wording of each
# option is made the same everywhere
# 4. Low faith in the profession -> NA
# find the answers that contain "Low faith in the profession"; length() says how
# many there are (it must be 1)
low_faith <- grep("Low faith in the profession", df$Access.barrier.to.MHP)
length(low_faith)    # must be 1
# remove that text from the answer (";?" is an optional semicolon and ".*"
# means "and everything after it"); the rest of the answer is kept
df$Access.barrier.to.MHP[low_faith] <- gsub(";?Low faith in the profession.*", "", df$Access.barrier.to.MHP[low_faith])
# 5. "I have done It in the past" -> NA 
df$Access.barrier.to.MHP[df$Access.barrier.to.MHP == "I have done It in the past"] <- NA


## 1.7 Situations where AI was used ----
# --- CLEANING UP AI USE CASES --- 
# 1. Dream_meaning -> Exploring thoughts/emotions without feeling judged
df$Which.situation.used.AI <- gsub("To show me the meaning of dreams", 
                                   "Exploring thoughts/emotions without feeling judged", df$Which.situation.used.AI)
# 2. Specific relational problem -> Seeking advice on personal relationships or conflicts
# answers that match the text are found with grep and replaced
rel_row <- grep("used chat gpt literally only once", df$Which.situation.used.AI)
df$Which.situation.used.AI[rel_row] <- "Seeking advice on personal relationships or conflicts"
# # 3. Medical advice -> NA
med_row <- grep("Medical advice:", df$Which.situation.used.AI)
df$Which.situation.used.AI[med_row] <- NA
# 4. School-related responses ("School work", "to study") -> NA
# %in% means "is one of these"
df$Which.situation.used.AI[df$Which.situation.used.AI %in% c("School work", "to study")] <- NA
# 5. Remove "For research purposes," leaving only the valid part
df$Which.situation.used.AI <- gsub(";For reserch pourpouse", "", df$Which.situation.used.AI)
# 6. Remove the contradiction where someone has indicated both "Making career..." and "I haven't used AI..."
df$Which.situation.used.AI <- gsub("Making career or academic choices;I haven’t used AI for personal matters over the past year", 
                                   "Making career or academic choices", df$Which.situation.used.AI)


## 1.8 Reaction to a personal dilemma ----
# --- A PERSONAL CLEANING DILEMMA --- 
# 1. Put invalid or mixed answers as NA
# answers that mix several options, or are not valid, cannot be assigned: NA
not_valid <- c("All above", "1,3")
df$Personal.dilemma.reaction[df$Personal.dilemma.reaction %in% not_valid] <- NA
df$Personal.dilemma.reaction[grep("A mix of them|intrusive thoughts", df$Personal.dilemma.reaction)] <- NA
df$Personal.dilemma.reaction[grep("intrusive thoughts", df$Personal.dilemma.reaction)] <- NA
# 2. Group under "Wait until the next day or until a trusted person becomes available."
# many different free-text answers mean the same thing: they are grouped
till_nextday <- grep("Firstly, think about it alone|My Brother is always available|Try to figure it out on my own|I would also talk to friends|reach for my network next day", 
                     df$Personal.dilemma.reaction)
df$Personal.dilemma.reaction[till_nextday] <- "Wait until the next day or until a trusted person becomes available."
# 3. Group into "Write down my thoughts (journaling) or handle it entirely alone."
solo_lines <- grep("Usually I would just go through it|Listen to music", df$Personal.dilemma.reaction)
df$Personal.dilemma.reaction[solo_lines] <- "Write down my thoughts (journaling) or handle it entirely alone."


## 1.9 Checks and save ----
# Compare the printed numbers with the values in the comments (202 rows,
# 166 students, 30 employed, 5 unemployed, 1 missing)
# Check everything before saving 
nrow(df)                                          # 202
table(df$Main.occupation, useNA = "ifany")        # Student 166, Employed 30, Unemployed 5, NA 1
sum(is.na(df$Which.situation.used.AI))            # pochi, non 202
grep("Low faith", df$Access.barrier.to.MHP)       # integer(0)
table(df$Personal.dilemma.reaction, useNA = "ifany")

# save the cleaned table: from now on this is the reference data of the group
write.csv(df, "survey_final_clean.csv", row.names = FALSE) # save the cleaned file
}


# ##############################################################################
# SCRIPT 2 - DATA PREPARATION FOR THE SHARED MODEL
# Reads the cleaned file and writes analysis.csv with numeric variables, 0/1 indicators and review flags. Not needed by script 5 any more (it was used by the multiple regression M1).
# ##############################################################################

# ==============================================================================
# DATA PREPARATION SCRIPT (00_prepare_data.R) - ENGLISH GUIDE COMMENTS ADDED
# ==============================================================================
# WHAT THIS SCRIPT DOES, IN PLAIN WORDS
#   It reads the cleaned questionnaire file (202 respondents, 29 columns) and
#   writes a new file, analysis.csv, with one row per respondent. The new file
#   keeps every original answer (columns that start with raw_) and adds:
#     - a respondent ID (n001, n002, ...);
#     - numeric versions of the answers (0-4 frequencies, 0-2 affordability...);
#     - 0/1 columns for the multiple-choice questions (for example bar_cost);
#     - flags that mark answers to be reviewed (contradictions, unknown text).
#   Along the way it STOPS with an error message if something unexpected
#   happens (wrong file, wrong columns, values out of range): this protects the
#   analysis from silent mistakes.
#   It never changes the input file. It is separate from the group script: it
#   uses the same cleaned data but builds its own data frame, d.
# The comments that start with "WHAT:" were added to explain each block; the
# other comments are the original ones, and the code is unchanged.
# ==============================================================================

# PURPOSE AND HOW TO RUN

# Run from the project root in a terminal: Rscript scripts/00_prepare_data.R
# Alternatively, from an R console whose working directory is the project root:
# source(file.path("scripts", "00_prepare_data.R"), encoding = "UTF-8")

# The script uses base R and the R-distributed tools package; no extra package
# installation is needed. It reads the original CSV and writes a separate CSV;
# it never edits the input!!! Running it again replaces the generated output.
#
# The output is one row per respondent. It contains source answers, derived
# variables and review flags. It can contain sensitive free text: do not commit
# it to Git or share it without the agreed safeguards.

# INPUT, OUTPUT AND FIXED SNAPSHOT
# file.path() builds portable relative paths on Windows, Linux and macOS.
# Paths are relative to the project root, not to the location of this script.
# PLEASE DO NOT USE FULL PATHS IN YOUR SCRIPTS, YOU WILL MAKE THEM NON-PORTABLE
# WHAT: the two files used. input = the cleaned data, output = the file written here.
# They are written with file.path() so they work on Windows, Mac and Linux.
input <- file.path("data", "final_data.csv")
output <- file.path("output", "analysis.csv")

# This is the MD5 checksum (a fingerprint of the file bytes) of the supplied
# snapshot. Initially it was computed in a Linux terminal from the project root with:
#   md5sum data/raw/final_data.csv
#
# IDs below depend on the original row order. Even a seemingly harmless edit,
# re-save or sort can change the file bytes; a changed order could assign an old
# ID to a different respondent. Stop instead of silently assigning misleading IDs!!!

# MD5 here detects accidental changes, not malicious tampering or authenticity.
# WHAT: the MD5 code is a "fingerprint" of the data file: if even one character of
# the file changes, the code changes. The script compares it with the code of
# the file we agreed on (it is the code of the group's cleaned file).
expected_md5 <- "dc5557ebd80f5784edf8140a3313058d"
# WHAT: stop the script with a message if the file is not where it should be.
if (!file.exists(input)) stop("Input CSV not found; run from the project root.")

# unname() removes the filename attached to the result by tools::md5sum().
# WHAT: stop if the file is not exactly the agreed one.
if (unname(tools::md5sum(input)) != expected_md5) {
  stop("Input differs from the fixed snapshot; review ID assignment before proceeding.")
}

# Read all columns as text first, avoiding automatic guesses about their types.
# Empty fields and the literal text "NA" become R's missing value NA.
# check.names = FALSE keeps the source column names unchanged during import.
# WHAT: read the data. Every column is read as text (colClasses = "character"),
# so that R does not guess types; blank cells and the text "NA" become NA (missing).
x <- read.csv(input, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
              check.names = FALSE, na.strings = c("", "NA"),
              colClasses = "character")

# L marks an integer in R. The expected dimensions describe this snapshot, not
# an eligibility target: respondents are not dropped to reach a particular N.
# WHAT: check that the table has 202 rows and 29 columns. != means "is not equal to".
if (nrow(x) != 202L || ncol(x) != 29L) stop("Unexpected input dimensions.")

# Validate names and order before assigning our portable analysis names. The
# new snapshot includes Age, calculated as 2026 minus year of birth.
# WHAT: the exact names of the 29 columns, in the expected order.
source_names <- c("Chronological.information", "Consent", "Nationality", "Main.occupation",
                  "Gender", "Year.of.birth", "Parents.education",
                  "Personal.perception.of.social.status", "AI.usage.fraquency",
                  "Support.talk.fraquency.noAI", "Personal.support.network",
                  "Session.mental.health.profess", "Access.barrier.to.MHP",
                  "MHP.budget.affordability", "AI.used.for.emotional.support",
                  "Frequency.AI.used.for.emotional.support", "Which.situation.used.AI",
                  "Perception.helpful.AI.support", "Prefer.AI.over.people", "Regular.AI.coping",
                  "No.judgment.AI.advice", "AI.pleasing.bias", "AI.perceived.objectivity",
                  "Concerns.AI.privacy", "Unsafe.AI.risks", "AI.decision.role",
                  "Post.AI.human.sharing", "Personal.dilemma.reaction", "Age")
# WHAT: stop if the names or their order are different from the list above.
if (!identical(names(x), source_names)) stop("Unexpected input column names or order.")

# Assign readable names in the fixed source column order
# WHAT: give each column a short, readable name (the first name goes to the first
# column, and so on).
names(x) <- c("submitted_at", "consent", "nationality", "occupation", "gender",
              "birth_year", "parents_education", "social_ladder", "general_ai_frequency",
              "listener_availability", "support_network", "therapy_history", "barriers",
              "affordability", "ai_support_use", "support_frequency", "situations",
              "helpfulness", "prefer_ai_over_people", "regular_ai_coping", "no_judgment",
              "pleasing_bias", "perceived_objectivity", "privacy_worry", "unsafe_risks",
              "decision_role", "post_ai_sharing", "dilemma_reaction", "approx_age")

# Retain all imported source columns under raw_* names, including free text.
# Imported missing values are NA, but answers are not otherwise recoded here.
# WHAT: put raw_ in front of every name: the original answers are kept untouched.
names(x) <- paste0("raw_", names(x))

# The n prefix distinguishes these IDs from r001... in the previous snapshot.
# They are stable only for this verified snapshot in its original row order;
# they do not assert correspondence to IDs assigned to the old data.
# d is the analysis data frame; x remains the imported source data frame.
# WHAT: build the analysis table d. sprintf("n%03d", 1:202) makes the IDs n001,
# n002, ... n202, and the original columns are added next to them.
d <- data.frame(respondent_id = sprintf("n%03d", seq_len(nrow(x))), x,
                check.names = FALSE, stringsAsFactors = FALSE)

# Helper: trim surrounding whitespace for derived values, then treat an empty
# answer as missing. It does not overwrite the corresponding raw_* column.
# WHAT: helper function clean(): removes spaces at the start and end of a text and
# turns an empty answer into NA.
clean <- function(z) { z <- trimws(z); z[is.na(z) | z == ""] <- NA_character_; z }

# Helper: match each cleaned source answer to a named mapping and return the
# corresponding code. Missing or unmatched answers return NA. Later checks
# stop on unexpected categories for the mappings that must be complete.
# WHAT: helper function recode(): turns text answers into codes using a list that
# says which text gets which number (for example "Never" gets 0). An answer that
# is not in the list gets NA.
recode <- function(z, mapping) {
  z <- clean(z)
  unname(mapping[match(z, names(mapping))])
}

# NUMERIC VARIABLES
# Both frequency questions use the same ordered 0–4 coding. The numeric codes
# are a proposed analysis convention; they do not make the outcome continuous.
# WHAT: the list of the five frequency answers and their codes, 0 to 4.
frequency <- c("Never" = 0L, "Rarely" = 1L, "A few times a month" = 2L,
               "A few times a week" = 3L, "Daily" = 4L)
# WHAT: create the numeric columns. genai_freq_num = how often the person uses AI
# in general; ai_support_freq = how often AI is used for emotional support (Y of
# the analysis); support_num = how often there is someone to talk to (0-3).
d$genai_freq_num <- recode(d$raw_general_ai_frequency, frequency)
d$ai_support_freq <- recode(d$raw_support_frequency, frequency)
d$support_num <- recode(d$raw_listener_availability,
                        c("Never" = 0L, "Rarely" = 1L, "Most of the time" = 2L, "Always" = 3L))

# The substantive affordability responses map to 0–2. "I'm not sure" and
# "Prefer not to say" map to NA, but remain distinguishable in raw_affordability.
# Treating these steps as numeric and equally spaced is a provisional decision.
# WHAT: affordability of private sessions: 0 = could not afford, 1 = yes with some
# difficulty, 2 = yes comfortably. "I'm not sure" gets NA.
d$afford_num <- recode(d$raw_affordability,
                       c("No, I couldn’t afford regular sessions" = 0L,
                         "Yes, but with some difficulty" = 1L, "Yes, comfortably" = 2L))

# These source fields are already numeric text. Convert them to integers without
# reverse-scoring; item direction must still be verified before interpretation.
# WHAT: the columns that already contain numbers written as text.
numeric_fields <- c("birth_year", "approx_age", "social_ladder", "helpfulness", "prefer_ai_over_people",
                    "regular_ai_coping", "no_judgment", "pleasing_bias",
                    "perceived_objectivity", "privacy_worry", "unsafe_risks")
# WHAT: a loop: for each column in the list above, convert the text to whole
# numbers (as.integer). The check inside stops the script if some value cannot be
# converted exactly.
for (field in numeric_fields) {
  value <- clean(d[[paste0("raw_", field)]])
  # Suppress R's generic conversion warning because the explicit check below
  # stops with the field name if a nonmissing value cannot be represented exactly.
  d[[field]] <- suppressWarnings(as.integer(value))
  if (any(!is.na(value) & (is.na(d[[field]]) | as.character(d[[field]]) != value))) {
    stop("Invalid integer in ", field)
  }
}
# The source age is year-based, not exact age at response. Stop if the source
# stops following this convention; never use it as proof of eligibility.
# WHAT: check that the age in the file is 2026 minus the birth year.
if (any(!is.na(d$approx_age) & !is.na(d$birth_year) &
        d$approx_age != 2026L - d$birth_year)) stop("Unexpected approximate age calculation.")

# MULTIPLE-CHOICE QUESTIONS
# Each answer may contain selections separated by semicolons. choices is a
# named list: its names become output column names, and its values are the exact
# source labels recognized for each indicator. Unmatched tokens remain in raw_*.
# WHAT: checkbox() handles multiple-choice questions, where the answer is stored
# as "a;b;c". For every option it creates a 0/1 column: 1 = the person ticked it,
# 0 = did not tick it, NA = question left blank, or the answer contains text the
# script does not recognise (then it cannot know if the option was ticked).
# strsplit() cuts the answer at each semicolon; %in% means "is one of these".
checkbox <- function(raw, choices) {
  z <- clean(raw)
  # Split each answered field into trimmed selections; a blank has no tokens.
  tokens <- lapply(z, function(v) if (is.na(v)) character() else trimws(strsplit(v, ";", fixed = TRUE)[[1]]))
  known <- unlist(choices, use.names = FALSE)
  
  # Record whether each respondent has any selection outside the known labels.
  unmatched <- vapply(tokens, function(t) any(!t %in% known), logical(1))
  
  # For every indicator and respondent: missing question -> NA; selected -> 1;
  # unselected with an unmatched token -> NA; otherwise -> 0. Unknown text may
  # represent a choice we have not recognized, so do not silently assume zero.
  result <- lapply(choices, function(labels) vapply(seq_along(tokens), function(i) {
    if (is.na(z[i])) return(NA_integer_)
    if (any(tokens[[i]] %in% labels)) return(1L)
    if (unmatched[i]) return(NA_integer_)
    0L
  }, integer(1)))
  # Return the indicators and separate row-level review/missingness flags.
  list(values = result, unmatched = unmatched, missing = is.na(z))
}
# Labels below match the source exactly, including its spelling. Changing a
# label without checking the data can turn a known response into an unmatched one.
# WHAT: use checkbox() for the support network: who the person can count on.
network <- checkbox(d$raw_support_network, list(
  talk_friends = "Friends", talk_family = "Family", talk_partner = "Partner",
  talk_professional = c("Mental health professional (therapist, psychologist, counsellor)",
                        "Mental health professional"),
  talk_ai = c("Artifical Intellligence", "Artificial Intelligence")))
# WHAT: the same for the barriers to therapy (cost, stigma, lack of time...).
barriers <- checkbox(d$raw_barriers, list(
  bar_cost = "High cost / financial reasons", bar_self = "Preference to handle problems by myself",
  bar_time = "Lack of time or availability", bar_none = "None / I don’t need professional help",
  bar_find_professional = "Difficulty finding the right professional",
  bar_stigma = "Fear of judgement or social stigma"))
# Two observed non-use wordings are explicitly treated as the same indicator.
# WHAT: the same for the situations where AI was used.
situations <- checkbox(d$raw_situations, list(
  situation_career = "Making career or academic choices",
  situation_nonuse = c("I haven’t used AI for personal matters over the past year", "I haven’t used AI for personal matters in the past 12 months"),
  situation_relationships = "Seeking advice on personal relationships or conflicts",
  situation_goals = "Everyday life choices and goal setting",
  situation_stress = "Vented about stress, anxiety, or a bad day",
  situation_no_judgment = "Exploring thoughts/emotions without feeling judged"))
# Copy all generated indicators into the one-row-per-person data frame.
# WHAT: copy all the new 0/1 columns into the table d.
for (group in list(network, barriers, situations)) {
  for (name in names(group$values)) d[[name]] <- group$values[[name]]
}
# Review flags identify rows, but the script does not print their free text.
# WHAT: flags (TRUE/FALSE) that mark rows with answers the script did not recognise.
d$network_unmatched <- network$unmatched
d$barriers_unmatched <- barriers$unmatched
d$situations_unmatched <- situations$unmatched
# This counts three kinds of human support, not the number of people. If any
# component is unknown, na.rm = FALSE keeps the total unknown instead of zero.
# WHAT: network_types = how many of friends, partner and family were named (0-3).
# It is the same idea as network_size in the group script.
d$network_types <- rowSums(d[c("talk_friends", "talk_partner", "talk_family")], na.rm = FALSE)
# Flag an explicit "none" together with a known substantive barrier. This does
# not resolve the contradiction or search unmatched free text for other barriers.
# WHAT: flag the contradiction "no barrier" ticked together with another barrier.
d$barriers_contradictory <- !is.na(d$bar_none) & d$bar_none == 1L &
  rowSums(d[c("bar_cost", "bar_self", "bar_time", "bar_find_professional", "bar_stigma")] == 1L, na.rm = TRUE) > 0L
# Flag No paired with a non-Never frequency, or Yes paired with Never. The
# original answers are preserved; this is not a definition of an AI user.
# WHAT: flag people who said No to using AI but report a frequency above Never,
# or Yes but report Never (14 people in the group script).
d$use_frequency_inconsistent <- (clean(d$raw_ai_support_use) == "No" & d$ai_support_freq > 0L) |
  (clean(d$raw_ai_support_use) == "Yes" & d$ai_support_freq == 0L)
# No eligibility rule has been agreed. Keep every row and explicitly mark the
# unresolved status rather than interpreting birth year as exact age.
# WHAT: nobody is removed: every respondent stays, and the eligibility columns say
# that the rule is still undecided.
d$eligibility_status <- "undecided"
d$eligibility_reason <- "eligibility rule not agreed"

# WHAT: from here, checks. If one fails, the script stops before writing the file.
# VALIDATION: stop before writing if a required check fails.
# No joins are used: derived columns were added directly in original row order.
# Check that no rows were lost or added and that every generated ID is unique.
# WHAT: same number of rows as the source, and no ID repeated.
stopifnot(nrow(d) == nrow(x), !anyDuplicated(d$respondent_id))
# Helper: allow NA but reject any nonmissing value outside the supplied codes.
# WHAT: helper function check_range(): stop if a column contains a value outside the
# allowed ones (NA is allowed).
check_range <- function(name, allowed) {
  z <- d[[name]]
  if (any(!is.na(z) & !z %in% allowed)) stop("Out-of-range values in ", name)
}
# WHAT: apply check_range() to every numeric column (for example frequencies 0-4).
for (name in c("genai_freq_num", "ai_support_freq")) check_range(name, 0:4)
check_range("support_num", 0:3); check_range("afford_num", 0:2)
check_range("social_ladder", 1:10)
for (name in setdiff(numeric_fields, c("birth_year", "approx_age", "social_ladder"))) check_range(name, 1:5)
# WHAT: and to every 0/1 column made by checkbox().
indicator_names <- c(names(network$values), names(barriers$values), names(situations$values))
for (name in indicator_names) check_range(name, 0:1)
# Test selected, unselected, blank and unmatched cases using artificial values,
# not participants' responses. In particular, an unknown answer is not zero.
# WHAT: test checkbox() on invented answers (not real data) to check that it works.
example <- checkbox(c("A", "B", NA_character_, "unknown", "A; unknown"),
                    list(a = "A", b = "B"))
stopifnot(identical(example$values$a, c(1L, 0L, NA_integer_, NA_integer_, 1L)),
          identical(example$values$b, c(0L, 1L, NA_integer_, NA_integer_, NA_integer_)))
# Also verify in the real data that blank questions have only NA indicators.
# WHAT: check that, where a question is blank, all its 0/1 columns are NA.
stopifnot(all(is.na(as.matrix(d[network$missing, names(network$values), drop = FALSE]))),
          all(is.na(as.matrix(d[barriers$missing, names(barriers$values), drop = FALSE]))),
          all(is.na(as.matrix(d[situations$missing, names(situations$values), drop = FALSE]))))
# For the required frequency and support mappings, every nonblank source value
# must have a numeric code. Unexpected categories stop the script for review.
# WHAT: stop if some frequency answer has no numeric code.
for (pair in list(c("raw_general_ai_frequency", "genai_freq_num"),
                  c("raw_support_frequency", "ai_support_freq"),
                  c("raw_listener_availability", "support_num"))) {
  if (any(!is.na(clean(d[[pair[1]]])) & is.na(d[[pair[2]]]))) stop("Unmapped category in ", pair[1])
}
# Affordability has two recognized nonnumeric categories by design. Check
# against the full list instead of requiring those two to have numeric codes.
# WHAT: check that the affordability answers are all among the known ones.
known_afford <- c("No, I couldn’t afford regular sessions", "Yes, but with some difficulty",
                  "Yes, comfortably", "I’m not sure", "Prefer not to say")
if (any(!is.na(clean(d$raw_affordability)) & !clean(d$raw_affordability) %in% known_afford)) stop("Unmapped affordability category")
# OUTPUT AND SUMMARY
# Create the output folder if needed and write UTF-8 CSV, using empty cells for
# NA. The output is generated and may be overwritten on the next run.
# WHAT: create the output folder if it does not exist, then save analysis.csv.
dir.create(dirname(output), recursive = TRUE, showWarnings = FALSE)
write.csv(d, output, row.names = FALSE, na = "", fileEncoding = "UTF-8")
# Read the saved file back to verify row count, ID order and column names. This
# checks structure, not a full cell-by-cell comparison of all output values.
# WHAT: read the saved file again to check rows, IDs and column names.
check <- read.csv(output, fileEncoding = "UTF-8", stringsAsFactors = FALSE,
                  check.names = FALSE, colClasses = "character")
stopifnot(nrow(check) == nrow(d), identical(check$respondent_id, d$respondent_id),
          identical(names(check), names(d)))
# Print aggregate diagnostics only; never print participants' free-text answers.
# WHAT: print a short summary in the console: number of rows, IDs, unrecognised
# answers, blank questions, inconsistent answers and missing values per column.
# (cat() prints text; print() prints a table.)
cat("Prepared rows:", nrow(d), "; unique IDs:", length(unique(d$respondent_id)), "\n")
cat("Unmatched checkbox rows (network, barriers, situations):",
    sum(network$unmatched), sum(barriers$unmatched), sum(situations$unmatched), "\n")
cat("Missing checkbox questions (network, barriers, situations):",
    sum(network$missing), sum(barriers$missing), sum(situations$missing), "\n")
cat("Use/frequency inconsistencies:", sum(d$use_frequency_inconsistent, na.rm = TRUE), "\n")
cat("Missing values in prepared columns:\n")
print(colSums(is.na(d[setdiff(names(d), grep("^raw_", names(d), value = TRUE))])))


# ##############################################################################
# SCRIPT 3 - DESCRIPTIVE STATISTICS AND SOCIAL LADDER
# Describes the sample and all the questions, and fits the social-ladder regressions.
# ##############################################################################

# ==============================================================================
# DESCRIPTIVE STATISTICS AND SOCIAL LADDER - ENGLISH GUIDE COMMENTS ADDED
# ==============================================================================
# WHAT THIS SCRIPT DOES, IN PLAIN WORDS
#   It reads the cleaned data (survey_final_clean.csv) and:
#     A. describes the sample (age, gender, occupation, nationality), the social
#        context and the support network, the use of AI, the access to mental
#        health care and the 1-5 attitude scales, with tables and plots;
#     B. builds the numeric variables of the social-ladder hypothesis;
#     C. fits the regressions of that hypothesis and prints their results in
#        tidy tables (with the broom package).
# The comments that start with "WHAT:" were added to explain each block; the
# other comments are the original ones, and the code is unchanged.
# ==============================================================================

library(tidyverse)
# WHAT: broom turns the output of a model into a tidy table (used at the end).
library(broom)

# WHAT: the working directory is the folder where R looks for files. This path is
# the author's own: on another computer it gives an error, so replace it with
# the path of your folder.
# Original author-specific setwd removed.

# WHAT: read the cleaned data into a table called df.
df<-read.csv(file.path("data", "final_data.csv"), fileEncoding = "UTF-8")

## ==============================================================================
# SAMPLE DESCRIPTION (Age, Gender, Occupation, Nationality)
# ==============================================================================
library(tidyverse)

# --- 1. DESCRIPTIVE STATISTICS ---
# Age (continuous variable)
# WHAT: a summary of Age: number of answers (n), mean (media), standard deviation
# (sd), median (mediana), interquartile range (iqr), minimum and maximum. The
# names of some columns are in Italian (media, mediana, variabile).
desc_age <- df |>
  summarise(
    variabile = "Age",
    n = sum(!is.na(Age)),
    media = round(mean(Age, na.rm = TRUE), 2),
    sd = round(sd(Age, na.rm = TRUE), 2),
    mediana = median(Age, na.rm = TRUE),
    iqr = IQR(Age, na.rm = TRUE),
    min = min(Age, na.rm = TRUE),
    max = max(Age, na.rm = TRUE)
  )
print(desc_age)

# Categorical variables: counts and percentages
# WHAT: tables of counts (n) and percentages (pct) for gender, occupation and
# nationality. count() counts the people for each answer; the percentage is over
# all rows, so missing answers appear as NA.
tab_gender <- df |>
  count(Gender, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_occupation <- df |>
  count(Main.occupation, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_nationality <- df |>
  count(Nationality, sort = TRUE, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# WHAT: print the three tables.
print(tab_gender)
print(tab_occupation)
print(tab_nationality)

# --- 2. DESCRIPTIVE PLOTS (ggplot2) ---
# Larger axis text remains legible when plots are scaled in the report.
report_axis_theme <- function() {
  theme(axis.title = element_text(size = 19), axis.text = element_text(size = 17))
}
# Plot 1: Age distribution
# WHAT: plot 1 - histogram of age, with bars one year wide.
ggplot(df, aes(x = Age)) +
  geom_histogram(binwidth = 1, fill = "steelblue", color = "white") +
  labs(title = "Age distribution of the sample", x = "Age", y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

# Plot 2: Gender distribution
# WHAT: plot 2 - number of people for each gender, the most frequent first.
ggplot(df, aes(x = fct_infreq(as.character(Gender)))) +
  geom_bar(fill = "darkseagreen") +
  labs(title = "Distribution by gender", x = "Gender", y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

# Plot 3: Main occupation distribution
# WHAT: plot 3 - number of people for each occupation; the labels are slanted.
ggplot(df, aes(x = fct_infreq(as.character(Main.occupation)))) +
  geom_bar(fill = "coral") +
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 14)) +
  labs(title = "Main occupation", x = "Occupation", y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme() +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5))

# Plot 4: Nationality distribution
# WHAT: plot 4 - number of people for each nationality, as horizontal bars.
df |>
  count(Nationality, sort = TRUE) |>
  ggplot(aes(x = reorder(Nationality, n), y = n)) +
  geom_col(fill = "slateblue") +
  coord_flip() +
  labs(title = "Distribution by nationality", x = "Nationality", y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()


# ==============================================================================
#  REMAINING DESCRIPTIVE ANALYSES + PLOTS (ggplot2)
# ==============================================================================
library(tidyverse)

# ------------------------------------------------------------------------------
# A. SOCIOECONOMIC CONTEXT AND SUPPORT NETWORK (NON-AI)
# ------------------------------------------------------------------------------
# 1. Summary tables
# WHAT: tables for parents' education, the social ladder (1-10), how often there is
# someone to talk to without AI, and the support network.
tab_parents <- df |>
  count(Parents.education, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# WHAT: summary of the social ladder (mean, sd, median, ...).
desc_ses <- df |>
  summarise(
    variable = "Personal.perception.of.social.status",
    n = sum(!is.na(Personal.perception.of.social.status)),
    mean = round(mean(Personal.perception.of.social.status, na.rm = TRUE), 2),
    sd = round(sd(Personal.perception.of.social.status, na.rm = TRUE), 2),
    median = median(Personal.perception.of.social.status, na.rm = TRUE),
    iqr = IQR(Personal.perception.of.social.status, na.rm = TRUE),
    min = min(Personal.perception.of.social.status, na.rm = TRUE),
    max = max(Personal.perception.of.social.status, na.rm = TRUE)
  )

print(desc_ses)

# WHAT: how often there is someone to talk to (without AI).
tab_talk_noai <- df |>
  count(Support.talk.fraquency.noAI, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# Count respondents with valid (non-empty) multiple-choice support network entries
# WHAT: the support network is a multiple-choice question stored as "a;b;c".
# valid_net = people who answered it; separate_longer_delim() splits each answer
# into one row per option; the percentage is over the people who answered, so the
# percentages add up to more than 100.
valid_net <- sum(!is.na(df$Personal.support.network) & str_squish(df$Personal.support.network) != "")
tab_network <- df |>
  filter(!is.na(Personal.support.network), str_squish(Personal.support.network) != "") |>
  separate_longer_delim(Personal.support.network, delim = ";") |>
  mutate(option = str_squish(Personal.support.network)) |>
  filter(option != "") |>
  count(option, sort = TRUE, name = "n") |>
  mutate(pct_valid_respondents = round(100 * n / valid_net, 1))

# WHAT: print the four tables.
print(tab_parents)
print(desc_ses)
print(tab_talk_noai)
print(tab_network)

# 2. Plots
# WHAT: plots of the same four tables (print() shows each plot).
p_parents <- df |>
  filter(!is.na(Parents.education)) |>
  ggplot(aes(x = fct_infreq(Parents.education))) +
  geom_bar(fill = "steelblue") +
  coord_flip() +
  labs(title = "Parents' Education Level", x = NULL, y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_parents)

p_ses <- df |>
  filter(!is.na(Personal.perception.of.social.status)) |>
  ggplot(aes(x = Personal.perception.of.social.status)) +
  geom_bar(fill = "cadetblue") +
  scale_x_continuous(breaks = 1:10) +
  labs(title = "Perceived Socioeconomic Status (1-10)", x = "Ladder Score", y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_ses)

p_talk_noai <- df |>
  filter(!is.na(Support.talk.fraquency.noAI)) |>
  mutate(Support.talk.fraquency.noAI = factor(
    Support.talk.fraquency.noAI,
    levels = c("Never", "Rarely", "Most of the time", "Always")
  )) |>
  ggplot(aes(x = Support.talk.fraquency.noAI)) +
  geom_bar(fill = "darkseagreen") +
  labs(title = "Frequency of Talking to Someone (Non-AI)", x = NULL, y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_talk_noai)

p_network <- ggplot(tab_network, aes(x = reorder(option, n), y = pct_valid_respondents)) +
  geom_col(fill = "slateblue") +
  coord_flip() +
  labs(title = "Personal Support Network (Multiple Choice)", x = NULL, y = "% of Valid Respondents") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_network)

# ------------------------------------------------------------------------------
# B. GENERAL AI USAGE VS. EMOTIONAL SUPPORT AI USAGE
# ------------------------------------------------------------------------------
# 1. Summary tables
# WHAT: the five answers to the frequency questions, in order, so that tables and
# plots follow the real order and not the alphabetical one (factor(levels = ...)).
freq_levels <- c("Never", "Rarely", "A few times a month", "A few times a week", "Daily")

# WHAT: tables of how often people use AI in general, whether they use it for
# emotional support (Yes/No) and how often.
tab_ai_gen <- df |>
  mutate(AI.usage.fraquency = factor(AI.usage.fraquency, levels = freq_levels)) |>
  count(AI.usage.fraquency, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_ai_emo_yn <- df |>
  count(AI.used.for.emotional.support, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_ai_emo_freq <- df |>
  mutate(Frequency.AI.used.for.emotional.support = factor(
    Frequency.AI.used.for.emotional.support, levels = freq_levels
  )) |>
  count(Frequency.AI.used.for.emotional.support, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# WHAT: the situations where AI was used (multiple choice): one row per option,
# percentage over the people who answered.
# Count respondents with valid multiple-choice AI use situations
valid_sit <- sum(!is.na(df$Which.situation.used.AI) & str_squish(df$Which.situation.used.AI) != "")
tab_situations <- df |>
  filter(!is.na(Which.situation.used.AI), str_squish(df$Which.situation.used.AI) != "") |>
  separate_longer_delim(Which.situation.used.AI, delim = ";") |>
  mutate(option = str_squish(Which.situation.used.AI)) |>
  filter(option != "") |>
  count(option, sort = TRUE, name = "n") |>
  mutate(pct_valid_respondents = round(100 * n / valid_sit, 1))

# WHAT: role of AI in decisions, effect on talking to people, reaction to a dilemma.
tab_decision <- df |>
  count(AI.decision.role, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_post_ai <- df |>
  count(Post.AI.human.sharing, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_dilemma <- df |>
  filter(!is.na(Personal.dilemma.reaction), str_squish(Personal.dilemma.reaction) != "") |>
  count(Personal.dilemma.reaction, sort = TRUE, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# WHAT: print the tables.
print(tab_ai_gen)
print(tab_ai_emo_yn)
print(tab_ai_emo_freq)
print(tab_situations)
print(tab_decision)
print(tab_post_ai)
print(tab_dilemma)

# 2. Plots
# Side-by-side comparison: General AI usage frequency vs. emotional support AI usage frequency
# WHAT: plots - general AI use against AI use for emotional support, side by side
# (pivot_longer() stacks the two columns into one), then the situations, the role
# in decisions and the reaction to a dilemma.
p_ai_freq_comp <- df |>
  select(
    `General AI Usage` = AI.usage.fraquency,
    `Emotional Support AI Usage` = Frequency.AI.used.for.emotional.support
  ) |>
  pivot_longer(everything(), names_to = "usage_type", values_to = "frequency") |>
  filter(!is.na(frequency)) |>
  mutate(frequency = factor(frequency, levels = freq_levels)) |>
  ggplot(aes(x = frequency, fill = usage_type)) +
  geom_bar(position = "dodge") +
  scale_x_discrete(labels = function(x) stringr::str_wrap(x, width = 7)) +
  labs(
    title = "AI Usage Frequency: General vs. Emotional Support",
    x = NULL, y = "Count", fill = NULL
  ) +
  theme_minimal(base_size = 14) + report_axis_theme() +
  theme(axis.text.x = element_text(angle = 0, hjust = 0.5), legend.position = "top")

print(p_ai_freq_comp)

p_situations <- ggplot(tab_situations, aes(x = reorder(option, n), y = pct_valid_respondents)) +
  geom_col(fill = "coral") +
  coord_flip() +
  labs(title = "Situations Where AI Was Used (Multiple Choice)", x = NULL, y = "% of Valid Respondents") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_situations)

p_decision <- ggplot(tab_decision, aes(x = reorder(AI.decision.role, n), y = pct)) +
  geom_col(fill = "goldenrod3") +
  coord_flip() +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 38)) +
  labs(title = "Role of AI in Personal Decisions", x = NULL, y = "% of Sample") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_decision)

p_dilemma <- ggplot(tab_dilemma, aes(x = reorder(Personal.dilemma.reaction, n), y = pct)) +
  geom_col(fill = "mediumpurple3") +
  coord_flip() +
  scale_x_discrete(labels = function(x) str_wrap(x, width = 38)) +
  labs(title = "Typical Reaction to a Personal Dilemma", x = NULL, y = "% of Respondents") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_dilemma)

# ------------------------------------------------------------------------------
# C. MENTAL HEALTH ACCESS AND BARRIERS
# ------------------------------------------------------------------------------
# 1. Summary tables
# WHAT: sessions with a mental health professional, whether private sessions are
# affordable, and the barriers to therapy (multiple choice, percentage over the
# people who answered).
tab_mhp_sess <- df |>
  count(Session.mental.health.profess, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

tab_afford <- df |>
  count(MHP.budget.affordability, name = "n") |>
  mutate(pct = round(100 * n / sum(n), 1))

# Count respondents with valid multiple-choice mental health access barriers
valid_bar <- sum(!is.na(df$Access.barrier.to.MHP) & str_squish(df$Access.barrier.to.MHP) != "")
tab_barriers <- df |>
  filter(!is.na(Access.barrier.to.MHP), str_squish(df$Access.barrier.to.MHP) != "") |>
  separate_longer_delim(Access.barrier.to.MHP, delim = ";") |>
  mutate(option = str_squish(Access.barrier.to.MHP)) |>
  filter(option != "") |>
  count(option, sort = TRUE, name = "n") |>
  mutate(pct_valid_respondents = round(100 * n / valid_bar, 1))

# WHAT: print the tables.
print(tab_mhp_sess)
print(tab_afford)
print(tab_barriers)

# 2. Plots
# WHAT: plots of sessions, affordability and barriers.
p_mhp_sess <- df |>
  filter(!is.na(Session.mental.health.profess)) |>
  ggplot(aes(x = fct_infreq(Session.mental.health.profess))) +
  geom_bar(fill = "seagreen") +
  labs(title = "Sessions with Mental Health Professionals", x = NULL, y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_mhp_sess)

p_afford <- df |>
  filter(!is.na(MHP.budget.affordability)) |>
  ggplot(aes(x = fct_infreq(MHP.budget.affordability))) +
  geom_bar(fill = "darkorange2") +
  coord_flip() +
  labs(title = "Affordability of Private Therapy Sessions", x = NULL, y = "Count") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_afford)

p_barriers <- ggplot(tab_barriers, aes(x = reorder(option, n), y = pct_valid_respondents)) +
  geom_col(fill = "indianred3") +
  coord_flip() +
  labs(title = "Barriers to Accessing Mental Health Professionals", x = NULL, y = "% of Valid Respondents") +
  theme_minimal(base_size = 14) + report_axis_theme()

print(p_barriers)

# ------------------------------------------------------------------------------
# D. PERCEPTIONS AND RISKS ON LIKERT SCALES (1-5): TOTAL VS. EMO-AI USERS
# ------------------------------------------------------------------------------
# WHAT: the eight statements rated from 1 to 5.
likert_vars <- c(
  "Perception.helpful.AI.support",
  "Prefer.AI.over.people",
  "Regular.AI.coping",
  "No.judgment.AI.advice",
  "AI.pleasing.bias",
  "AI.perceived.objectivity",
  "Concerns.AI.privacy",
  "Unsafe.AI.risks"
)

# 1. Comparative summary table
# WHAT: for each statement, in the whole sample and among people who use AI for
# emotional support: n, mean, sd, median and the % who answer 4 or 5 ("agree").
likert_summary <- bind_rows(
  df |>
    mutate(group = "Total Sample") |>
    pivot_longer(all_of(likert_vars), names_to = "variable", values_to = "value"),
  df |>
    filter(AI.used.for.emotional.support == "Yes") |>
    mutate(group = "Emotional AI Users (Yes)") |>
    pivot_longer(all_of(likert_vars), names_to = "variable", values_to = "value")
) |>
  filter(!is.na(value)) |>
  group_by(variable, group) |>
  summarise(
    n = n(),
    mean = round(mean(value), 2),
    sd = round(sd(value), 2),
    median = median(value),
    pct_agree_4_5 = round(100 * mean(value >= 4), 1),
    .groups = "drop"
  )

print(likert_summary)

# 2. Plot: % of agreement (score 4 or 5) across Likert items by group
# WHAT: bars with the % who agree on each statement, for the two groups.
p_likert_agree <- ggplot(likert_summary, aes(x = reorder(variable, pct_agree_4_5), y = pct_agree_4_5, fill = group)) +
  geom_col(position = "dodge") +
  coord_flip() +
  labs(
    title = "Agreement (Score 4-5 out of 5) on AI Perceptions and Risks",
    x = NULL, y = "% of Respondents Scoring 4 or 5", fill = NULL
  ) +
  theme_minimal(base_size = 14) + report_axis_theme() +
  theme(legend.position = "top")

print(p_likert_agree)



#==============================================================================
# EXPLANATORY COMPONENT REGRESSIONS (social ladder -> affordability / cost
# barrier -> AI frequency)
# NOTE: these are separate regressions. No indirect effect (a x b) is computed,
# so the results cannot be described as a confirmed mediation.


# 1. Analytic variables, coded in the SUBSTANTIVE order (never as.numeric(factor()))
# WHAT: the numeric variables for the regressions. ses_ladder = the social ladder;
# afford_num = 0 could not afford, 1 with difficulty, 2 comfortably ("I'm not sure"
# is NA); bar_cost = 1 if cost was ticked as a barrier, 0 if not, NA if the question
# was blank; ai_support_freq_num = AI use for emotional support, Never 0 ... Daily 4;
# use_freq_inconsistent flags people whose Yes/No answer contradicts their
# frequency; mhp_session_num = 1 if the person had at least one session with a
# professional. case_when() is a series of if / else-if choices.
df <- df |>
  mutate(
    # Predictor: perceived social status ladder (1-10)
    ses_ladder = as.numeric(Personal.perception.of.social.status),
    
    # Affordability: 0 = could not afford, 1 = with difficulty, 2 = comfortably.
    # "I'm not sure" and missing -> NA (same rule as the group's M1)
    afford_num = case_when(
      startsWith(MHP.budget.affordability, "No,")       ~ 0,
      startsWith(MHP.budget.affordability, "Yes, but")  ~ 1,
      startsWith(MHP.budget.affordability, "Yes, comf") ~ 2,
      TRUE ~ NA_real_
    ),
    
    # Cost barrier: 1 = "High cost / financial reasons" selected, 0 = not, NA = blank
    bar_cost = case_when(
      is.na(Access.barrier.to.MHP) ~ NA_real_,
      grepl("High cost / financial reasons", Access.barrier.to.MHP, fixed = TRUE) ~ 1,
      TRUE ~ 0
    ),
    
    # Outcome Y: frequency of AI use for emotional support, Never = 0 ... Daily = 4
    # (same coding as the group's M1; uses the frequency question directly)
    ai_support_freq_num = match(Frequency.AI.used.for.emotional.support,
                                freq_levels) - 1,
    
    # Flag: answered No/Yes to use but frequency says the opposite (14 cases)
    use_freq_inconsistent =
      (AI.used.for.emotional.support == "No"  & ai_support_freq_num > 0) |
      (AI.used.for.emotional.support == "Yes" & ai_support_freq_num == 0),
    
    # Secondary outcome: any session with a mental health professional (1 = yes)
    mhp_session_num = case_when(
      is.na(Session.mental.health.profess) ~ NA_real_,
      startsWith(Session.mental.health.profess, "Yes") ~ 1,
      TRUE ~ 0
    )
  )

# WHAT: checks. Each table crosses the original answer with its new code; every
# answer should have exactly one code (a clean diagonal). The numbers after
# "expected" are the counts to compare.
# 2. CHECKS: every table must show a clean diagonal (one code per answer)
table(df$MHP.budget.affordability, df$afford_num, useNA = "ifany")
#   expected: No=0 (53), Yes but=1 (78), Yes comfortably=2 (44), NOT SURE -> NA (22+5 missing)
table(df$Frequency.AI.used.for.emotional.support, df$ai_support_freq_num, useNA = "ifany")
#   expected: Never=0 (87), Rarely=1 (66), month=2 (28), week=3 (14), Daily=4 (7)
table(cost_in_text = grepl("High cost / financial reasons", df$Access.barrier.to.MHP, fixed = TRUE),
      bar_cost = df$bar_cost, useNA = "ifany")
#   expected in THIS script (it reads the file with read.csv, so the 1 cell with only a space
#   counts as an answer): TRUE -> 1 (91), FALSE -> 0 (87), FALSE -> NA (24 blank answers).
#   Scripts 5 and 9 read the file in another way (the space becomes NA): there it is 86 and 25.
table(df$Session.mental.health.profess, df$mhp_session_num, useNA = "ifany")
sum(df$use_freq_inconsistent, na.rm = TRUE)   # expected: 14 (13 "No" with freq > 0 + 1 "Yes" with Never)

# 3. Models (Age and Gender as controls, as in the previous version; the group's
#    M1 has no controls, so declare this difference when comparing results)
# WHAT: the models. lm() is a linear regression and glm(... family = binomial) is a
# logistic regression (for a yes/no outcome). Age and Gender are controls.
# m_total: AI use on the ladder; m_afford: affordability on the ladder; m_cost: cost
# barrier on the ladder; m_direct: AI use on the ladder plus affordability and
# cost; m_secondary: having had sessions with a professional.
m_total  <- lm(ai_support_freq_num ~ ses_ladder + Age + Gender, data = df)
m_afford <- lm(afford_num ~ ses_ladder + Age + Gender, data = df)
m_cost   <- glm(bar_cost ~ ses_ladder + Age + Gender, data = df, family = binomial)
m_direct <- lm(ai_support_freq_num ~ ses_ladder + afford_num + bar_cost + Age + Gender,
               data = df)
m_secondary <- glm(mhp_session_num ~ ses_ladder + afford_num + bar_cost + Age + Gender,
                   data = df, family = binomial)

# WHAT: tidy(model, conf.int = TRUE) gives one row per coefficient with the estimate,
# p-value and 95% confidence interval. exponentiate = TRUE turns a logistic
# coefficient into an odds ratio. All the models are stacked into one table.
# 4. Tidy tables (broom)
results_tidy <- bind_rows(
  tidy(m_total,  conf.int = TRUE) |> mutate(model = "Total: AI_freq ~ ladder"),
  tidy(m_afford, conf.int = TRUE) |> mutate(model = "Path a1: afford_num ~ ladder"),
  tidy(m_cost,   conf.int = TRUE, exponentiate = TRUE) |>
    mutate(model = "Path a2: bar_cost (odds ratio) ~ ladder"),
  tidy(m_direct, conf.int = TRUE) |>
    mutate(model = "Direct: AI_freq ~ ladder + afford_num + bar_cost"),
  tidy(m_secondary, conf.int = TRUE, exponentiate = TRUE) |>
    mutate(model = "Secondary: MHP_session (odds ratio) ~ ladder + afford_num + bar_cost")
)

# WHAT: glance() gives one row per model with its overall statistics (R-squared,
# number of observations, ...).
results_glance <- bind_rows(
  glance(m_total)     |> mutate(model = "Total"),
  glance(m_afford)    |> mutate(model = "Path a1"),
  glance(m_cost)      |> mutate(model = "Path a2"),
  glance(m_direct)    |> mutate(model = "Direct"),
  glance(m_secondary) |> mutate(model = "Secondary")
)

# WHAT: print the two tables (n = 50 shows up to 50 rows).
print(results_tidy, n = 50)
print(results_glance)


# ##############################################################################
# SCRIPT 4 - HYPOTHESIS H5: SUPPORT FROM PEOPLE
# Tests whether having someone to talk to is linked to AI use for emotional support.
# ##############################################################################

# ==============================================================================
# HYPOTHESIS H5 (ELISA): SUPPORT FROM PEOPLE - ENGLISH GUIDE COMMENTS ADDED
# ==============================================================================
# WHAT THIS SCRIPT DOES, IN PLAIN WORDS
#   It tests whether people who less often have someone to talk to use AI more
#   often for emotional support. It reads survey_final_clean.csv, builds the
#   numeric variables, describes the data, and then tests the hypothesis in two
#   ways: a Spearman correlation and linear regressions. It is the stand-alone
#   version of part 6 of the group script (which uses the same variables and
#   models). The expected sign is negative: less support from people, more AI.
# The comments that start with "WHAT:" were added to explain each block; the
# other comments are the original ones, and the code is unchanged.
# ==============================================================================

# Hypothesis (Elisa)
# Respondents who less often have someone to talk to use AI
# more often for personal and emotional support.
#
# This is an extension of the main model: we check whether the
# availability of a human listener adds anything to emotional AI use.
# The handout only requires a Spearman correlation and a simple lm.
# Expected sign, stated in advance: negative.
# Less support from people -> higher AI frequency.
#
# How to run: set the working directory to the folder with this file and the CSV.
#   setwd("path/to/Rarrss")
#   source("hypothesis_elisa_en.R")

# WHAT: the name of the data file (the cleaned file saved by the cleaning script).
survey_path <- file.path("data", "final_data.csv")
# WHAT: stop with a message if the file is not in the working directory.
if (!file.exists(survey_path)) {
  stop("data/final_data.csv was not found. Run from the final directory.")
}

# WHAT: read the file into a table called raw; blank cells and "NA" become NA.
raw <- read.csv(survey_path, stringsAsFactors = FALSE, na.strings = c("", "NA"))

# --- Scales from the handout (text in the CSV; numbers are needed in R) ----

# Y: how often AI is used specifically for emotional support
# WHAT: ai_levels is a "dictionary": it says which number goes with each text answer
# (Never = 0 ... Daily = 4).
ai_levels <- c(
  "Never" = 0,
  "Rarely" = 1,
  "A few times a month" = 2,
  "A few times a week" = 3,
  "Daily" = 4
)

# X: how often there is a person to talk to (without AI).
# This is the perceived availability of a listener. The survey
# does not measure loneliness.
# WHAT: the same kind of dictionary for the answers about having someone to talk to.
support_levels <- c(
  "Never" = 0,
  "Rarely" = 1,
  "Most of the time" = 2,
  "Always" = 3
)

# WHAT: build the table df with the variables of this analysis. ai_levels[...] looks
# up each text answer in the dictionary and returns its number; unname() removes
# the answer text attached to the numbers. age and gender are copied as they are.
df <- data.frame(
  ai_support_freq = unname(ai_levels[raw$Frequency.AI.used.for.emotional.support]),
  support_num = unname(support_levels[raw$Support.talk.fraquency.noAI]),
  age = raw$Age,
  gender = raw$Gender,
  stringsAsFactors = FALSE
)

# WHAT: stop if some answer is not in the dictionaries (it would become NA).
unknown_ai <- raw$Frequency.AI.used.for.emotional.support[is.na(df$ai_support_freq)]
unknown_support <- raw$Support.talk.fraquency.noAI[is.na(df$support_num)]
if (length(unknown_ai) || length(unknown_support)) {
  stop("A frequency value falls outside the handout scale. Check the coding.")
}

# WHAT: the support network. For each type of person, a 0/1 column: grepl() is TRUE
# if the answer contains that word and as.integer() turns TRUE/FALSE into 1/0.
# Support network: 0/1 indicators built from Personal.support.network.
# These columns are not in the CSV; we create them here.
# network_size counts only people: friends, partner, and family.
# A mental health professional and AI itself are left out of network_size.
net <- raw$Personal.support.network
df$talk_friends <- as.integer(grepl("Friends", net, fixed = TRUE))
df$talk_partner <- as.integer(grepl("Partner", net, fixed = TRUE))
df$talk_family <- as.integer(grepl("Family", net, fixed = TRUE))
# WHAT: if the whole question was left blank, the three columns must be NA, not 0.
df$talk_friends[is.na(net)] <- NA
df$talk_partner[is.na(net)] <- NA
df$talk_family[is.na(net)] <- NA
# WHAT: network_size = how many of friends, partner and family were named (0-3).
df$network_size <- df$talk_friends + df$talk_partner + df$talk_family

# WHAT: print the number of respondents and of missing values in each variable.
cat("Observations:", nrow(df), "\n")
cat("Missing support_num:", sum(is.na(df$support_num)), "\n")
cat("Missing ai_support_freq:", sum(is.na(df$ai_support_freq)), "\n")
cat("Missing network_size:", sum(is.na(df$network_size)), "\n\n")

# --- Description: what the association looks like before the test ----------

# WHAT: readable names of the four support levels, used on the chart.
support_labels <- c("0 Never", "1 Rarely", "2 Most of the time", "3 Always")

# WHAT: for each level of support: how many people, the mean AI use and the standard
# deviation (aggregate() computes a summary for each group).
cat("AI frequency for emotional support by support_num group\n")
print(aggregate(
  ai_support_freq ~ support_num,
  data = df,
  FUN = function(x) c(n = length(x), mean = mean(x), sd = sd(x))
))

# WHAT: cross-tabulation: how many people for each pair of support and AI use values.
cat("\nContingency table (rows = support_num, columns = ai_support_freq)\n")
print(table(support = df$support_num, ai = df$ai_support_freq))

# WHAT: tapply() computes the mean AI use in each support group; the bar chart is saved
# as a PNG file (png() opens the file, dev.off() closes it).
# Chart: mean AI frequency in each "someone to talk to" group.
means <- tapply(df$ai_support_freq, df$support_num, mean)
png(file.path("output", "elisa_means.png"), width = 800, height = 500)
barplot(
  means,
  names.arg = support_labels,
  ylim = c(0, 4),
  col = "gray70",
  ylab = "Mean frequency of AI use for emotional support (0-4)",
  xlab = "How often there is someone to talk to",
  cex.lab = 1.3, cex.axis = 1.25,
  main = "Elisa's hypothesis: the bars are expected to decline"
)
dev.off()
cat("\nMean chart saved to elisa_means.png\n")

# WHAT: first test. Spearman correlation measures how strongly two ordered variables
# go together, from -1 to +1, using ranks. A negative value (rho < 0) means that more
# support goes with less AI use. cor.test() also gives the p-value.
# --- 1. Spearman ------------------------------------------------------------
# Both scales are ordinal (0-3 and 0-4), so Spearman is the primary test.
# alternative = "two.sided": in class the two-sided p-value is the one reported,
# and the direction is read from the sign of rho.
# H0: rho = 0. The hypothesis expects rho < 0.

spearman_support <- cor.test(
  df$support_num,
  df$ai_support_freq,
  method = "spearman",
  exact = FALSE
)
cat("\n=== Spearman: support_num and ai_support_freq ===\n")
print(spearman_support)

spearman_network <- cor.test(
  df$network_size,
  df$ai_support_freq,
  method = "spearman",
  exact = FALSE
)
cat("\n=== Spearman: network_size and ai_support_freq ===\n")
print(spearman_network)

# WHAT: second test. lm() fits a linear regression; summary() prints the coefficient
# (its sign is the direction), the p-value and R-squared.
# --- 2. Simple linear regression --------------------------------------------
# The same hypothesis in lm form: the coefficient on support_num.
# Report the coefficient, the p-value, and R^2. Expected sign: negative.

# WHAT: AI use explained by how often there is someone to talk to.
fit_simple <- lm(ai_support_freq ~ support_num, data = df)
cat("\n=== lm: ai_support_freq ~ support_num ===\n")
print(summary(fit_simple))

# WHAT: AI use explained by the size of the support network.
fit_network <- lm(ai_support_freq ~ network_size, data = df)
cat("\n=== lm: ai_support_freq ~ network_size ===\n")
print(summary(fit_network))

# Both predictors together. They describe different things:
# support_num — how often someone listens,
# network_size — how many types of close people were named (0-3).
# WHAT: both predictors in the same model.
fit_both <- lm(ai_support_freq ~ support_num + network_size, data = df)
cat("\n=== lm: ai_support_freq ~ support_num + network_size ===\n")
print(summary(fit_both))

# A short control for age and gender, separate from Rosy's main model.
# It checks whether the coefficient only reflects who is in the sample.
# Gender is Female / Male; the 3 missing values drop out of this model.
# WHAT: the same model plus age and gender, to check that the result does not depend on
# who is in the sample.
fit_controls <- lm(
  ai_support_freq ~ support_num + network_size + age + gender,
  data = df
)
cat("\n=== lm with age and gender ===\n")
print(summary(fit_controls))

# WHAT: how to read the result: the hypothesis is supported only if the sign is negative
# AND the p-value is small.
# --- How to read the result -------------------------------------------------
# The hypothesis is supported only when the sign is negative and p is small
# (usually < 0.05). A matching sign with a large p is a lack of evidence.
# R^2 is the share of the spread in AI frequency that the model explains.
# Y has many zeros (the answer Never), the scale is short, and the Never
# group is small, so lm here is the working tool for the course.
#
# If MASS::polr is available, the same regression can be repeated as an
# ordinal logistic model, then the sign and the significance compared in one sentence.
# WHAT: optional check. If the package MASS is installed, repeat the analysis with an
# ordinal logistic regression (polr), which treats AI use as ordered categories, and
# see if the sign is the same.
if (requireNamespace("MASS", quietly = TRUE)) {
  fit_ord <- MASS::polr(
    ordered(ai_support_freq) ~ support_num,
    data = df,
    Hess = TRUE
  )
  cat("\n=== Ordinal logistic (check that the sign holds) ===\n")
  print(summary(fit_ord))
  cat("coef support_num:", coef(fit_ord)["support_num"], "\n")
}


# ##############################################################################
# SCRIPT 5 - THE FIVE SIMPLE REGRESSIONS (H1-H3)
# One linear regression and one plot for each predictor, one at a time.
# Taken from part 8 of the first integrated group script (the "whole script").
# ##############################################################################

# ==============================================================================
# THE FIVE SIMPLE REGRESSIONS: Y AGAINST EACH X (H1-H3) - ENGLISH GUIDE COMMENTS ADDED
# ==============================================================================
# WHAT THIS PART DOES, IN PLAIN WORDS
#   For each of the five predictors of the main model it fits ONE simple linear
#   regression: Y (how often the person uses AI for emotional support, 0 = Never
#   ... 4 = Daily) against that predictor alone, prints the result with its 95%
#   confidence interval, and draws a scatter plot with the line of best fit:
#     H1  afford_num  (could the person afford therapy?)   and  bar_cost (cost as a barrier)
#     H2  No.judgment.AI.advice (AI advice felt non-judgmental) and  bar_stigma (fear of judgement)
#     H3  genai_freq_num (how often the person uses AI in general = familiarity)
#   Each line is NOT adjusted for the other variables: it shows the plain
#   association of one predictor with Y. A slope counts as supported only if
#   the sign is the expected one AND p < 0.05. This replaces the multiple
#   regression M1 (kept in the separate file 05_M1_model_commented.R).
#
# WHERE THE CODE COMES FROM
#   Every line below that is not a comment is copied, unchanged, from the group
#   script ("The whole script"): the setup of part 0.1, the plot_line helper of part 0.2,
#   the variables of part 3.1 and the regressions of part 8.
#   The ONLY line added to make it run after the other scripts is marked
#   "ADDED LINE": it reads the cleaned file written by script 1.
#   Run it from the folder that contains survey_final_clean.csv.
# ==============================================================================

# ADDED LINE: the group script already had the cleaned data in an object called
# `survey`. Here we read it from the file written by script 1, so this part can run
# after the other scripts. read_csv turns blank cells into NA.
library(tidyverse)
survey <- read_csv(file.path("data", "final_data.csv"), show_col_types = FALSE)

# --- setup copied from the group script (part 0.1) ---
# WHAT: theme_set / theme_update give every plot the same look (centred bold titles).
# one look for every plot, with centred titles
theme_set(theme_minimal(base_size = 14) + report_axis_theme())
theme_update(
  plot.title = element_text(face = "bold", hjust = 0.5),
  plot.subtitle = element_text(hjust = 0.5),
  axis.title = element_text(size = 19),
  axis.text = element_text(size = 17),
  plot.title.position = "plot",
  panel.grid.minor = element_blank()
)

freq_levels <- c(
  "Never", "Rarely", "A few times a month", "A few times a week", "Daily"
)
freq_labels <- c("Never", "Rarely", "Monthly", "Weekly", "Daily")
support_levels <- c("Never", "Rarely", "Most of the time", "Always")

# --- helper function copied from the group script (part 0.2) ---
# WHAT: plot_line() draws jittered points (a small random shift so overlapping
# answers can be seen) and the line of best fit with its 95% confidence band.
# jittered points with the line of best fit and its 95% confidence band; the
# answers have only a few values, so the points are jittered. By default y is
# the frequency of AI use for emotional support
plot_line <- function(data, x, y, title, xlab, xbreaks,
                      ylab = "AI use for emotional support",
                      ybreaks = 0:4, ylabels = freq_labels) {
  data |>
    drop_na({{ x }}, {{ y }}) |>
    ggplot(aes(x = {{ x }}, y = {{ y }})) +
    geom_jitter(width = 0.15, height = 0.15, alpha = 0.4, color = "#1b3b5c") +
    geom_smooth(method = "lm", formula = y ~ x, color = "firebrick", fill = "firebrick") +
    scale_x_continuous(breaks = xbreaks) +
    scale_y_continuous(breaks = ybreaks, labels = ylabels) +
    labs(title = title, x = stringr::str_wrap(xlab, width = 43), y = ylab)
}

# --- the five predictors and Y, copied from the group script (part 3.1) ---
# WHAT: match(x, levels) - 1 turns an ordered answer into 0, 1, 2... in the right
# order (never use as.numeric(factor()), it can scramble the order).
#   ai_support_freq = Y;  genai_freq_num = H3;  afford_num = H1;
#   bar_cost = H1 (1 = cost selected as a barrier);  bar_stigma = H2 (1 = fear of judgement selected).
survey <- survey |>
  mutate(
    # frequencies: Never = 0 ... Daily = 4 (Y is the first one)
    ai_support_freq = match(Frequency.AI.used.for.emotional.support, freq_levels) - 1,
    genai_freq_num = match(AI.usage.fraquency, freq_levels) - 1,
    # 0 = could not afford, 1 = with some difficulty, 2 = comfortably;
    # "I'm not sure" and blank stay NA
    afford_num = case_when(
      str_starts(MHP.budget.affordability, "No,") ~ 0,
      str_starts(MHP.budget.affordability, "Yes, but") ~ 1,
      str_starts(MHP.budget.affordability, "Yes, comf") ~ 2
    ),
    # 1 = barrier selected, 0 = not selected, NA = barrier question left blank
    bar_cost = as.numeric(
      str_detect(Access.barrier.to.MHP, fixed("High cost / financial reasons"))
    ),
    bar_stigma = as.numeric(
      str_detect(Access.barrier.to.MHP, fixed("Fear of judgement or social stigma"))
    )
  )

# WHAT: sanity checks. Each answer must have one code only, and the counts must be
# the ones written in the comments (if they are not, something went wrong earlier).
# one code per answer
count(survey, MHP.budget.affordability, afford_num)  # 53 -> 0, 78 -> 1, 44 -> 2, 27 NA
count(survey, Frequency.AI.used.for.emotional.support, ai_support_freq)  # 87, 66, 28, 14, 7
count(survey, AI.usage.fraquency, genai_freq_num)    # 6, 7, 18, 74, 97
count(survey, bar_cost)                              # 1: 91, 0: 86, NA: 25
count(survey, bar_stigma)                            # 1: 23, 0: 154, NA: 25

# 13 people say "No" to using AI for emotional support but report a frequency
# above 0, and 1 says "Yes" but reports 0; they stay in the data
count(survey, AI.used.for.emotional.support, ai_support_freq)

# ==============================================================================
# THE FIVE REGRESSIONS (part 8 of the group script)
# ==============================================================================
# HOW TO READ summary(): look at the row of the predictor. "Estimate" is the slope:
# how much Y changes (on the 0-4 scale) when the predictor goes up by 1. "Pr(>|t|)"
# is the p-value (< 0.05 = unlikely to be chance). confint() gives the 95% interval
# of the slope: if it contains 0, the data are compatible with no effect.
# plot_line() draws the same relation as a picture.

# Y: frequency of AI use for emotional support (0 = Never ... 4 = Daily)
# One linear regression and one plot for each independent variable, so that the
# dependence between Y and each X can be seen on its own. Each line is a simple
# regression: it is not adjusted for the other variables. Y is ordinal (0-4),
# so linear regression is an approximation. A slope is supported by the data
# only if its p-value is small (< 0.05) and the sign is the expected one.

## 8.1 X1 - Costs and access ----

# afford_num: expected sign negative (higher = more affordable help)
fit_afford <- lm(ai_support_freq ~ afford_num, data = survey)
summary(fit_afford)
confint(fit_afford)

plot_line(
  survey, afford_num, ai_support_freq,
  title = "AI use for emotional support by affordability of therapy",
  xlab = "Affordability of therapy (0 = could not afford, 2 = comfortably)",
  xbreaks = 0:2
)

# bar_cost: expected sign positive (cost is a barrier)
fit_cost <- lm(ai_support_freq ~ bar_cost, data = survey)
summary(fit_cost)
confint(fit_cost)

plot_line(
  survey, bar_cost, ai_support_freq,
  title = "AI use for emotional support by cost as a barrier",
  xlab = "Cost as a barrier (0 = not selected, 1 = selected)",
  xbreaks = 0:1
)

## 8.2 X2 - Fear of judgement ----

# expected sign positive for both
fit_judgment <- lm(ai_support_freq ~ No.judgment.AI.advice, data = survey)
summary(fit_judgment)
confint(fit_judgment)

plot_line(
  survey, No.judgment.AI.advice, ai_support_freq,
  title = "AI use for emotional support by AI advice without judgment",
  xlab = "AI advice without judgment (1-5)",
  xbreaks = 1:5
)

fit_stigma <- lm(ai_support_freq ~ bar_stigma, data = survey)
summary(fit_stigma)
confint(fit_stigma)

plot_line(
  survey, bar_stigma, ai_support_freq,
  title = "AI use for emotional support by fear of judgement as a barrier",
  xlab = "Fear of judgement as a barrier (0 = not selected, 1 = selected)",
  xbreaks = 0:1
)

## 8.3 X3 - Familiarity with AI ----

# expected sign positive
fit_familiarity <- lm(ai_support_freq ~ genai_freq_num, data = survey)
summary(fit_familiarity)
confint(fit_familiarity)

plot_line(
  survey, genai_freq_num, ai_support_freq,
  title = "AI use for emotional support by familiarity with AI",
  xlab = "Familiarity with AI (0 = Never, 4 = Daily)",
  xbreaks = 0:4
)

## 8.4 Spearman check for all the ordinal predictors (H1-H5) ----

# WHAT: the scales are ordinal (ordered levels, unequal distances, many ties), so the
# slopes above are checked with Spearman's rank correlation, which uses only the
# ordering of the answers. exact = FALSE because of tied values (it uses the
# t approximation). bar_cost and bar_stigma are 0/1, so they are not included.
# H6 (Spearman, users only) is run in Script 6 below.
# expected: same sign and same decision as the slopes
#   H1  afford_num      rho = +0.121, p = 0.111  (slope +0.158, p = 0.132)
#   H2  no_judgment     rho = +0.426, p < 0.001  (slope +0.316, p < 0.001)
#   H3  genai_freq_num  rho = +0.146, p = 0.038  (slope +0.206, p = 0.009)
#   H4  ses_ladder      rho = +0.071, p = 0.316  (slope +0.032, p = 0.543)
#   H5  support_num     rho = -0.020, p = 0.780  (slope -0.068, p = 0.504)
#   H5  network_size    rho = -0.022, p = 0.754  (slope -0.078, p = 0.452)

# H4: the social ladder as a number (same definition as in the H4 script)
survey$ses_ladder <- as.numeric(survey$Personal.perception.of.social.status)

# H1-H5, one Spearman test per ordinal predictor
cor.test(survey$afford_num, survey$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H1
cor.test(survey$No.judgment.AI.advice, survey$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H2
cor.test(survey$genai_freq_num, survey$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H3
cor.test(survey$ses_ladder, survey$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H4
# H5 variables live in the data frame df (Script 4), so they use df, not survey
cor.test(df$support_num, df$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H5
cor.test(df$network_size, df$ai_support_freq,
         method = "spearman", exact = FALSE)                     # H5


# ##############################################################################
# SCRIPT 6 - HELPFULNESS AND AWARENESS OF RISKS (Marilia's hypotheses H6 and H7)
# ##############################################################################
# This block was in the group's whole script (part 5) and is added here as it was,
# so that the ordered file contains all the hypotheses. It uses objects created
# above: survey (script 5), ai_support_freq (part 3.1), freq_labels and
# plot_line (script 5 helpers). Run it after script 5.

# H6 (descriptive, outside the regression): among people who use AI for emotional
#     support, the more often they use it, the less helpful they find its advice
#     (expected sign: negative).
# H7 (descriptive): most people who use AI for emotional support are aware of its
#     risks: privacy, unsafe advice in a crisis, and constant validation instead of
#     honest feedback.
# Both use only the people who answered "Yes" to using AI for emotional support.

## 8.1 Respondents ----

users <- survey |> filter(AI.used.for.emotional.support == "Yes")
nrow(users)  # 103

# users with both a frequency and a helpfulness score
helpful_data <- users |>
  drop_na(ai_support_freq, Perception.helpful.AI.support)
nrow(helpful_data)  # 100

## 8.2 Frequency of use and helpfulness (H6) ----

# simple linear regression: helpfulness (1-5) on the frequency of use (0-4)
m_helpful <- lm(Perception.helpful.AI.support ~ ai_support_freq, data = helpful_data)
summary(m_helpful)
confint(m_helpful)
# expected: coefficient +0.22 (95% CI 0.06 to 0.39), p = 0.009, R-squared = 0.07, n = 100
# the sign is POSITIVE, the opposite of the expected sign: H6 is contradicted

# boxplot of helpfulness for each level of frequency, with the single answers
helpful_data |>
  mutate(frequency = factor(ai_support_freq, levels = 0:4, labels = freq_labels)) |>
  ggplot(aes(x = frequency, y = Perception.helpful.AI.support)) +
  geom_boxplot(fill = "lightsteelblue", outlier.shape = NA) +
  geom_jitter(width = 0.15, height = 0.1, alpha = 0.4) +
  labs(
    title = "Perceived helpfulness of AI support by frequency of use",
    subtitle = "People who use AI for emotional support",
    x = "Frequency of AI use for emotional support",
    y = "Perceived helpfulness (1-5)"
  )

# Spearman correlation between frequency and helpfulness, users only (the method
# written in the shared analysis plan for H6: rho, p-value and N)
spearman_helpful <- cor.test(
  helpful_data$ai_support_freq, helpful_data$Perception.helpful.AI.support,
  method = "spearman", exact = FALSE   # exact = FALSE because of tied scores
)
spearman_helpful
nrow(helpful_data)  # N = 100
# expected: rho = +0.26, p = 0.009, N = 100 (positive: the opposite of the expected sign)

# scatter plot with the line of best fit (plot_line helper)
plot_line(
  helpful_data, ai_support_freq, Perception.helpful.AI.support,
  title = "Perceived helpfulness of AI support by frequency of use",
  xlab = "Frequency of AI use for emotional support (0 = Never, 4 = Daily)",
  xbreaks = 0:4, ylab = "Perceived helpfulness (1-5)", ybreaks = 1:5, ylabels = 1:5
)

## 8.3 Awareness of risks (H7) ----

# each risk is a score from 1 to 5; a median above the neutral score (3) means
# that most users agree the risk exists
risk_labels <- c(
  Concerns.AI.privacy = "Privacy",
  Unsafe.AI.risks = "Unsafe advice\nin a crisis",
  AI.pleasing.bias = "Constant validation\n(pleasing bias)"
)

risk_long <- users |>
  pivot_longer(all_of(names(risk_labels)), names_to = "risk", values_to = "score") |>
  drop_na(score) |>
  mutate(risk = factor(risk, levels = names(risk_labels)))

# for each risk: n, mean, median and the percentage who agree (score 4 or 5)
risk_long |>
  group_by(risk) |>
  summarise(
    n = n(),
    mean = round(mean(score), 2),
    median = median(score),
    pct_agree_4_5 = round(100 * mean(score >= 4), 1)
  )
# expected (n = 103 each): privacy mean 3.32, median 3, 48.5 % agree;
# unsafe advice mean 3.61, median 4, 52.4 %; pleasing bias mean 3.49, median 4, 57.3 %

# 95% confidence interval of each percentage (exact binomial interval, binom.test),
# as the shared analysis plan asks for H7; the denominator is n
risk_ci <- risk_long |>
  group_by(risk) |>
  summarise(
    n = n(),
    k = sum(score >= 4),
    pct_agree_4_5 = round(100 * k / n, 1),
    ci_low  = round(100 * binom.test(k, n)$conf.int[1], 1),
    ci_high = round(100 * binom.test(k, n)$conf.int[2], 1)
  )
risk_ci
# expected: privacy 50/103 = 48.5 % [38.6; 58.6]; unsafe advice 54/103 = 52.4 % [42.4; 62.4];
# pleasing bias 59/103 = 57.3 % [47.2; 67.0]

ggplot(risk_long, aes(x = risk, y = score)) +
  geom_hline(yintercept = 3, linetype = "dashed", color = "firebrick") +
  geom_boxplot(fill = "tan", outlier.shape = NA) +
  geom_jitter(width = 0.15, height = 0.1, alpha = 0.4) +
  scale_x_discrete(labels = risk_labels) +
  labs(
    title = "Awareness of AI risks among people who use AI for emotional support",
    subtitle = "The dashed line is the neutral score (3)",
    x = NULL, y = "Agreement that the risk exists (1-5)"
  )


# ##############################################################################
# SCRIPT 7 - CONFIDENCE INTERVALS FOR THE REPORT (ADDED)
# This block only prints the 95% intervals of models fitted in scripts 3 and 4; run it after them.
# ##############################################################################

## A. Confidence intervals for the report ----
# 95% confidence intervals of the coefficients of four models fitted earlier: they
# only print results, they do not change the models. m_total and m_afford come from
# script 3 (social ladder); fit_simple and fit_network come from script 4 (support).
confint(m_total)      # script 3: AI use on the ladder, with age and gender
confint(m_afford)     # script 3: affordability on the ladder, with age and gender
confint(fit_simple)   # script 4: AI use on how often there is someone to talk to
confint(fit_network)  # script 4: AI use on the size of the support network
# expected 95% intervals of the main coefficient (from a check outside R):
# ladder -> use [-0.082; 0.130] (197 people); ladder -> affordability [0.068; 0.213];
# someone to talk to [-0.269; 0.133] (202 people); network size [-0.283; 0.127] (200)


# ==============================================================================
# PART 2 - QUALITATIVE ANALYSIS (scripts 8 and 9)
# ==============================================================================


# ##############################################################################
# SCRIPT 8 - QUALITATIVE PART: USERS AGAINST NON-USERS
# Compares people who use AI for emotional support with people who do not.
# ##############################################################################

# ==============================================================================
# QUALITATIVE PART: USERS AGAINST NON-USERS (last script of the set) ----
# ==============================================================================
# The survey has no free-text answers, so this is a content analysis of the
# CLOSED answers: each answer option is a code, and the codes are compared
# between people who use AI for emotional support ("Users") and people who do
# not ("Non-users"). Three exploratory questions:
#   Q1. What do people use AI for?
#   Q2. Does AI work as a bridge towards people or as a substitute for them?
#   Q3. How much do people trust AI (items not used in the main model)?
# This script works on its own data frame `d`, read from the clean CSV. The
# percentages are over the whole group (all users or all non-users), blank
# answers included. The tests in Q3 are indicative only: no
# correction for multiple comparisons.
#
#   A. Groups and helper functions
#   B. Q1 - What do people use AI for?
#   C. Q2 - Bridge or substitute?
#   D. Q3 - Trust in AI
#

## A. Groups and helper functions ----

# --- QUALITATIVE ANALYSIS ---
# Load packages
# the tidyverse gives the plot functions (ggplot2) used below
library(tidyverse)

# read the clean file saved by the cleaning script (script 1): stringsAsFactors = FALSE keeps text as
# text, na.strings says that the text "NA" is a missing value, and
# fileEncoding = "UTF-8" reads special characters correctly
d <- read.csv(file.path("data", "final_data.csv"), stringsAsFactors = FALSE, na.strings = "NA", fileEncoding = "UTF-8")
# the curly apostrophes in the text

# the two groups, from the Yes/No question on using AI for emotional support
# (13 people answer "No" but report a frequency above 0, and 1 answers "Yes"
# but reports Never: they stay in the group they chose)
d$group <- ifelse(d$AI.used.for.emotional.support == "Yes", "User", "Non-user")
# d$gruppo create a new column called group inside d
# ifelse(condition, if true, if false) examines each row: 
# if AI.used.for.emotional.support is "Yes", it writes "User"
# otherwise, it writes "Non-user"

# quick checks: number of respondents (202) and size of each group
# (User 103, Non-user 99)
nrow(d) # count the rows in the table (the respondents)
table(d$group) # count how many people are in each group

# the size of each group: the denominator of the percentages below
n_users    <- sum(d$group == "User") # this command reads through every line
# if "user" is present in a line, it returns TRUE and includes it in the sum()
n_nonusers <- sum(d$group == "Non-user") # the same logic applies to the 
# other group non-users

# Two helper functions are defined here and used for every question below:
#   count_hits() counts the people of one group who chose an option;
#   make_table() builds a table with one row per option (counts and %).
# An option is found by a short piece of its text, matched literally
# (fixed = TRUE). One person can tick several options, so the percentages of a
# question can add up to more than 100.
# HELPER FUNCTIONS (run once; they print nothing)
# count_hits(): number of people of `group` whose answer in `column` contains
# the text `word`
count_hits <- function(column, word, group) {
  sum(d$group == group & grepl(word, column, fixed = TRUE))
}
# make_table(): `words` are the pieces of text that identify the options and
# `labels` are the readable names shown in the table and in the plots
make_table <- function(column, words, labels) {
  # for each option, the number of users and of non-users who chose it (sapply
  # repeats count_hits() for every option; unname() drops the names)
  users    <- unname(sapply(words, function(w) count_hits(column, w, "User")))
  nonusers <- unname(sapply(words, function(w) count_hits(column, w, "Non-user")))
  # the table: option, counts, and percentages (count / size of the group)
  data.frame(
    Option       = labels,
    Users        = users,
    Nonusers     = nonusers,
    Pct_users    = round(100 * users / n_users, 1),
    Pct_nonusers = round(100 * nonusers / n_nonusers, 1)
  )
}

# plot_groups(): bars for two columns of a table, users against non-users.
# tab = the table, col_users / col_nonusers = names of the two columns to plot
#  Horizontal bar chart: users (blue) vs. non-users (orange)
plot_groups <- function(tab, col_users, col_nonusers, title, digits = 1, x_limits = NULL) {
  # long format: one row per option and group, as ggplot needs
  long <- data.frame(
    Option = rep(tab$Option, 2),
    Group  = rep(c("Users", "Non-users"), each = nrow(tab)),
    Value  = c(tab[[col_users]], tab[[col_nonusers]])
  )
  # the options are listed in reverse so that the first one is at the top
  long$Option <- factor(long$Option, levels = rev(tab$Option))   # first option at the top
  long$Group  <- factor(long$Group, levels = c("Users", "Non-users"))
  # the bars: users and non-users side by side, with the value written at the end
  # of each bar (hjust moves the label outside the bar)
  ggplot(long, aes(x = Value, y = Option, fill = Group)) +
    geom_col(position = position_dodge(width = 0.8), width = 0.75) +
    geom_text(aes(label = if (digits == 2) sprintf("%.2f", Value) else as.character(round(Value, digits))),
              position = position_dodge(width = 0.8), hjust = -0.15, size = 5) +
    # colours and layout: extra room on the right of the plot for the labels, the
    # legend above the plot so it never covers the bars
    scale_fill_manual(values = c("Users" = "lightblue", "Non-users" = "orange")) +
    scale_x_continuous(limits = x_limits, expand = expansion(mult = c(0, 0.12))) +
    labs(title = title, x = NULL, y = NULL, fill = NULL) +
    theme_minimal(base_size = 14) + report_axis_theme() +
    theme(legend.position = "top",
          panel.grid.major.y = element_blank(),
          plot.title = element_text(face = "bold"))
}


## B. Q1 - What do people use AI for? ----

# --- QUESTION 1: WHAT DO PEOPLE USE AI FOR? ---
# how many users chose "career or academic" (a quick check of count_hits;
# expected: 62)
count_hits(d$Which.situation.used.AI, "career or academic", "User") #quanti utenti hanno scelto 'career or academic'

# table of the 5 situations where AI was used, users against non-users
# expected counts users / non-users: career 62 / 28, everyday 35 / 7,
# relationships 44 / 0, venting 40 / 2, exploring 37 / 2
# (percentages over the whole group: users 103, non-users 99)
tab1 <- make_table(
  d$Which.situation.used.AI,
  c("career or academic", "Everyday life", "personal relationships",
    "Vented", "without feeling judged"),
  c("Career / academic choices", "Everyday choices and goals",
    "Relationships and conflicts", "Venting stress or anxiety",
    "Exploring feelings without judgement")
)

tab1 
#to view the table. it shows, for each of the 5 situations in which AI is used, how many people chose it and which group they belong to
#results: practical choices are more frequent. emotional situations come almost only from users. the two overlap.

# plot of the table (counts), saved as a PNG
#to do the graph
plot_groups(tab1, "Users", "Nonusers", "Situations in which AI is used (number of mentions)")
ggsave(file.path("output", "graph_question1.png"), width = 10, height = 5.5, dpi = 200)
ggsave(file.path("output", "graph_question1.pdf"), width = 10, height = 5.5)


# profile of the users: practical uses (career, everyday), emotional uses
# (relationships, venting, exploring feelings), or both. grepl() gives TRUE if
# the answer contains the text; the three tests are joined with | (or)
#profiles of users: emotional, practical, or both
emotional <- grepl("Vented", d$Which.situation.used.AI, fixed = TRUE) | #gives true if they choose at least an emotional situation
  grepl("without feeling judged", d$Which.situation.used.AI, fixed = TRUE) |
  grepl("personal relationships", d$Which.situation.used.AI, fixed = TRUE)
practical <- grepl("career or academic", d$Which.situation.used.AI, fixed = TRUE) | #true if they choose a practical situation
  # practical uses, in the same way
  grepl("Everyday life", d$Which.situation.used.AI, fixed = TRUE)
is_user <- d$group == "User" #true if the person is in the user group

# number of users in each profile; ! means "not". Expected: both 43,
# practical only 29, emotional only 26, neither 5 (this includes the users
# who left the question blank)
#sum the results
sum(is_user & emotional & practical)
sum(is_user & !emotional & practical)
sum(is_user & emotional & !practical)
sum(is_user & !emotional & !practical)


## C. Q2 - Bridge or substitute? ----
# Does AI replace talking to people or does it prepare the conversation with them?

#--- PART 2 - QUESTION 2: DOES AI REPLACE PEOPLE OR WORK AS A BRIDGE? -----------------

# 2a. role of AI in personal decisions
# expected % users: 56.3, 31.1, 7.8, 4.9; non-users: 27.3, 9.1, 2.0, 61.6
#the second (a) tab shows how AI is used for decisions
tab2a <- make_table(
  d$AI.decision.role,
  c("purely to brainstorm", "already made up", "rely heavily", "personal decisions"),
  c("Brainstorm, I decide", "Confirm my own decision", "Rely on AI to choose", "No use")
)
tab2a
# to view the table. it shows, for each of the 4 ways of using AI in decisions, how many people chose it and which group they belong to
# results: most users use AI only to brainstorm and keep the final decision. very few rely on AI to choose for them. non-users mostly did not use AI for personal decisions.

# 2b. what happens to talking with people after using AI
# expected % users: 47.6, 41.7, 5.8, 4.9; non-users: 16.2, 5.1, 2.0, 76.8
#the second (b) tab shows the effect on the talking with people
tab2b <- make_table(
  d$Post.AI.human.sharing,
  c("affect my human", "clear my head", "reduces my need", "personal matters"),
  c("No effect", "Clears my head, still need a person", "Reduces need for people", "No use")
)

tab2b
# to view the table. it shows, for each of the 4 effects on talking to people, how many people chose it and which group they belong to
# results: most users say AI does not change their relationships or that it helps them think but they still need a real person. very few say it reduces their need for people.

# 2c. first reaction to a personal dilemma
# expected counts users / non-users: open an AI 33 / 9, journal 28 / 22,
# wait 25 / 55, search online 12 / 13
#the second (c) table shows the first eaction to a personal dilemma
tab2c <- make_table(
  d$Personal.dilemma.reaction,
  c("Open an AI", "Write down", "Wait until", "Search for similar"),
  c("Open an AI tool", "Journal / handle alone", "Wait for a trusted person", "Search online")
)

tab2c
# to view the table. it shows, for each of the 4 first reactions to a personal dilemma, how many people chose it and which group they belong to
# results: users most often open an AI tool first, while non-users mostly wait for a trusted person. journaling and searching online are chosen by both groups.

# three plots, one per table (percentages of each group), each saved as a PNG
#how to do the plots and save them

#graph 2a: role in the decisions
plot_groups(tab2a, "Pct_users", "Pct_nonusers", "Role in decisions (% of group)")
ggsave(file.path("output", "graph_question2a.png"), width = 10, height = 5.5, dpi = 200)
ggsave(file.path("output", "graph_question2a.pdf"), width = 10, height = 5.5)

#graph 2b: effect on the talking with people
plot_groups(tab2b, "Pct_users", "Pct_nonusers", "Effect on talking to people (% of group)")
ggsave(file.path("output", "graph_question2b.png"), width = 10, height = 5.5, dpi = 200)
ggsave(file.path("output", "graph_question2b.pdf"), width = 10, height = 5.5)

#graph 2c: first reaction on a dilemma
plot_groups(tab2c, "Pct_users", "Pct_nonusers", "First reaction to a personal dilemma (% of group)")
ggsave(file.path("output", "graph_question2c.png"), width = 10, height = 5.5, dpi = 200)
ggsave(file.path("output", "graph_question2c.pdf"), width = 10, height = 5.5)


## D. Q3 - Trust in AI ----

#--- PART 3 - QUESTION 3:TRUST (MEANS AND TEST)---------------------------------------

# the 4 questions (1-5 scale) not used in the main model: column names
#names of the 4 cols to analyze
items <- c("Prefer.AI.over.people", "AI.perceived.objectivity",
           "Regular.AI.coping", "No.judgment.AI.advice")

# readable names for the table and the plot, in the same order
#readable names for the tab and the graph, in the same order
item_labels <- c("Prefer AI over people", "AI seen as objective",
                 "AI as regular coping", "AI advice feels non-judgemental")

# table of the means in each group and the Mann-Whitney test (wilcox.test with
# two groups), which compares the groups without assuming a normal distribution
#tab of the means
tab3 <- data.frame(
  Option   = item_labels,
  # mean score of users, ignoring blank answers (na.rm = TRUE)
  Users    = sapply(items, function(v) round(mean(d[[v]][d$group == "User"], na.rm = TRUE), 2)),
  # mean score of non-users
  Nonusers = sapply(items, function(v) round(mean(d[[v]][d$group == "Non-user"], na.rm = TRUE), 2)),
  # p-value of the test for each item
  p_value  = sapply(items, function(v) wilcox.test(d[[v]] ~ d$group, exact = FALSE)$p.value),
  row.names = NULL
)
# the p-values are written in scientific notation (for example 6.3e-12 means
# 0.0000000000063) with 2 significant digits
tab3$p_value <- format(tab3$p_value, scientific = TRUE, digits = 2)

# expected means users / non-users: prefer 2.50 / 1.42, objective 2.50 / 1.87,
# coping 2.00 / 1.11, no judgement 2.98 / 1.84; all p-values below 0.001
tab3
# to view the table. it shows, for each of the 4 items (scale 1-5), the mean score of users and non-users, and the p-value of the Mann-Whitney test
# results: users score higher than non-users on all 4 items (all p-values below 0.001). they find AI more objective and less judgemental and use it more as a regular coping strategy.
# even among users the means stay at or below the midpoint of 3, so AI is trusted more but not preferred to people.

# plot of the means (the scale goes from 1 to 5), saved as a PNG
#how to to the graph
plot_groups(tab3, "Users", "Nonusers", "Mean agreement (scale 1-5)", digits = 2, x_limits = c(0, 5))
ggsave(file.path("output", "graph_question3.png"), width = 10, height = 5.5, dpi = 200)
ggsave(file.path("output", "graph_question3.pdf"), width = 10, height = 5.5)


# ##############################################################################
# SCRIPT 9 - COMPARISON TABLE FOR THE QUALITATIVE PART AND FISHER TEST (ADDED)
# This block only ADDS output at the end; it does not change any code above.
# It needs the objects created by the earlier scripts, so run it last.
# ##############################################################################

## A. Comparison table: barriers, affordability and support network ----
# It produces the figures used in the table that links the qualitative part to
# the hypotheses (barriers, affordability and support network, users against
# non-users), plus one Fisher test. It uses the table d, the column group and the
# function count_hits() of script 8.
# Unlike make_table() of script 8, the percentages here are over the VALID answers
# of each group: people who left the question blank (or with only a space) are not
# counted in the denominator. This is the rule used in the report.

# like make_table(), but the denominator is the number of valid answers in each
# group (not blank, not only a space)
make_table_valid <- function(column, words, labels) {
  valid <- !is.na(column) & trimws(column) != ""
  valid_users    <- sum(valid & d$group == "User")
  valid_nonusers <- sum(valid & d$group == "Non-user")
  users    <- unname(sapply(words, function(w) count_hits(column, w, "User")))
  nonusers <- unname(sapply(words, function(w) count_hits(column, w, "Non-user")))
  data.frame(
    Option       = labels,
    Users        = users,
    Nonusers     = nonusers,
    Pct_users    = round(100 * users / valid_users, 1),
    Pct_nonusers = round(100 * nonusers / valid_nonusers, 1)
  )
}

# barriers to therapy: cost and fear of judgement (H1 and H2)
tab_barriers <- make_table_valid(
  d$Access.barrier.to.MHP,
  c("High cost / financial reasons", "Fear of judgement or social stigma"),
  c("Cost as a barrier", "Fear of judgement as a barrier")
)
# affordability of private sessions: "No, ..." = could not afford them (H1)
tab_afford <- make_table_valid(
  d$MHP.budget.affordability, "No,", "Could not afford regular sessions"
)
# support network: who the person can count on (AI, friends, family)
tab_network <- make_table_valid(
  d$Personal.support.network,
  c("Artificial Intelligence", "Friends", "Family"),
  c("AI in the support network", "Friends in the support network",
    "Family in the support network")
)

# the three tables in one: the table that links the results to the hypotheses
link_tab <- rbind(tab_barriers, tab_afford, tab_network)
link_tab
# expected counts users / non-users and % of valid answers: cost 44 / 47
# (47.3% / 56.0%), fear of judgement 16 / 7 (17.2% / 8.3%), could not afford
# 21 / 32 (21.0% / 33.0%), AI in network 50 / 0 (49.5% / 0%), friends 89 / 93,
# family 67 / 56

# among users who answered both questions: do those who fear judgement use AI
# more often to explore feelings without feeling judged?
users_both <- d$group == "User" &
  !is.na(d$Access.barrier.to.MHP) & trimws(d$Access.barrier.to.MHP) != "" &
  !is.na(d$Which.situation.used.AI)
fear     <- grepl("Fear of judgement or social stigma", d$Access.barrier.to.MHP[users_both], fixed = TRUE)
explores <- grepl("without feeling judged", d$Which.situation.used.AI[users_both], fixed = TRUE)
# 2 x 2 table and Fisher's exact test, which is suited to small counts
fear_table <- table(fear = fear, explores = explores)
fear_table
# expected: fear = TRUE: 10 yes, 6 no (62.5%); fear = FALSE: 25 yes, 51 no (32.9%)
fisher.test(fear_table)$p.value  # expected: 0.045 (indicative, not corrected)

# save the table (remove the # in front of the line to write the file)
# write.csv(link_tab, "tab_link.csv", row.names = FALSE)

# Export the H4 and H5 relationships shown in the report using the same
# plot_line helper and the variables used for their unadjusted analyses.
h4_plot <- plot_line(survey, ses_ladder, ai_support_freq,
  title = "AI use for emotional support by perceived social status",
  xlab = "Social ladder (1 = lowest, 10 = highest)", xbreaks = 1:10)
h5_plot <- plot_line(df, support_num, ai_support_freq,
  title = "AI use for emotional support by having someone to talk to",
  xlab = "How often there is someone to talk to (0 = Never, 3 = Always)",
  xbreaks = 0:3)
ggsave(file.path("output", "h4_social_status.pdf"), h4_plot, width = 7, height = 7)
ggsave(file.path("output", "h5_human_support.pdf"), h5_plot, width = 7, height = 7)

# Finish the multi-page graphics device before copying the vector graphics used
# by LaTeX. The tracked images let the report compile without running R first.
while (grDevices::dev.cur() > 1) grDevices::dev.off()
dir.create("images", showWarnings = FALSE, recursive = TRUE)
report_plots <- c("plots.pdf", "h4_social_status.pdf", "h5_human_support.pdf",
                  "graph_question1.pdf", "graph_question2a.pdf",
                  "graph_question2b.pdf", "graph_question2c.pdf", "graph_question3.pdf")
if (!all(file.copy(file.path("output", report_plots), file.path("images", report_plots), overwrite = TRUE))) {
  stop("Could not copy one or more report plots into images/.")
}

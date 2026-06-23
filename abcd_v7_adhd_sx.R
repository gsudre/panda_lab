library(dplyr)
library(tidyr)

data <- read.table('~/data/toy_abcd_v7/mh_p_ksads__adhd_toy.csv',
                   sep=',', header=TRUE)

# Define ADHD symptom criteria (including 'or' logic)
inattentive_symptoms <- c(
  "mh_p_ksads__adhd__mistake__pres_sx", # Often makes careless mistakes
  "mh_p_ksads__adhd__notlisten__pres_sx", # Often doesn't seem to listen
  "mh_p_ksads__adhd__flwinstr__pres_sx", # Difficulty following instructions
  "mh_p_ksads__adhd__orgtask__pres_sx", # Difficulty organizing tasks
  "mh_p_ksads__adhd__avoid__task__pres_sx", # Avoids tasks requiring attention
  "mh_p_ksads__adhd__loses__pres_sx", # Often loses things
  "mh_p_ksads__adhd__forget__pres_sx", # Forgetful in daily activities
  "mh_p_ksads__adhd__sustattn__grdschl__pres_sx", # Difficulty sustaining attention (or since elementary school)
  "mh_p_ksads__adhd__distract__grdschl__pres_sx"  # Easily distracted (or since elementary school)
)

hyperactive_symptoms <- c(
  "mh_p_ksads__adhd__fidget__pres_sx", # Fidgets
  "mh_p_ksads__adhd__hypractv__pres_sx", # Runs or climbs excessively
  "mh_p_ksads__adhd__motor__pres_sx", # Acts like driven by a motor
  "mh_p_ksads__adhd__quiet__pres_sx", # Difficulty playing quietly
  "mh_p_ksads__adhd__blurt__pres_sx", # Blurts out answers
  "mh_p_ksads__adhd__wait__pres_sx", # Difficulty waiting turn
  "mh_p_ksads__adhd__interrupt__pres_sx", # Often Interrupts or intrudes
  "mh_p_ksads__adhd__talkexcess__pres_sx", # Often talks excessively
  "mh_p_ksads__adhd__seat__grdschl__pres_sx"  # Difficulty remaining seated (or since elementary school)
)

data = data[!is.na(data$mh_p_ksads__adhd__impfunct__pres_sx),]
df <- data %>%
  rowwise() %>%
  mutate(
    sx_inatt = if (mh_p_ksads__adhd__impfunct__pres_sx == 1) {
      sum(c_across(all_of(inattentive_symptoms)) == 1, na.rm = TRUE)
    } else {
      0
    },
    sx_hi = if (mh_p_ksads__adhd__impfunct__pres_sx == 1) {
      sum(c_across(all_of(hyperactive_symptoms)) == 1, na.rm = TRUE)
    } else {
      0
    }
  ) %>%
  ungroup() %>%
  select(sx_inatt, sx_hi)

# Convert back to data frame
df = cbind(as.data.frame(data[, c("participant_id", "session_id")]), df)
# Check that child's inattentive symptoms are not primarily due to his or her
# generalized anxiety disorder
df[, 'RO_GAD'] = ifelse(data$mh_p_ksads__adhd__ruleoutgad__pres_sx == 1, 1,
                     ifelse(data$mh_p_ksads__adhd__ruleoutgad__pres_sx == 0, 0, NA))

# Classify ADHD type or 'controls'
df$adhd_type <- ifelse(df$sx_inatt >= 6 & df$sx_hi >= 6, 'Combined-type',
                         ifelse(df$sx_inatt >= 6, 'Predominantly Inattentive',
                                ifelse(df$sx_hi >= 6, 'Predominantly Hyperactive/Impulsive', 'controls')))

write.csv(df, "~/data/toy_abcd_v7/adhd_sx.csv",
          row.names = FALSE)
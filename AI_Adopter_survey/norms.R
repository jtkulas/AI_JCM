names <- read.csv("data/AI+Adoption_partialdata.csv")[1,]
data <- read.csv("data/AI+Adoption_partialdata.csv")[-c(1:4),]  ## subset rows when get responses

recode_map <- c(
  "Strongly disagree"          = 1,
  "Somewhat disagree"          = 2,
  "Neither agree nor disagree" = 3,
  "Somewhat agree"             = 4,
  "Strongly agree"             = 5
)

data[20:85] <- lapply(data[20:85], function(x) unname(recode_map[x]))

#Remove incomplete data rows
data$missing <- rowSums(is.na(data))
data <- data[data$missing < 25,]

vars <- c("chat_ES_1",
          "SME_ES_6",
          "chat_ES_4",
          "chat_ES_5",
          "SME_ES_2",
          "SME_ES_1",
          "GENIE_EF_4",
          "chat_PI_1",
          "chat_PI_3",
          "chat_PI_4",
          "chat_PI_6",
          "SME_PI_4",
          "SME_PI_5",
          "GENIE_PI_2",
          "GENIE_CO_6",
          "GENIE_CO_2",
          "chat_CO_6",
          "SME_CO_6",
          "chat_CO_7",
          "SME_CO_2",
          "SME_CO_4"
)

library(dplyr)
# Use all_of() if every variable MUST exist (throws an error if one is missing)
norms <- data |> 
  select(all_of(vars))

write.csv(norms,"AI_Adopter_survey/norms.csv")

ES <- rowMeans(norms[1:6], na.rm=TRUE)
hist(ES)

library(httr2)
library(readr)
library(jsonlite)
library(tidyverse)
library(dplyr)
library(ggplot2)


access_key <- function(){
  api_key <- "579b464db66ec23bdd000001b9846ecc23f5482e5332dff473d430a9"
  value <- api_key
  return(value)
}



fetch_data <- function(){
  api_key_value <- access_key()
  url_text<- paste("https://api.data.gov.in/resource/7eb6db13-d661-4033-8775-0fa42b9dd35b?api-key=",api_key_value,"&format=json", sep ="")
  the_request <- request(url_text)
  returned_response <- req_perform(the_request)
  
  if(returned_response$status == 200){
    return(return(resp_body_json(returned_response, simplifyVector = TRUE)))
  }
  
}

temp <- fetch_data()
df <- temp$records
df$sl_no_col_1_ <- NULL 
names(df) <- c("crime_head", "cases_stolen", "cases_recovered",
               "pct_recovery_cases", "value_stolen_lakhs",
               "value_recovered_lakhs", "pct_recovery_value")
df <- df |>
  mutate(across(-crime_head, as.numeric))
df <- df |>
  filter(crime_head != "Total Property Stolen / Recovered")
recovery_chance_for_the_crime_head <- c()
count_of_distinct_crime_head <- nrow(df)
for (each in 1:count_of_distinct_crime_head) {
  # Considering or modelling "probability of number of recovery made for a crime head = recorded number of recoveries for that crime head" as binomial distribution 
  # Calculating MLE for the binomial parameter p which is nothing but the recovery bias for the crime head
    maximum_liklihood_estimator_p <- df$cases_recovered[each] / df$cases_stolen[each]
    recovery_chance_for_the_crime_head <- c(recovery_chance_for_the_crime_head, maximum_liklihood_estimator_p)
}
df["recovery_bias_for_the_crime_head"] <- recovery_chance_for_the_crime_head


p <- ggplot(df, aes(x = reorder(crime_head, recovery_bias_for_the_crime_head),
                    y = recovery_bias_for_the_crime_head)) +
  geom_col(fill = "steelblue") +
  geom_text(aes(label = round(recovery_bias_for_the_crime_head, 3)),
            hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_y_continuous(limits = c(0, 1), expand = expansion(mult = c(0, 0.05))) +
  labs(title = "Recovery bias (MLE of p) by crime head",
       x = "Crime head",
       y = "Recovery bias (recovered / stolen)") +
  theme_minimal()

ggsave("C:/Users/Meemi/Desktop/recovery_bias_bar.png", plot = p,
       width = 8, height = 5, dpi = 300)
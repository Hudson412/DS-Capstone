library(tidyverse)
library(tidytext)
library(textdata)

# 1. F45 Fitness's mission statement
mission <- "F45 Training is a global fitness community specializing in innovative, high-intensity group workouts that are fast, fun, and results-driven. We are unlike other fitness gyms near you. With our vast content library of thousands of unique training movements, our functional fitness training classes continuously evolve so virtually no two workouts are ever the same! The motivation and encouragement in a group training facility creates a pulsing, upbeat environment where goals are met and exceeded. Our goal is to create a community and sanctuary with welcoming and encouraging trainers. We do not have mirrors, mics, or egos and our studios are consistent with a clean brand design & layout. At F45 Training, our members are supported by the sustainability of our workouts over time. We offer all members access to their own free personal nutrition program to achieve health objectives with daily meal plans, tracking, and community support. Welcome to the F45 Challenge!"

# 2. Load lexicon
vad <- lexicon_nrc_vad()
names(vad) <- c("word", "valence", "arousal", "dominance")

# 3. Turn the text into one word per row
words <- tibble(text = mission) |>
  unnest_tokens(word, text)

# 4. Remove filler words like "the", "and", "is"
words <- words |>
  anti_join(get_stopwords(), by = "word")

# 5. Remove the company's own name
words <- words |>
  filter(word != "f45", word != "fitness")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "f45 fitness")

brand_scores
write_csv(scored_words |> mutate(brand = "f45 fitness"), "DS Data/scored/f45_fitness_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/F45 Top 45.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "f45 fitness") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/f45_fitness_songs.csv")


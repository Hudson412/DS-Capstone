library(tidyverse)
library(tidytext)
library(textdata)

# 1. Air France-KLM's mission statement
mission <- "At the forefront of a more responsible European aviation, we unite people for the world of tomorrow. Our pioneering spirit is now, more than ever before, a central part of the Air France-KLM Group's DNA. While Air France and KLM opened up the first routes of commercial aviation, it is our continued desire for exploration and progress that has enabled us to become the largest airline Group in Europe. Over the years, our geographical roots, our culture of innovation, and our boldness have helped us to become an iconic Group with emblematic brands that are known throughout the world. The bridges we create between Europe and the rest of the world help to boost economies and allow us to share our way of life and our history. We bring people and cultures together, help to open up the world, facilitate international exchanges, and encourage tolerance. Our 80,000 employees are our greatest strength. We work together to offer our customers travel options that best meet their needs and most closely reflect their values. In an ever-changing world, we are committed to creating a more sustainable, responsible, and inclusive aviation industry that respects people of all genders as well as the planet. We must continue to bring the whole world within reach for everyone. Air travel makes it easy to discover new places and brings people together. We reunite families and connect millions of people all over the world. We want to pass the unique experience of flying on to future generations so that they can discover the world while travelling more responsibly. Our purpose is to keep the adventurous spirit of the Air France-KLM Group alive. Whatever the purpose of your trip, the adventure begins on board our aircraft."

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
  filter(word != "air", word != "france", word != "klm")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "air france-klm")

brand_scores

write_csv(scored_words |> mutate(brand = "air france-klm"), "DS Data/scored/air_france-klm_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Air France-KLM Orange Pride.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "air france-klm") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/air_france-klm_songs.csv")


library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "About Sephora We believe that beauty thrives in diversity and discovery. Our purpose is to champion a world of inspiration and inclusion where everyone can celebrate their beauty. Heritage From the very beginning, our founder believed that Sephora could not only disrupt beauty retail but be a positive force in the world. Our joy comes from delivering a curated and personalized experience for our customers, giving them the freedom to explore their beauty. Across our retail stores, offices, and DCs, it is our people who bring the Sephora magic to life every day. Our shared purpose and values make the biggest difference in our business. Product Selection At Sephora, our commitment is to offer the most unique and diverse selection in prestige beauty. As part of the LVMH family, the world's leading luxury goods group, Sephora is a powerful presence in markets around the world, continuously disrupting the prestige beauty retail industry."   # CHANGE

# 2. Load lexicon
vad <- lexicon_nrc_vad()
names(vad) <- c("word", "valence", "arousal", "dominance")

# 3. Turn the text into one word per row
words <- tibble(text = mission) |>
  unnest_tokens(word, text)

# 4. Remove filler words like "the", "and", "is"
words <- words |>
  anti_join(get_stopwords(), by = "word")

# 5. Remove the company's own name (one line per word in the name)
words <- words |>
  filter(word != "sephora")          # CHANGE


# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "sephora")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "sephora",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Sound of Sephora.csv") |>   # CHANGE
  mutate(brand = "sephora") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/sephora_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/sephora_songs.csv")          # CHANGE


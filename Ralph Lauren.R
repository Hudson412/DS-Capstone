library(tidyverse)
library(tidytext)
library(textdata)

# 1. Ralph Lauren' mission statement
mission <- "For nearly 60 years, Ralph Lauren has inspired people to dream and step into cinematic worlds that are both inclusive and aspirational, allowing us to build lasting connections with consumers across generations and geographies. At the heart of our product strategy is Ralph’s vision that is rooted in quality, timelessness and authenticity. Whether shopping in Shanghai, London, Paris or New York, we deliver consistent, elevated and digitally connected experiences to consumers around the world. Our Enablers underpin the successful execution of our strategy: Best in class talent Industry-leading, agile operations Advanced technology, data, AI and analytics Resiliency of our partners, communities and natural resources Maintaining a powerful balance sheet. To inspire the dream of a better life through authenticity and timeless style. For more than 50 years, Ralph Lauren has shaped the American fashion landscape with authenticity, innovation, and an unwavering commitment to timeless style. From his first Polo storefront to revolutionary retail concepts and iconic partnerships, each milestone highlighted below reflects his remarkable career and influence."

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
  filter(word != "ralph", word != "lauren")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "ralph lauren")

brand_scores
write_csv(scored_words |> mutate(brand = "ralph lauren"), "DS Data/scored/ralph_lauren_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Ralph Lauren At Home_ Volume 1.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "ralph lauren") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/ralph_lauren_songs.csv")


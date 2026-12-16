library(tidyverse)
library(tidytext)
library(textdata)

# 1. Lululemon's mission statement
mission <- "Inspire the world to sweat, grow, and connect. We show up with integrity, accountable for the energy we bring and the impact we create. We laugh hard, celebrate often, and find lightness in the work because joy fuels performance. We speak up, listen, practice vulnerability, and take intentional risks. We build belonging through everyday actions. We connect through trust, movement, and achieving our goals together. We are uniquely positioned and differentiated in the market. Our guests want to live a healthy and active lifestyle, wear products that perform, and be part of a community. These consumer behaviors, along with our focus on product innovation, the guest experience, and market expansion, drive our business today and into the future. We are executing against our plan to return our North America business to growth, drive continued momentum in our international markets as we scale, and set up our business for the future. We are reenergizing our product engine by increasing the frequency and breadth of new styles and improving our agility and speed to market, with a focus on technical sweat solutions, generating newness, and maintaining our premium positioning. We are focused on accelerating our brand strength and bringing our products to life in new and compelling ways by elevating our in-store and digital experiences. Targeted initiatives are also underway to deepen engagement with high-value guests. We are continuing to sharpen our operational efficiency as we work to strengthen our business in North America and around the world."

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
  filter(word != "lululemon")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "lululemon")

brand_scores
write_csv(scored_words |> mutate(brand = "lululemon"), "DS Data/scored/lululemon_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Be All In - lululemon Grove Store.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "lululemon") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/lululemon_songs.csv")


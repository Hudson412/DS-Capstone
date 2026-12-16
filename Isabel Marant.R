library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Isabel Marant was founded in Paris in 1995. It all started in 1989, when 22-year-old Isabel Marant launched Twen, her first knitwear and jersey brand. In 1995, she held her first show under her own name. In 1998, Isabel Marant opened her first boutique in Paris in a former artist workshop. Her historic location is still on rue de Charonne, in the Bastille district. In 2000, the company launched Isabel Marant Étoile: this carefree new line embodies a vision that is simultaneously artsy and casual. Men's clothing was launched in 2017, followed by an eyewear range in 2021. More than twenty-five years after the brand's creation, its core values are still the same: Isabel Marant remains the most unruly of the great French fashion houses. In the traditional world of Parisian fashion, this designer stands out as a true troublemaker. With a love for materials that live and travel, she draws inspiration from across the world to irreverently refresh urban clothing. While some dream of iconic women in glossy magazines, Isabel dresses women for their real lives - walking down the street or zipping off on a scooter. Not a single item leaves her workshop without first being tried on. A happy mixture of unbridled creativity, selfless seduction and a tireless pursuit of pleasure, Isabel Marant's Maison is an ode to the sublime chaos of life. Driven by savoir-faire, Isabel has always promoted handmade work. With every collection, she continues the fight to preserve textile crafts, most notably through the endowment fund she launched in 2021. In the same year, the Maison created Isabel Marant Vintage, a digital platform to grant a second life to Isabel Marant pieces, as a concrete solution to support a more sustainable fashion industry."   # CHANGE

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
  filter(word != "isabel")          # CHANGE
words <- words |> filter(word != "marant")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "isabel marant")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "isabel marant",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/ISABEL MARANT NOVEMBER 26.csv") |>   # CHANGE
  mutate(brand = "isabel marant") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/isabel_marant_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/isabel_marant_songs.csv")          # CHANGE


library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Our story We offer skin, hair and body care formulations created with meticulous attention to detail, and with efficacy and sensory pleasure in mind. Aesop was established in 1987. We are headquartered in Melbourne, and have offices and stores in many parts of the world. Our objective has always been to formulate skin, hair and body care products of the finest quality; we investigate widely to source plant-based and laboratory-made ingredients, and use only those with a proven record of safety and efficacy. In each of our unique stores, informed consultants are pleased to introduce the Aesop range and to guide your selections. When considering new locations, it is our intention to weave ourselves into the fabric of the street and add something of merit rather than impose a discordant presence. In 2003, in an underground nook in the Melbourne bayside suburb of St Kilda, we hosted our first in-store customers. The space – once a narrow ramp descending into an underground carpark – set the benchmark for future architectural ambitions. In seeking new locations, our first consideration is always to work with what is already in place; we tread lightly with respect for the past, present and future. Since Aesop's inception, we have maintained a fiercely independent approach to product research and development. Our team of skilled chemical scientists works out of our Head Office in a utilitarian, custom-built laboratory - conceptualising product ideas, researching blends, and creating prototypes. We source ingredients from the most reputable suppliers across the globe, then marry contemporary technology with long-established scientific practices. We launch new products only in response to genuine needs expressed by our clients, and only after extensive research delivers formulations of the highest quality and efficacy. We believe unequivocally that well-considered design improves our lives. A sincere interest in intelligent and sustainable design extends to every aspect of Aesop's workings. Just as meticulous research is integral to the formulation of each product, our utilitarian containers are created with utmost care to ensure they function with ease and are pleasing to our eyes. In seeking new locations, our first consideration is to work with what already exists. It is our intention to weave ourselves into the fabric of place and add something of merit rather than impose a discordant presence, and our consistent practice to use a locally relevant design vocabulary."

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
  filter(word != "aesop")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "aesop")

brand_scores
write_csv(scored_words |> mutate(brand = "aesop"), "DS Data/scored/aesop_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Aesop - Music for Hosting.csv")

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "aesop") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/aesop_songs.csv")


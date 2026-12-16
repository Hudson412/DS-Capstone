library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "Jacquemus was founded by Simon Porte Jacquemus in 2009 in Paris, France. Dedicated to the memory of the designer's late mother, the brand draws inspiration from a passion for culture. The Jacquemus ready-to-wear and accessories collections for men and women reference the French way of life and universal gestures of beauty, encompassing influences from fine art photography to decorative arts, cinema, painting, and sculpture. Throughout the years, Jacquemus has staged runway productions in unique and unexpected locations, including a Parisian swimming pool, the Musée Picasso, a lavender field in Provence, a wheat field outside Paris, a salt marsh in the Camargue, and a beach in Hawaii. More recently, the brand has embraced settings such as the canal of the Château de Versailles (Le Chouchou), the Fondation Maeght (Les Sculptures), Casa Malaparte (La Casa), Auguste Perret's Parisian apartment (La Croisière) and the Pietra Lighthouse in L'Île-Rousse, Corsica (Le Bonheur). Based in the 8th arrondissement of Paris, Jacquemus is an independent fashion house with over 300 employees. Renowned for its fast-growing digital presence and its worldwide business spread, the brand has created innovative retail experiences around the world before opening its first permanent store at 58 Avenue Montaigne in Paris in 2022. Following this milestone, international boutiques have opened in Dubai, Seoul, New York (SoHo), Los Angeles (West Hollywood), Miami (Design District) and London (New Bond Street)."   # CHANGE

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
  filter(word != "jacquemus")          # CHANGE


# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "jacquemus")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "jacquemus",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Jacquemus 100% SIMON .csv") |>   # CHANGE
  mutate(brand = "jacquemus") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/jacquemus_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/jacquemus_songs.csv")          # CHANGE


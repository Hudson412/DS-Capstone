library(tidyverse)
library(tidytext)
library(textdata)

# 1. Arket's mission statement
mission <- "Launched in 2017, ARKET is a modern Nordic design and lifestyle destination featuring collections for women, men, children, and the home, along with a seasonal vegetarian café and coffee shop. Inspired by simplicity, nature, and the aesthetics of slow living, our ambition is to present a contemporary marketplace offering a diverse range of garments, objects, and food, all carefully made and artfully curated for a more beautiful everyday life. The concept of everyday beauty significantly influenced the Nordic modernist movement in the mid-20th century and served as a cornerstone for the development of the ARKET brand. Coined in 1919 by Swedish art historian Gregor Paulsson, the slogan More beautiful everyday goods captured a new, democratic approach aimed at bridging the fields of art, handicrafts, and utilitarian design to create affordable, accessible items for daily life. In the Nordic region, this aspiration embraced a new aesthetic characterised by clean lines, a neutral colour palette, and solid materials drawn from nature and the northern climate. Above all, it prioritised functionality and longevity as the basis of good design. We believe that the foundation of sustainability in the retail world should be a focus on longevity and purposeful design. Our aim is to provide a curated selection of garments and goods that are not only beautifully designed and visually inspiring but also have a clear function and meaning in our everyday lives. Our products are carefully crafted to outlast short-lived trends, to be used and cherished for many years, and eventually handed down to someone else. A modern-day market is how we envision the brand: an inspiring design and lifestyle destination with a broad, edited assortment for the entire family, along with a seasonal Nordic café under one roof, representing a slower-paced retail experience with room to breathe. Each of our stores is unique and designed in dialogue with the local architecture, but some of our signature interior features include archive shelving systems in a monochrome palette of soft greys, combined with a variety of natural materials such as solid oak interiors and custom-made terrazzo flooring. Our design philosophy focuses on longevity, functionality, and purpose. We aim to offer a curated selection of garments and goods that are, not only beautifully designed and visually inspiring, but also fulfil a clear function and carry meaning in everyday life. Our products are carefully crafted to outlast short-lived trends, to be used and cherished for many years, and eventually passed on to others."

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
  filter(word != "arket")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "arket")

brand_scores
write_csv(scored_words |> mutate(brand = "arket"), "DS Data/scored/arket_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/ARKET 029.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "arket") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/arket_songs.csv")


library(tidyverse)
library(tidytext)
library(textdata)

# 1. W Hotels' mission statement
mission <- "THIS IS LUXURY, LIBERATED. We view luxury as the freedom to be yourself. To be as you are and to pursue what you want, whenever you want. Unencumbered and at ease. Letting go and letting loose is half of the fun; boldly living in the now, even if just taking a moment to reflect in the thrilling comfort of a new city, is what we’re all about. The term luxury as we’ve all known is changing. Liberating it is the way forward. W Hotels was forged in the social electricity of New York over two decades ago, and we’ve been at the forefront of lifestyle hospitality ever since. Yet the vanguard has shifted. We now see this leading edge as being more design-forward, more localized and more personal – without giving up the community connections we’ve long catalyzed. An elegant bar with a marble floor, plush seating in blue and crimson, and gold accents throughout. a well-lit ceiling and extensive shelving with bottles complete the luxurious setting. DISTINCT DESIGN Our design evokes a sense of curiosity; we reimagine luxury’s aesthetic codes, and we’re not afraid to have fun in doing so. W Hotels is unexpected and fresh, bold yet discernible, and designed to spark a feeling of connection and community. Our materials are luxurious and natural. We are big on color, especially with how it connects to our locations. And we’re all for playful moments and daring design moves. WHATEVER, WHENEVER. Feel the energy our team brings to every interaction, making your experience unforgettable, personalized, and unique. We believe in delivering luxury without boundaries, providing a stage for self-expression and a world of infinite possibilities."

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
  filter(word != "w", word != "hotels")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "w hotels")

brand_scores
write_csv(scored_words |> mutate(brand = "w hotels"), "DS Data/scored/w_hotels_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/W Hotels Living Room.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "w hotels") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/w_hotels_songs.csv")


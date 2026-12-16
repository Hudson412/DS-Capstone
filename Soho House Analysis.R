library(tidyverse)
library(tidytext)
library(textdata)

# 1. Soho House' mission statement
mission <- "Soho House is a club for creatives. We exist to provide a home for our members to come together, wherever they are in the world. It all began in 1995, when founder Nick Jones opened the first Soho House on London's Greek Street above his restaurant, Cafe Boheme. Soho House was so named, because it was situated in a Georgian house in Soho. The logo reflects the layout of that first space - three floors across three interconnecting houses. Today, we have Houses across the world, and each one is designed to be comfortable and characterful, offering our members a unique yet familiar experience every time they visit. The Houses have spaces for drinking, dining, relaxing, working and exercising. Our screening rooms show a selection of new and classic films, and our rooftops - both with pools and without - are loved by members. Our art collection consists of more than 8,000 curated works, which play a prominent role in the design of every House.
About Soho House Beyond the Houses, we've added Soho Health Clubs to some of our larger outposts, including Chicago, Berlin and Shoreditch. The original spa was founded in a former cowshed at Babington House in 1998. We opened the first Cecconi's in London's Mayfair in 2005, and today we serve the Northern Italian food it's famous for in restaurants around the world. Many of our Houses have bedrooms, and each one is designed to provide our members and guests with a unique Soho House stay. Our freestanding baths, Hypnos mattresses, treat tins and minibars have become signatures across the globe. Soho Home, our interiors range, was launched in 2016 as a response to members who requested to buy our furniture, artwork and lighting. Each season, the Soho Home design team produces new collections inspired by our Houses."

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
  filter(word != "soho", word != "house")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "soho house")

brand_scores
write_csv(scored_words |> mutate(brand = "soho house"), "DS Data/scored/soho_house_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/SOHO HOUSE _ NIGHT.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)

music |>
  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "soho house") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/soho_house_songs.csv")


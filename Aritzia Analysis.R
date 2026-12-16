library(tidyverse)
library(tidytext)
library(textdata)

# 1. Aritzia's mission statement
mission <- "These are the central and key beliefs that guide our actions, unite our People and uphold our tenets of Everyday Luxury. Creativity is at the core of everything we do. Loyalty We count on each other. Excellence We relentlessly pursue world-class results. Good Judgement We think smart. Integrity We always do what we believe is right. Teamwork. Individually we are great, together we are exceptional. Who We Are is reflected in our values. We’re about good design, quality materials and timeless style — all with the wellbeing of our People and Planet in mind. We design, create and develop our own brands, treating each as an independent label with its own atelier. As a group, they have a few things in common... From fibre to finished material, we source only the best. Partnering with premier mills in Japan, Italy and France, we handpick fabrics for their feel, function and ability to last. Exceptional textiles are our forte — the key to creating garments that look and feel right from day 1 to forever. We obsess over proportion, fit, and that just right silhouette to create essentials you’ll reach for again, and again, and again. The perfectly tailored feeling without going to a tailor. The styles so natural they feel like part of you. The pieces you’ll live in and let live. It's hand-painted prints, studied and perfected necklines, the art of pocket placement. It's one-of-a-kind dyes, washes and treatments. It's our innovative design studio considering and reconsidering each detail. If it isn't just right, it isn't here. Clothes should last. Ours do. Using resource-efficient materials and processes — think recycled fabrics, organic fibres, digital printing and responsibly forestry — we ensure our (re)lationship with the planet stays strong. We’re guided by an equation — WomenWomen — and are committed to supporting organizations that support mental wellness and help women and girls succeed at work and in life. We do this through 3 pillars of impact: poverty alleviation, mentorship and job readiness."

# 2. Load lexicon
vad <- lexicon_nrc_vad()
names(vad) <- c("word", "valence", "arousal", "dominance")

# 3. Turn the text into one word per row
words <- tibble(text = mission) |>
  unnest_tokens(word, text)

# 4. Remove filler words like "the", "and", "is"
words <- words |>
  anti_join(get_stopwords(), by = "word")

# 5. Remove the company's name so that it isn't analyzed
words <- words |>
  filter(word != "aritzia")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "aritzia")

brand_scores
write_csv(scored_words |> mutate(brand = "aritzia"), "DS Data/scored/aritzia_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/Sounds Like Aritzia.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "aritzia") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/aritzia_songs.csv")


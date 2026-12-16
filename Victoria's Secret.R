library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "At , our Purpose and Culture Code guide who we are, what we stand for and how we work together. Our Purpose is our reason for being. Our Path to Potential strategy defines where we are headed and the priorities that will drive our future success. Our Culture Code reflects the values and behaviors that shape how we collaborate, make decisions and deliver for our customers. Together, they provide a shared foundation for how we grow, innovate and win as a company. Inspire Confidence. Spark Joy. Celebrate Sexy. Put Her First: She is our reason. Every decision begins with her needs and ends with an experience that builds confidence and loyalty. Own the Outcome: How we execute and follow through matters. We act with ownership, urgency, and accountability to achieve results we're proud of. Stay Curious & Innovate: We believe progress is never finished. Curiosity pushes us to learn, evolve, and keep raising our bar. Embrace Differences & Win Together: Our best ideas come from bringing different perspectives together. When everyone contributes, we win as one team. At , we are dedicated to creating welcoming spaces for everyone. This commitment guides the way we engage across all social media channels, ensuring they remain safe, inclusive, and supportive environments. At , we celebrate and support women in everything we do. Our goal? To inspire you to feel good inside and out while driving positive change through products, platform, and advocacy. This means the activity and community we foster across all our social media channels must put that advocacy into action by maintaining a safe, inviting, and inclusive space for all. The following outlines how will continue building an uplifting environment, ensuring a positive experience for our customers, associates, and communities We kindly ask you to be: RESPECTFUL We believe this is the foundation of good relationships within our channels. That means we are open to disagreements or diversity in personal opinions but will never tolerate discriminatory or inappropriate content. KIND Leading with consideration for others is expected within our social media channels—choosing to always lift up one another and never tear others down. HONEST Transparency is a must, and our community should always feel empowered to be open while remaining respectful and kind. We are happy to hear all viewpoints, but do not believe in harming others in the process—we do not condone diminishing others. CURIOUS Have questions or ideas? We want to hear them. Our community is built to be a collaborative, two-way dialogue and we truly value your opinion."   # CHANGE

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
  filter(word != "victoria's")          # CHANGE
words <- words |> filter(word != "secret")   # extra line for a second name word

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "victoria's secret")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "victoria's secret",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Victoria's Secret's Top Rotation.csv") |>   # CHANGE
  mutate(brand = "victoria's secret") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/victoria's_secret_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/victoria's_secret_songs.csv")          # CHANGE


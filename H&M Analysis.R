library(tidyverse)
library(tidytext)
library(textdata)

# 1. H&M's mission statement
mission <- "H&M is committed to making fashion accessible to all through its business idea: fashion and quality at the best price in a sustainable way. H&M offers a broad range of styles for different personalities, preferences, body types, ages, identities, occasions and cultures. Customers can express themselves through the brand’s diverse, fashionable and current assortment, which includes everything from unique designer collaborations and functional sportswear to affordable wardrobe essentials, beauty products and accessories. There should be no compromise between exceptional design, affordable prices and the work we do to reduce our environmental impact. In 1947, our founder had a vision. Erling Persson wanted to make great fashion available to everyone and to do it in the right way. He built the foundation for a customer-focused, creative and value-driven company. Our future depends on our strong culture of innovation and entrepreneurship, a tireless focus on our customers and the ability to scale great ideas to benefit millions. We offer clothing, accessories, footwear, cosmetics, home textiles, homeware and other products through our brands: H&M (including H&M HOME, H&M Move and H&M Beauty), COS, Weekday (inlcuding Cheap Monday and Monki), & Other Stories, ARKET, Singular Society and Sellpy. Our ventures, such as Looper Textile Co., focus on building scalable solutions, creating value for customers and exploring new revenue streams. Through H&M Group Ventures, we support new business models, technologies, and solutions that can improve the customer experience and scale solutions that reduce the industry’s dependence on resource extraction and extend product life, such as through the development of innovative materials, new production processes or recycling technology. We also invest in start-ups like SRTX, Colorifix and Vestuá. Our customers guide everything we do. As their needs and preferences change, we work to meet them. We focus on improving their experience in every way—from designing products to connecting physical and online stores. We believe everyone matters, and every person is unique. That’s why we build diverse teams. This helps us understand our customers better, offer relevant products, and support inclusion through our marketing and products. H&M Group has a long history of working with environmental and social topics. Today, this work is part of how we run and develop our business. Our business direction brings together growth, long-term profitability and greenhouse gas emissions reduction as areas we actively manage and follow up over time through reporting and internal processes."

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
  filter(word != "h&m")

# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word")

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "h&m")

brand_scores
write_csv(scored_words |> mutate(brand = "h&m"), "DS Data/scored/h&m_words.csv")

# 8. Playlist averages
music <- read_csv("DS Data/The Sound of H&M.csv")
music |> filter(BPM == 0 | Energy == 0 | Valence == 0)
music |>

  summarize(Energy   = mean(Energy),
            Valence  = mean(Valence),
            Acoustic = mean(Acoustic),
            Dance    = mean(Dance),
            BPM      = mean(BPM))

# 9. Add the company's scores to every song
music <- music |>
  mutate(brand = "h&m") |>
  left_join(brand_scores, by = "brand")

# 10. Save this company's songs
write_csv(music, "DS Data/scored/H&M_songs.csv")


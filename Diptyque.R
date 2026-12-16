library(tidyverse)
library(tidytext)
library(textdata)

# 1. Mission statement
mission <- "About Diptyque In bohemian Saint-Germain-des-Prés, the artistic, intellectual and festive heart of 1960s Paris, the meeting of three multidisciplinary artists, united by their shared sense of beauty, love of nature and insatiable curiosity, marked the birth of a creative adventure. Diptyque opens the door to a singular world: a space bridging dreams and reality, intimacy and universality, where imagination runs free and creativity is unleashed. Diptyque is a name and a promise of creativity and imagination. A story composed by a trio of aesthetes, the first chapter of which was written in the Sixties, at 34 boulevard Saint-Germain. The story of Diptyque chronicles the creative adventure of three friends inspired by nature, travel and art, who founded a Maison of artists. The birthplace of Diptyque, at the heart of the Latin Quarter, 34 boulevard Saint-Germain is steeped in history and imbued with fantasy, a place of poetic wanderings. Do you speak Diptyque? The writing crafted by the Maison tells the story of a heritage that grows richer by the day - a living language. Craftsmanship is the expression of human sensitivity and imagination in material form. Shining a light on the skills of artists and craftspeople and taking them to new heights has always been central to the Maison's philosophy. Making scented candles is a craft that demands time and an intimate knowledge of their materials – wax, wick and fragrance. This expertise has been built up and mastered by the Maison over more than 60 years. Working alongside some of the most remarkable glass manufacturers throughout France and Europe, such as the Nivyne workshop, Diptyque has honed its extraordinary expertise magnifying the brilliance of candlelight in candle holders with kaleidoscopic effects. Diptyque's large, sculptural candles attest to the expertise of the ceramists at the Virebent workshop, one of the artisanal ceramic workshops the Maison collaborates with in France and Europe. For over sixty years, Diptyque has been cultivating the art of metamorphosis. The Maison continues its quest for unique objects by reinventing one of its founding materials: wax. Freed from its primary calling, it leaves the flame to take shape as the Medicis Vase.​ Making space for creative and cultural experiences that celebrate Diptyque's Art de Vivre. A new concept boutique that awakens the senses and sets the imagination free. Eco-designing our creations At Diptyque, we constantly strive to improve our operations and production processes so we can continue to create inspiring, impeccably made products with limited environmental impact. Diptyque has always been committed to creating products of the very highest quality. We are convinced that a sober, more considered approach and a dedication to circularity are essential components of this pursuit of excellence. In developing our product formulas, Diptyque exceeds European regulatory standards - the strictest in the world - as part of our uncompromising approach to safety and quality. Designing sustainable objects Diptyque is committed to continuously improving our products so as to reduce their environmental impact. Reinvented materials, repurposed objects, limited editions, patience and respect for local artisanal expertise… In keeping with our founders' philosophy, the Decoration collection is, by nature, “eco-conceived”. Diptyque products can be refilled, recycled, repaired and reused to offer them a new and longer lease of life. Promoting local craftsmanship Diptyque gives new life to time-honed techniques and tried-and-tested know-how to guarantee excellence and to celebrate and safeguard craftsmanship for future generations. We are conscious of our responsibility to protect our planet's ecosystems. Diptyque is committed to developing solutions that reduce our impact on society and the environment. Explore Our ambition - Reducing our environmental and social footprint Transparency is a key element of our supplier partnerships. It helps us ensure we are working effectively to reduce our carbon footprint and help preserve biodiversity. We aim to limit our impact on society and the environment, and to develop a more sustainable model over time. A responsible supply chain Our in-depth knowledge of our supply chain and channels, and the traceability of our ingredients are a guarantee of sustainable sourcing. We aim for total transparency and make accessing information on our raw materials as easy as possible. Supporting sustainable supply chains Diptyque is committed to building a better and more sustainable society. This is why it supports projects that not only preserve nature but also enhance the well-being of cultivators. For Diptyque, nature is a precious resource and an essential source of inspiration. We are committed to reducing our greenhouse gas emissions and to helping combat climate change. Committed together Diversity is a source of wealth and creativity. Diptyque strives to create an environment where our teams are encouraged to get involved and make a positive impact on society. Our ambition - Commitment for all. Creating new opportunities We work hard to make Diptyque a fertile terrain for creativity, imagination and meaning. A liberating environment in which ethics, inclusion and diversity prevail, and which offers every individual the opportunity to make a commitment to building a brighter future. Promoting individual and collective involvementDiptyque seeks to raise our teams' awareness of contemporary issues and provides them with resources to understand and better address social and environmental challenges. Diptyque thrives on the diversity of its teams and fosters the personal development of each of its employees. Strengthening solidarity with Komeet Diptyque employees can devote one “solidarity day” a year to support a local non-profit organisation, individually or as a team. We've been unleashing the imagination of talented and passionate people and nurturing their creativity since 1961. All across the world, our teams create and shape the future of Diptyque."   # CHANGE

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
  filter(word != "diptyque")          # CHANGE


# 6. Keep only words that have a score in the dictionary
scored_words <- words |>
  inner_join(vad, by = "word") |>
  mutate(brand = "diptyque")          # CHANGE

scored_words   # see which words got scored

# 7. The company's average scores
brand_scores <- scored_words |>
  summarize(brand_valence = mean(valence),
            brand_arousal = mean(arousal),
            words_matched = n()) |>
  mutate(brand = "diptyque",          # CHANGE
         words_total = nrow(words),
         match_rate = words_matched / words_total)

brand_scores

# 8. Add the company's scores to every song
music <- read_csv("DS Data/Diptyque Orphéon.csv") |>   # CHANGE
  mutate(brand = "diptyque") |>       # CHANGE
  left_join(brand_scores, by = "brand")

# 9. Save this company's words and songs
write_csv(scored_words, "DS Data/scored/diptyque_words.csv")   # CHANGE
write_csv(music, "DS Data/scored/diptyque_songs.csv")          # CHANGE


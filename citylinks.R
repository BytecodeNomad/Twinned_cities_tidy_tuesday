setwd("./citylinks")
cities <- read.csv("cities.csv")
links <- read.csv("links.csv")



cleaned_cities <- cities[
    complete.cases(cities), 
]

is_unique_ids <- all(!duplicated(cleaned_cities$id))

is_coords_in_range <- with(cleaned_cities, all(
    abs(lng) <=180 & abs(lat) <= 90
))

is_links_in_cities <- all(links$source %in% cleaned_cities$id & links$target %in% cleaned_cities$id)

valid_links <- links[
    links$source %in% cleaned_cities$id & links$target %in% cleaned_cities$id,

]

is_city_looped <- any(valid_links$source == valid_links$target)


is_orphan_city <- any(!(cleaned_cities$id %in% c(valid_links$source, valid_links$target)))

cleaned_cities <- cleaned_cities[
    cleaned_cities$id %in% c(valid_links$source, valid_links$target),
]

standardized_links <- data.frame(
    id1 = pmin(valid_links$source, valid_links$target),
    id2 = pmax(valid_links$source, valid_links$target)
)

is_double_count <- any(duplicated(standardized_links))

# "Is every country connected through a chain of twin city links?" Imagine you have a giant map of the world. Every time a city in one country is twinned with a city in another country, you draw a string connecting them. This question asks: If you start in any country, can you follow those strings from country to country and eventually reach every other country in the world? Or are some countries completely isolated, with no string paths leading to them?

merge_on_source <- merge(cleaned_cities, valid_links, by.x="id", by.y="source")
merge_on_source_and_target <- merge(cleaned_cities, merge_on_source, by.x="id", by.y="target")
country_links <- merge_on_source_and_target[, c("country.x", "country.y")]

to_visit <- c("France")
visited <- c()

while(length(to_visit) > 0) {
    current_city <- to_visit[1]
    to_visit <- to_visit[-1]

    has_visited <- current_city %in% visited
    if(!has_visited) {
        visited <- append(visited, current_city)
        connected_to_current <- c(
            country_links$country.x[current_city == country_links$country.y],
            country_links$country.y[current_city == country_links$country.x]
        )
        to_visit <- append(to_visit, connected_to_current)
    }
}

length(unique(visited)) == length(unique(country_links$country.x)) # FALSE
# 2. "Which city is the most connected?" This one is straight forward: Which single city in the entire world has the highest number of "sister city" partnerships? It's asking for the most popular or sociable city in the dataset.
all_cities_in_links <- c(valid_links$source, valid_links$target)
frq_valid_links <- table(all_cities_in_links)
most_frq_link <- names(frq_valid_links)[
    which.max(frq_valid_links)
]
cleaned_cities[cleaned_cities$id == most_frq_link, , drop=TRUE] # saint petersburg
# 3. "Which countries are the most connected to each other?" Instead of looking at single cities, this looks at the countries as a whole. Which pair of countries has the most twin-city agreements between them? For example, do cities in the US and the UK partner up the most? Or maybe cities in France and Germany? This question asks you to find the strongest bond between any two nations based on their city partnerships.

normalised_link_countries <- data.frame(
    source = pmin(country_links$country.x, country_links$country.y),
    target = pmax(country_links$country.x, country_links$country.y)
)

source_target_countries <- paste(normalised_link_countries$source, normalised_link_countries$target, sep="-")

frq_countries <- table(source_target_countries)

names(frq_countries)[
    which.max(frq_countries)
] #Germany-Germany

#international links only
international_links_only <- subset(normalised_link_countries, source != target)
source_target_countries <- paste(international_links_only$source, international_links_only$target, sep="-")

frq_countries <- table(source_target_countries)

names(frq_countries)[
    which.max(frq_countries)
] #Germany-Poland
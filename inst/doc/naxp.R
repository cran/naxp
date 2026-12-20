## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup--------------------------------------------------------------------
library(naxp)

## -----------------------------------------------------------------------------
postcode_naxp <- naxp_parse(r"(\9\9\9\9 \s!! \A\A)")
postcode_naxp

## -----------------------------------------------------------------------------
postcodes_as_text <- c("1012 AB", "1012AB", "1012-AB", "not a postcode")
postcodes <- naxp_encode(postcodes_as_text, postcode_naxp)
postcodes
as.integer(postcodes)

## -----------------------------------------------------------------------------
naxp_decode(postcodes) # No need for the naxp (postcode_naxp)
naxp_decode(684114L, postcode_naxp) # Decoding raw numbers requires a naxp
naxp_decode(0L, postcode_naxp) # 0 means invalid -- it decodes to NA

## ----error = TRUE-------------------------------------------------------------
try({
naxp_decode(6760001L, postcode_naxp)
})

## -----------------------------------------------------------------------------
naxp_accepts(postcodes_as_text, postcode_naxp)
naxp_canonical_form(postcodes_as_text, postcode_naxp)

## -----------------------------------------------------------------------------
writeLines(naxp_pattern(postcode_naxp)) # Text pattern used to define the naxp
naxp_max_encoded_value(postcode_naxp) # Maximum encoded value
naxp_max_length(postcode_naxp) # Maximum decoded text length

## -----------------------------------------------------------------------------
offices <- data.frame(
  office = c("Amsterdam", "Maastricht", "Head office"),
  postcode = naxp_encode(c("1012 AB", "6211 CA", "1012AB"), postcode_naxp)
)
offices
offices[offices$postcode == "1012 AB", ]

## -----------------------------------------------------------------------------
naxp_encoded(c(684114, 0), postcode_naxp)

## ----error = TRUE-------------------------------------------------------------
try({
naxp_encoded(6760001L, postcode_naxp)
})

## -----------------------------------------------------------------------------
naxp_standards()[, c("id", "variant")]

## -----------------------------------------------------------------------------
std_postcode_naxp <- naxp_standard("nl-postcode")
naxp_compare(postcode_naxp, std_postcode_naxp)

## -----------------------------------------------------------------------------
ht_postcode_naxp <- naxp_standard("nl-postcode", "hyphen-tolerant")
naxp_compare(postcode_naxp, ht_postcode_naxp)

## -----------------------------------------------------------------------------
postcodes_as_text

# Rejects "1012-AB":
as.integer(naxp_encode(postcodes_as_text, postcode_naxp))

# Accepts "1012-AB":
as.integer(naxp_encode(postcodes_as_text, ht_postcode_naxp))

## ----error = TRUE-------------------------------------------------------------
try({
naxp_parse(r"(\9\9\9\9 [A-)")
})

## -----------------------------------------------------------------------------
error <- tryCatch(naxp_parse(r"(\9\9\9\9 [A-)"), naxp_error = identity)
error$code
error$offset


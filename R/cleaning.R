# Cleaning Barcelona_Sale (idealista18) ----------------------------------
# Only 2018 Q1 listings are used. Simple filters, then duplicate listings
# are collapsed: same ASSETID and unscrambled features, within 120 m of
# each other and a similar price.
# Only the geometry and one duplicate column are removed here; other
# columns are removed at a later stage.

bcn <- local({
  if (!require("pacman")) install.packages("pacman")
  pacman::p_load(tidyverse, idealista18, sf)
  
  obs <- tibble(
    "action" = character(),
    "observations" = integer()
  )
  
  # 1. Load raw data --------------------------------------------------------
  
  bcn <- Barcelona_Sale # sf object, geometry kept
  
  obs <- obs |>
    add_row(
      action = "Load raw data",
      observations = nrow(bcn)
    )
  
  # 2. Keep 2018 Q1 only ----------------------------------------------------
  
  # PERIOD is the quarter in which the ad was extracted (201803 = Q1)
  bcn <- bcn |>
    filter(PERIOD == 201803)
  
  obs <- obs |>
    add_row(
      action = "Keep 2018 Q1",
      observations = nrow(bcn)
    )
  
  # 3. Coordinates in metres, then drop geometry ----------------------------
  
  # The geometry is in degrees (EPSG:4326). To measure Euclidean distance in
  # metres we project it to UTM zone 31N (EPSG:25831), the standard
  # projection for Catalonia, and store the coordinates as X and Y.
  coords_m <- bcn |>
    st_transform(crs = 25831) |>
    st_coordinates()
  
  bcn <- bcn |>
    mutate(
      X = coords_m[, "X"],
      Y = coords_m[, "Y"]
    ) |>
    st_drop_geometry() |>
    as_tibble() |>
    select(-ISPARKINGSPACEINCLUDEDINPRICE) # identical to HASPARKINGSPACE
  
  # 4. Remove implausible values --------------------------------------------
  
  # Area bounds follow the paper's anonymisation script (20-500 m2)
  bcn <- bcn |>
    filter(
      CONSTRUCTEDAREA >= 20,
      CONSTRUCTEDAREA <= 500,
      ROOMNUMBER <= 10,
      BATHNUMBER >= 1,
      BATHNUMBER <= 6,
      !(ROOMNUMBER == 0 & ISSTUDIO == 0), # 0 bedrooms but not a studio
      PARKINGSPACEPRICE < PRICE # parking space cannot be more expensive than apartment
    )
  
  obs <- obs |>
    add_row(
      action = "Remove implausible values",
      observations = nrow(bcn)
    )
  
  # 5. Collapse duplicate listings ------------------------------------------
  
  # Rows with the same ASSETID are treated as duplicates only if all
  # unscrambled features below are identical.
  #
  # Not compared, because they were masked for anonymisation:
  #   PRICE, UNITPRICE (randomised by +/- 2.5%)
  #   LONGITUDE, LATITUDE (moved 30-60 m)
  #   DISTANCE_TO_CITY_CENTER, DISTANCE_TO_METRO, DISTANCE_TO_DIAGONAL
  #   (computed from the masked coordinates)
  
  comparison_vars <- c(
    # identifier and quarter
    "ASSETID", "PERIOD",
    # size and layout
    "CONSTRUCTEDAREA", "ROOMNUMBER", "BATHNUMBER",
    # amenities
    "HASTERRACE", "HASLIFT", "HASAIRCONDITIONING", "AMENITYID",
    "HASPARKINGSPACE", "PARKINGSPACEPRICE",
    "HASBOXROOM", "HASWARDROBE", "HASSWIMMINGPOOL", "HASDOORMAN", "HASGARDEN",
    # orientation
    "HASNORTHORIENTATION", "HASSOUTHORIENTATION",
    "HASEASTORIENTATION", "HASWESTORIENTATION",
    # type of flat
    "ISDUPLEX", "ISSTUDIO", "ISINTOPFLOOR", "FLOORCLEAN", "FLATLOCATIONID",
    # building (advertiser and cadastre)
    "CONSTRUCTIONYEAR", "CADCONSTRUCTIONYEAR", "CADMAXBUILDINGFLOOR",
    "CADDWELLINGCOUNT", "CADASTRALQUALITYID",
    # condition
    "BUILTTYPEID_1", "BUILTTYPEID_2", "BUILTTYPEID_3"
  )
  
  # 5a. Helper functions ----------------------------------------------------
  
  # Split listings by location: no two listings in a subgroup are more than
  # max_metres apart (complete linkage). Masking moves each listing 30-60 m,
  # so two copies of the same flat can be at most 2 x 60 = 120 m apart.
  # Returns 0, 1, 2, ... for each listing.
  split_by_distance <- function(x, y, max_metres = 120) {
    if (length(x) == 1) {
      return(0)
    }
    distances <- dist(cbind(x, y))
    clusters <- hclust(distances, method = "complete")
    cutree(clusters, h = max_metres) - 1
  }
  
  # TRUE if the price range is too large to come from masking alone.
  # Prices are rounded to 1,000, so the highest price may have been rounded
  # up by 500 and the lowest rounded down by 500
  price_range_too_large <- function(price, max_pct = 2) {
    highest <- max(price) - 500
    lowest <- min(price) + 500
    (highest - lowest) / lowest > max_pct
  }
  
  # Assign each listing to the lowest-price or the highest-price listing,
  # whichever is closer in price. If exactly in between, assign it to the
  # one that is closer in metres. If that is also a tie, assign it to the
  # lowest-price side. Returns TRUE for the low side, FALSE for the high side.
  closer_to_low_price <- function(price, x, y) {
    is_low_anchor <- price == min(price)
    is_high_anchor <- price == max(price)
    
    gap_to_low <- price - min(price)
    gap_to_high <- max(price) - price
    
    # distance in metres to the nearest low / high anchor listing
    metres_to_low <- map_dbl(seq_along(price), \(i) {
      min(sqrt((x[i] - x[is_low_anchor])^2 + (y[i] - y[is_low_anchor])^2))
    })
    metres_to_high <- map_dbl(seq_along(price), \(i) {
      min(sqrt((x[i] - x[is_high_anchor])^2 + (y[i] - y[is_high_anchor])^2))
    })
    
    case_when(
      gap_to_low < gap_to_high ~ TRUE,
      gap_to_low > gap_to_high ~ FALSE,
      metres_to_low <= metres_to_high ~ TRUE, # tie in metres goes low
      .default = FALSE
    )
  }
  
  # Split listings by price, repeating until no subgroup has a price range
  # that is too large. Returns 0, 1, 2, ... ordered from lowest to highest
  # price.
  split_by_price <- function(price, x, y) {
    if (length(price) == 1 || !price_range_too_large(price)) {
      return(rep(0, length(price)))
    }
    
    is_low <- closer_to_low_price(price, x, y)
    
    groups <- numeric(length(price))
    groups[is_low] <- split_by_price(price[is_low], x[is_low], y[is_low])
    groups[!is_low] <- split_by_price(price[!is_low], x[!is_low], y[!is_low]) +
      max(groups[is_low]) + 1
    groups
  }
  
  # 5b. Split and collapse --------------------------------------------------
  
  # Within each group of duplicates:
  # 1. split by location (SPATIAL_GROUP)
  # 2. split each location subgroup by price (PRICE_GROUP)
  # 3. collapse each final subgroup into one row:
  #    - masked variables are replaced by their subgroup average
  #    - UNITPRICE is recalculated only for collapsed rows
  #    - rows without duplicates (N_DUPLICATES == 0) keep their original values
  bcn <- bcn |>
    group_by(across(all_of(comparison_vars))) |>
    mutate(SPATIAL_GROUP = split_by_distance(X, Y)) |>
    group_by(SPATIAL_GROUP, .add = TRUE) |>
    mutate(PRICE_GROUP = split_by_price(PRICE, X, Y)) |>
    group_by(PRICE_GROUP, .add = TRUE) |>
    mutate(
      N_DUPLICATES = n() - 1,
      PRICE = mean(PRICE),
      LONGITUDE = mean(LONGITUDE),
      LATITUDE = mean(LATITUDE),
      X = mean(X),
      Y = mean(Y),
      DISTANCE_TO_CITY_CENTER = mean(DISTANCE_TO_CITY_CENTER),
      DISTANCE_TO_METRO = mean(DISTANCE_TO_METRO),
      DISTANCE_TO_DIAGONAL = mean(DISTANCE_TO_DIAGONAL)
    ) |>
    slice(1) |>
    ungroup() |>
    mutate(
      UNITPRICE = if_else(
        N_DUPLICATES > 0,
        PRICE / CONSTRUCTEDAREA,
        UNITPRICE
      )
    )
  
  obs <- obs |>
    add_row(
      action = "Remove duplicate listings",
      observations = nrow(bcn)
    )
  
  obs <- obs |>
    mutate(
      dropped = lag(observations, default = first(observations)) - observations
    )
  
  # 6. Recode categorical variables -----------------------------------------
  
  bcn <- bcn |>
    mutate(
      PERIOD = factor(PERIOD),
      AMENITYID = factor(
        AMENITYID,
        levels = 1:3,
        labels = c("none", "kitchen", "kitchen_furniture")
      ),
      FLATLOCATIONID = case_when(
        FLATLOCATIONID == 1 ~ "exterior",
        FLATLOCATIONID == 2 ~ "interior",
        is.na(FLATLOCATIONID) ~ "unknown"
      ),
      FLATLOCATIONID = factor(FLATLOCATIONID),
      CONDITION = case_when(
        BUILTTYPEID_1 == 1 ~ "new",
        BUILTTYPEID_2 == 1 ~ "to_restore",
        BUILTTYPEID_3 == 1 ~ "good"
      ),
      CONDITION = factor(CONDITION, levels = c("good", "to_restore", "new"))
    )
  
  bcn <- bcn |>
    rowid_to_column("NEWID")
  
  # 7. Assign neighborhoods -------------------------------------------------
  
  # Neighborhood polygons from idealista18, projected to the same coordinate
  # system as X and Y (EPSG:25831)
  neighborhoods <- Barcelona_Polygons |>
    st_transform(crs = 25831)
  
  listings_sf <- bcn |>
    st_as_sf(coords = c("X", "Y"), crs = 25831)
  
  # st_nearest_feature() returns the polygon each listing lies in (distance 0).
  # Listings in the small gaps between polygons (at most ~50 m away) get the
  # nearest one. Listings on overlapping borders get the first match.
  nearest <- st_nearest_feature(listings_sf, neighborhoods)
  
  bcn <- bcn |>
    mutate(
      LOCATIONID = neighborhoods$LOCATIONID[nearest],
      NEIGHBORHOOD = neighborhoods$LOCATIONNAME[nearest]
    )
  
  # 8. Find missings to impute later -----------------------------------------
  
  # Flag missing floors before creating FLOOR_TYPE
  bcn <- bcn |>
    mutate(FLOOR_IMPUTED = as.integer(is.na(FLOORCLEAN)))

  # Floor type as a factor, to compare with FLOORCLEAN in regressions.
  # Order of the rules matters for the few listings that fit more than one:
  # an observed basement/ground floor beats the top-floor flag, and the
  # top-floor flag beats a missing floor number.
  # above_ground is the first level, so it is the reference in regressions.
  bcn <- bcn |>
    mutate(
      FLOOR_TYPE = case_when(
        FLOOR_IMPUTED == 0 & FLOORCLEAN == -1 ~ "basement",
        FLOOR_IMPUTED == 0 & FLOORCLEAN == 0 ~ "ground",
        ISINTOPFLOOR == 1 ~ "top",
        FLOOR_IMPUTED == 1 ~ "missing",
        .default = "above_ground"
      ),
      FLOOR_TYPE = factor(
        FLOOR_TYPE,
        levels = c("above_ground", "basement", "ground", "top", "missing")
      )
    )

  # 10. Sample splitting ------------------------------------------------------
  # Split the data 80/20
  set.seed(123) # already set in config as well

  n <- nrow(bcn)
  n_train <- floor(0.8 * n)
  
  bcn$is_train <- sample(c(rep(1L, n_train), rep(0L, n - n_train)))
  table(bcn$is_train)
  
  # 11. Imputation -------------------------------------------
  train <- bcn |> filter(is_train == 1L)

  floor_medians <- train |>
    group_by(CADMAXBUILDINGFLOOR) |>
    summarise(
      floor_median = round(median(FLOORCLEAN, na.rm = TRUE)),
      .groups = "drop"
    )

  overall_floor_median <- round(median(train$FLOORCLEAN, na.rm = TRUE))

  bcn <- bcn |>
    left_join(floor_medians, by = "CADMAXBUILDINGFLOOR") |>
    mutate(
      FLOORCLEAN = coalesce(FLOORCLEAN, floor_median, overall_floor_median)
    ) |>
    select(-floor_median)

  # 12. Write data -------------------------------------------
  
  # Drop unnecessary variables:
  bcn <- bcn |> 
    select(-ASSETID, -LOCATIONID, -NEWID, -PERIOD, -PARKINGSPACEPRICE, -ISINTOPFLOOR, -CONSTRUCTIONYEAR, -FLOORCLEAN, -BUILTTYPEID_1, -BUILTTYPEID_2, -BUILTTYPEID_3, -X, -Y, -SPATIAL_GROUP, -PRICE_GROUP, -N_DUPLICATES, -FLOOR_IMPUTED)
  
  na_counts <- colSums(is.na(bcn))
  na_counts[na_counts > 0] # only CONSTRUCTIONYEAR still has NAs
  
  write_csv(bcn, "data/barcelona_listings.csv")
  bcn |> glimpse()
})

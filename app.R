### Hawaiʻi Codium Diversity - Interactive Map & Dichotomous Key
### Created by: Wei Shen Lim
### Created on: 2026-11-11
# UI Layout and bslib dashboard structure adapted from:
# Silbiger, N. (2026). What's In Your Water? - Hawaiʻi Ocean Sampling Dashboard
# GitHub repository: https://github.com/njsilbiger/whats_in_your_water
#
# Interactive key features and design inspired by:
# Goedecke, S. (2025). VicFlora Offline Keys (vicflora-offline)
# GitHub repository: https://github.com/sgoedecke/vicflora-offline/tree/main
################################################################################

################################### Libraries ##################################
library(tidyverse)
library(here)
library(shiny) #interactive web applications
library(bslib) #modern UI toolkit for Shiny
library(leaflet) #interactive map
library(fontawesome) #generate cool icons

################################### Functions ##################################
### 1. Data Preparation (Used in Data section)
# A. Function to assign predefined marker colors and matching legend hex codes to each taxon
# (Used in the Data section on Codium_collection_data.csv so Panel 1's map pins and legend colors match)
assign_taxon_color <- function(data, taxon_column) {
  
  # Define the 18 predefined marker colors supported by Leaflet awesomeIcons()
  # Paired with their exact CSS hex codes so addLegend() matches every pin shade
  # ("white" is omitted so the white leaf icon inside each pin remains clearly visible)
  available_colors <- c(
    red        = "#D63E2A",
    darkred    = "#A23336",
    lightred   = "#FF8E7F",
    orange     = "#F69730",
    beige      = "#FFCB92",
    green      = "#72B026",
    darkgreen  = "#728224",
    lightgreen = "#BBF970",
    blue       = "#38AADD",
    darkblue   = "#0067A3",
    lightblue  = "#8ADAFF",
    purple     = "#D252B9",
    darkpurple = "#5B396B",
    pink       = "#FF91EA",
    cadetblue  = "#436978",
    gray       = "#575757",
    lightgray  = "#A3A3A3",
    black      = "#303030"
  )
  
  # Extract unique non-NA taxa and sort them alphabetically
  taxa <- data |>
    pull(.data[[taxon_column]]) |> # Extract the specified taxon column as a vector
    unique() |>                    # Keep distinct taxon names
    sort()                         # Sort alphabetically
  
  # Pair each taxon name with a color name from available_colors
  taxon_colors <- setNames(
    rep(names(available_colors), length.out = length(taxa)), # Cycle through colors to match taxon count
    taxa                                                     # Name each entry with its corresponding taxon
  )
  
  # Append both marker_color (for awesomeIcons) and legend_color (for addLegend) to the dataset
  data |>
    mutate(
      marker_color = unname(taxon_colors[as.character(.data[[taxon_column]])]), # Pin color name
      legend_color = unname(available_colors[marker_color])                     # Matching hex code for legend
    )
}

# B. Function to trace all the key steps leading to each species (for the Comparison Gallery)
# (Used in the Data section on key_df to build Panel 3's species cards and dropdown list)
get_all_species_profiles <- function(df) {
  endpoints  <- df |> filter(!Destination %in% Step_Num) # Find the 18 rows that end at a species name
  parent_map <- df |> filter(Destination %in% Step_Num)  # Gather only rows that jump to another step number
  
  endpoints |>
    pmap(function(Couplet_ID, Description, Destination, Step_Num) {
      curr_step <- Step_Num                                                   # Distinct variable name so filter() doesn't clash with column Step_Num
      trail     <- tibble(Couplet_ID = Couplet_ID, Description = Description) # Start trait list with final step
      
      # Walk backward step-by-step from the species until we reach Couplet 1
      while (curr_step != "1") {
        parent    <- parent_map |> filter(Destination == curr_step) |> slice(1)  # Find earlier row pointing here
        if (nrow(parent) == 0) break
        trail     <- bind_rows(parent |> select(Couplet_ID, Description), trail) # Add earlier step to top of list
        curr_step <- parent$Step_Num                                             # Move up to that parent row's step number
      }
      
      list(species = Destination, traits = trail) # Bundle species name + full top-to-bottom trait list
    })
}

### 2. UI Layout Builders (Used in UI section)
# A. Function to build consistent multi-select dropdowns with removable ("x") tags
# (Used in Panel 1's Filter Specimens accordion for Species, Islands, Months, and Years)
make_multi_filter <- function(id, label, choices, placeholder, render = NULL) {
  opts <- list(
    placeholder = placeholder,          # Hint text shown when nothing is selected
    plugins     = list("remove_button") # Add an "x" button to remove each selected tag
  )
  if (!is.null(render)) opts$render <- render # Apply custom HTML formatter if provided (e.g., italics)
  
  selectizeInput(
    inputId  = id,      # Server input ID
    label    = label,   # Dropdown label
    choices  = choices, # Available dropdown choices
    selected = NULL,    # Start empty (shows all items)
    multiple = TRUE,    # Allow selecting multiple items at once
    options  = opts     # Dropdown behavior & formatting options
  )
}

# B. Function to build consistent summary value boxes with right-aligned title icons
# (Used at the top of Panel 1 to display the 5 live dataset metrics in a single row)
make_summary_box <- function(title, icon_name, output_id, bg_color) {
  value_box(                                                             # Create a Bootstrap 5 value box card
    title = tags$div(                                                    # Custom flex container for the header row
      class = "d-flex justify-content-between align-items-center w-100", # Align title left, icon right
      tags$span(title),                                                  # Display the box title text
      fa(icon_name, height = "1.5em")                                    # Render FontAwesome icon at 1.5em height
    ),
    value  = textOutput(output_id),                          # Link the box's main value to its server textOutput ID
    theme  = value_box_theme(bg = bg_color, fg = "#ffffff"), # Apply custom background color and white text
    height = "75px"                                          # Enforce a compact 75-pixel card height
  )
}

# C. Function to build the green lightbulb tip banner at the top of Panels 2–4
# (Used at the top of Panel 2, Panel 3, and Panel 4 to display consistent usage hints)
make_tip <- function(text) {
  p(
    class = "text-muted small mb-3",                     # Muted small-print text with bottom spacing
    fa("lightbulb", fill = "#2E7D32", height = "0.9em"), # Seaweed green lightbulb icon
    paste0(" Tip: ", text)                               # Prepend " Tip: " before the tip message
  )
}

### 3. Scientific Name & Popup Formatters (Used in Server Panel 1)
# A. Function to italicize scientific names while keeping "sp. nov.", "cf.", "geppiorum4",
# and authority parentheses upright (uses <span> tags to avoid Leaflet's .legend i CSS conflict)
# (Used in map popups, hover labels, legend, photo captions, and Panels 2–4 species headings)
format_taxon <- function(x) {
  x |>
    str_replace_all("\\s*sp\\. nov\\.", "</span> sp. nov.<span style='font-style: italic;'>") |>      # Keep "sp. nov." upright
    str_replace_all("\\s*cf\\. ", "</span> cf. <span style='font-style: italic;'>") |>                # Keep "cf." upright
    str_replace_all('\\s*"geppiorum4"', '</span>"geppiorum4"<span style=\'font-style: italic;\'>') |> # Keep '"geppiorum4"' upright
    str_replace_all("\\s*\\(", "</span> (<span style='font-style: normal;'>") |>                      # Keep authority parentheses upright
    (\(s) paste0("<span style='font-style: italic;'>", s, "</span>"))() |>                            # Wrap entire string in italic <span> tags
    str_remove_all("<span style='font-style: italic;'></span>")                                       # Remove any empty trailing <span> tags
}

# B. Function to build standardized HTML popups with clickable NCBI GenBank links
# (Used in Panel 1 when clicking any specimen pin or circle marker on the Leaflet map)
make_popup <- function(d) {
  paste0(
    "Taxon: ", format_taxon(d$Taxon),                                # Formatted species name
    "<br>Authority: ", d$Authority,                                  # Taxonomic authority
    ifelse(is.na(d$Type), "", paste0("<br>Type: ", d$Type)),         # Include Type only if Holotype/Topotype
    "<br>Location: ", d$Location,                                    # Specific site/reef name and island
    "<br>Collection Date: ", d$Date,                                 # Collection date
    "<br>Collector: ", d$Collector,                                  # Collector name(s)
    ifelse(is.na(d$Depth), "", paste0("<br>Depth: ", d$Depth, "m")), # Include Depth only if recorded
    "<br>Sherwood Number: ", d$Sherwood,                             # Sherwood lab voucher ID
    ifelse(is.na(d$BISH), "", paste0("<br>BISH Number: ", d$BISH)),  # Include BISH number if deposited
    ifelse(is.na(d$Field), "", paste0("<br>Field Code: ", d$Field)), # Include field code if available
    ifelse(
      is.na(d$rbcL), "",
      paste0(
        "<br>GenBank <i>rbc</i>L: ",
        "<a href='https://www.ncbi.nlm.nih.gov/nuccore/", d$rbcL,
        "' target='_blank'>", d$rbcL, "</a>"                         # Open the NCBI GenBank page in a new tab
      )
    ),                                                               # Clickable NCBI link for rbcL if sequenced
    ifelse(
      is.na(d$tufA), "",
      paste0(
        "<br>GenBank <i>tuf</i>A: ",
        "<a href='https://www.ncbi.nlm.nih.gov/nuccore/", d$tufA,
        "' target='_blank'>", d$tufA, "</a>"                         # Open the NCBI GenBank page in a new tab
      )
    )                                                                # Clickable NCBI link for tufA if sequenced
  )
}

### 4. Photo & Key Helpers (Used in Server Panels 2-4)
# A. Function to underline glossary terms and show their definitions on hover
# (Used across Panels 2, 3, and 4 so users can hover over phycological terms for quick definitions)
add_tooltips <- function(text, dict_df) {
  # If no glossary CSV was loaded, just return the plain text as-is
  if (nrow(dict_df) == 0) return(text)
  
  # Build one case-insensitive pattern that matches any glossary word as a whole word (\b)
  terms_pattern <- paste0("(?i)\\b(", paste(str_trim(dict_df$Term), collapse = "|"), ")\\b")
  
  # Split the sentence into pieces right before (?=) and right after (?<=) each glossary word
  parts <- str_split(text, paste0("(?=", terms_pattern, ")|(?<=", terms_pattern, ")"))[[1]]
  
  # 3Create a lowercase lookup list pairing each term with its definition (e.g., "utricle" = "Swollen...")
  defs_lookup <- setNames(str_trim(dict_df$Definition), tolower(str_trim(dict_df$Term)))
  
  # Loop through each piece: wrap glossary words in a hover tooltip, and leave normal words plain
  tagList(
    map(parts, function(part) {
      def <- defs_lookup[tolower(part)] # Look up definition (ignoring uppercase/lowercase differences)
      if (!is.na(def)) {
        bslib::tooltip(
          tags$span(
            part,           # Keep the original capitalization from the key text
            style = "border-bottom: 2px dotted #2E7D32; cursor: help; font-weight: 500;"
          ),
          unname(def),      # Show the matching definition inside the hover pop-up
          placement = "top" # Display the tooltip box directly above the word
        )
      } else {
        part # Return non-glossary text unchanged
      }
    })
  )
}

# B. Function to find all photos for a species or couplet in Images/ and pair them with captions
# (Used in Panel 2 for couplet/species photos and Panel 3 for the Species Comparison Gallery)
get_image_info <- function(base_name, captions_tbl) {
  # If there is no Images/ folder yet, stop and return nothing
  if (!dir.exists("Images")) return(NULL)
  
  # Function to simplify names so we can match filenames reliably
  # (Makes everything lowercase and removes file extensions, dots, and quotes)
  norm_stem <- function(x) {
    x |>
      str_remove(regex("\\.+?(jpg|jpeg|png)$", ignore_case = TRUE)) |> # Remove .jpg/.png (even with 2 dots like ..png)
      str_remove_all('["<>:/\\\\|?*.]') |>                             # Remove quotes, periods, and symbols
      str_to_lower() |>                                                # Convert to lowercase so capitalization doesn't matter
      str_trim()                                                       # Remove any extra spaces at the start or end
  }
  
  # Gather all valid image files first
  all_imgs <- tibble(Filename = list.files("Images")) |>                             # List every file inside the Images/ folder
    filter(str_detect(Filename, regex("\\.(jpg|jpeg|png)$", ignore_case = TRUE))) |> # Keep only image files
    mutate(stem = norm_stem(Filename))                                               # Create simplified matching name for each file
  
  # Simplify target name before matching against the image stems
  target <- norm_stem(base_name) # Simplify the species or couplet name we're looking for
  
  matched_df <- all_imgs |>
    filter(
      stem == target |                               # Match a single photo (e.g., C. edule.png)
        str_starts(stem, fixed(paste0(target, "_"))) # Match numbered photos (e.g., C. edule_1.png, _2.png)
    ) |>
    arrange(nchar(Filename), Filename) |> # Put main photo first, then _1, _2, etc. in order
    left_join(
      captions_tbl |>                          # Match against our optional captions CSV
        mutate(stem = norm_stem(Filename)) |>  # Simplify CSV filenames the exact same way
        select(stem, Caption) |>               # Only keep stem & Caption so Filename isn't duplicated
        distinct(stem, .keep_all = TRUE),      # Avoid duplicate rows if a filename appears twice
      by = "stem"
    ) |>
    mutate(
      # Convert each photo into an embedded data URI so Shiny loads "sp. nov..png" without URL issues
      src = map_chr(file.path("Images", Filename), knitr::image_uri),
      custom_caption = coalesce(str_trim(Caption), "") # Use blank text "" if a photo has no caption
    ) |>
    select(src, custom_caption) # Keep just the photo data and caption
  
  if (nrow(matched_df) == 0) return(NULL) # Return nothing if no photos matched
  matched_df
}

# C. Function to turn a table of images and captions into a clickable photo grid
# (Used in Panel 2 for couplet/species photos and Panel 3 for the Species Comparison Gallery)
render_photo_gallery <- function(img_df, group_id, max_h = "200px") {
  # If there are no photos for this step or species, stop and show nothing
  if (is.null(img_df) || nrow(img_df) == 0) return(NULL)
  
  # Build a thumbnail card for each photo in the table
  thumbs <- map(seq_len(nrow(img_df)), function(idx) {
    
    # Italicize species names in species captions, but keep couplet descriptions plain
    cap <- if (str_starts(group_id, "grp_")) {
      img_df$custom_caption[idx]
    } else {
      format_taxon(img_df$custom_caption[idx])
    }
    
    # Outer box holding the photo on top and the caption underneath
    div(
      class = "border rounded bg-light p-1 text-center h-100 d-flex flex-column justify-content-between",
      
      # Wrapper around the image so we can place the "Zoom" badge in the corner
      div(
        class = "position-relative",
        tags$img(
          src            = img_df$src[idx],          # The photo data from get_image_info()
          class          = "img-fluid zoomable-img", # Makes the photo resize nicely & clickable to zoom
          `data-caption` = cap,                      # Saves the caption for the pop-up zoom window
          `data-group`   = group_id,                 # Groups photos together so Prev/Next arrows work
          title          = "Click to enlarge",       # Tooltip shown when hovering over the photo
          style          = paste0("max-height: ", max_h, "; object-fit: contain;") # Keeps full photo visible without cropping
        ),
        # Small "Zoom" badge in the bottom-right corner of the photo
        span(
          class = "badge bg-dark bg-opacity-75 position-absolute bottom-0 end-0 m-1",
          style = "pointer-events: none; font-size: 0.7rem;", # Lets clicks go through the badge to the photo
          fa("magnifying-glass-plus", height = "0.85em"), " Zoom"
        )
      ),
      
      # Show the caption under the photo (only if a caption actually exists)
      if (nzchar(cap)) {
        div(
          class = "text-muted small mt-1 px-1",
          style = "font-size: 0.78rem; line-height: 1.2;",
          HTML(cap) #HTML so italics render properly
        )
      }
    )
  })
  
  # Put all the thumbnail cards into a neat grid (1 wide column for 1 photo, or 2 columns for 2+ photos)
  layout_column_wrap(
    width         = if (nrow(img_df) == 1) 1 else 1/2,
    heights_equal = "row",  # Makes cards in the same row match in height
    class         = "mb-2", # Adds a little space below the photo grid
    !!!thumbs               # Unpacks our list of photo cards into the grid
  )
}

# D. Function to turn a table of couplet steps into bulleted <li> items with hover tooltips
# (Used in Panel 2's final species summary and Panel 3's Species Comparison Gallery)
render_trait_list <- function(traits_df, dict_df) {
  # Loop through each row of the trait table and build one bullet point (<li>) per step
  map(seq_len(nrow(traits_df)), function(i) {
    tags$li(
      tags$strong(paste0(traits_df$Couplet_ID[i], ": ")), # Bold step ID (e.g., "1a: ")
      add_tooltips(traits_df$Description[i], dict_df)     # Description with interactive glossary tooltips
    )
  })
}

##################################### Data #####################################
# 1. Specimen Collection Dataset (for Interactive Map tab)
data <- read_csv("Data/Codium_collection_data.csv", show_col_types = FALSE) |>
  mutate(
    Date  = dmy(Date),                              # Parse dates into R Date objects
    Year  = year(Date),                             # Extract 4-digit collection year
    Month = month(Date, label = TRUE, abbr = FALSE) # Extract full month name as ordered factor
  ) |>
  assign_taxon_color(taxon_column = "Taxon")        # Append marker_color and legend_color columns

# Pre-compute sidebar filter choices for Specimen Map
taxon_choices  <- sort(unique(na.omit(data$Taxon)))       # Alphabetical unique species list
island_choices <- sort(unique(na.omit(data$Island)))      # Alphabetical unique islands/atolls list
year_choices   <- sort(unique(na.omit(data$Year)))        # Chronological unique collection years
month_choices  <- levels(droplevels(na.omit(data$Month))) # Calendar-ordered collection months
min_depth      <- floor(min(data$Depth, na.rm = TRUE))    # Minimum collection depth rounded down
max_depth      <- ceiling(max(data$Depth, na.rm = TRUE))  # Maximum collection depth rounded up

# 2. Dichotomous Key Couplet Dataset (for Key, Gallery & Bracketed Key tabs)
key_df <- read_csv("Data/Codium_dichotomous_key_data.csv", show_col_types = FALSE) |>
  filter(!is.na(Couplet_ID)) |>                                # Remove empty spacer rows between couplets
  mutate(
    Step_Num    = str_remove_all(Couplet_ID, "[^0-9]"),        # Extract couplet number (e.g., "1a" -> "1")
    Destination = str_trim(str_remove_all(Destination, "-->")) # Remove "-->" arrow from destination
  )

# Pre-compute diagnostic profiles and species list for Species Comparison Gallery
all_species_profiles <- get_all_species_profiles(key_df)         # List of diagnostic traits per species
all_species_names    <- map_chr(all_species_profiles, "species") # Loop and return character text of all 18 species

# 3. Optional Phycological Glossary Dictionary (for hover tooltips across key tabs)
glossary_df <- if (file.exists("Data/Codium_glossary.csv")) {     # Check if glossary CSV exists before reading
  read_csv("Data/Codium_glossary.csv", show_col_types = FALSE) |> # Read glossary CSV quietly
    filter(!is.na(Term)) |>                                       # Ignore any blank rows
    arrange(desc(nchar(Term)))                                    # Sort longest terms first so phrases match first
} else {
  tibble(Term = character(), Definition = character())            # Fallback empty tibble if file is missing
}

# 4. Optional Image Captions Table (for photo galleries & lightbox)
captions_df <- if (file.exists("Data/Codium_captions.csv")) {     # Check if captions CSV exists before reading
  read_csv("Data/Codium_captions.csv", show_col_types = FALSE) |> # Read captions CSV quietly
    filter(!is.na(Filename))                                      # Ignore any blank rows
} else {
  tibble(Filename = character(), Caption = character())           # Fallback empty tibble if file is missing
}

##### Shared Footer Banner (Used at the bottom of all 4 navigation panels) #####
footer_banner <- tagList( # Bundle citation card + bottom-right credit together
  # Data Citation Card
  tags$div(                                                 # Styled light-grey container for the publication citation
    style = "background: #f8f9fa; border-top: 1px solid #dee2e6; padding: 12px 18px; margin-top: 14px; border-radius: 8px;",
    tags$h5(                                                # Citation section heading
      class = "mb-2 fw-bold",                               # Add bottom spacing and bold font weight
      style = "color: #2E7D32;",                            # Match heading text to the app's primary green
      fa("quote-left", fill = "#2E7D32", height = "0.9em"), # Green quotation mark icon
      " Cite These Data"                                    # Heading label
    ),
    div(                                                     # Inner callout box containing the formatted reference
      class = "alert alert-light border mb-0",               # Light Bootstrap alert box with border and no bottom margin
      style = "font-size: 0.85rem; font-family: monospace;", # Compact monospace typography for citation text
      "Sherwood, A.R., Allsopp, K.R., Alvarado, E.A., Kosaki, R.K., Paiano,",
      "M.O., Rentsch, P., Spalding, H.L., & Wade, R.M. (2025). ",
      tags$i("Systematics and taxonomy of Codium (Bryopsidales, Chlorophyta) in", # Italicize article title
             "the Hawaiian Islands: Description of six new species."),
      " Journal of Phycology. ",                             # Journal name
      tags$a(                                                # Clickable hyperlink to the publication DOI
        href   = "https://doi.org/10.1111/jpy.70091",        # Publication URL
        target = "_blank",                                   # Open link in a new browser tab
        class  = "text-muted",                               # Muted link styling
        "DOI: 10.1111/jpy.70091"                             # Visible DOI link text
      )
    )
  ),
  
  # Bottom-Right Code Acknowledgment
  tags$div(                       # Right-aligned footer credit container
    class = "text-end",           # Align text flush right with compact top/bottom margins
    style = "margin-top: -10px;", # Pull acknowledgment closer to the citation banner above it
    tags$small(                   # Render muted small-print text
      class = "text-muted",
      "Dashboard layout and code adapted from ",
      tags$a(                                                         # Hyperlink to Dr. Nyssa Silbiger's GitHub repository
        href   = "https://github.com/njsilbiger/whats_in_your_water", # GitHub repository URL
        target = "_blank",                                            # Open repository in a new browser tab
        class  = "text-muted",                                        # Muted link styling
        tags$i("What\u2019s In Your Water? \u2014 Hawai\u02BBi Ocean Sampling") # Italicized dashboard title
      ),
      " by Dr. Nyssa Silbiger (2026).",
      tags$br(),
      "Interactive key features and design inspired by ",
      tags$a(                                                               # Hyperlink to Sean Goedecke's GitHub repository
        href   = "https://github.com/sgoedecke/vicflora-offline/tree/main", # GitHub repository URL
        target = "_blank",                                                  # Open repository in a new browser tab
        class  = "text-muted",                                              # Muted link styling
        tags$i("VicFlora Offline Keys")                                     # Italicized dashboard title
      ),
      " by Sean Goedecke (2025)."
    )
  )
)

###################### CSS Rules & Interactive JavaScript ######################
# 1. Combined CSS for navbar, summary boxes, card headers, theme buttons, Leaflet legend, photo lightbox, and bracketed key
app_css <- "
  /* ---- Top navigation bar title font and compact padding ---- */
  .navbar-brand {
    font-family: 'Merriweather', Georgia, serif !important; /* Serif font matching headings */
    font-size: 1.15rem !important;                          /* Compact banner title size */
    font-weight: 400 !important;                            /* Regular weight instead of heavy bold */
    padding-block: 4px !important;                          /* Tight top & bottom banner padding */
  }
  
  /* ---- Navbar tab text colors: dark ocean blue on hover and when active ---- */
  .navbar-nav .nav-link {
    color: rgba(255, 255, 255, 0.9) !important; /* Crisp white for inactive tabs */
    transition: color 0.15s ease;               /* Smooth color fade on hover */
  }
  .navbar-nav .nav-link:hover,
  .navbar-nav .nav-link:focus,
  .navbar-nav .nav-link.active {
    color: #01579B !important;                  /* Box 5 deep mesophotic navy text & icon */
    font-weight: 600 !important;                /* Slightly bolder so dark blue stays sharp on green */
    background-color: transparent !important;   /* No background highlight box */
  }

  /* ---- Compact summary value box typography so all 5 fit cleanly in one row ---- */
  .bslib-value-box .card-body {
    padding: 0.45rem 1.75rem !important; /* Equal 0.45rem top/bottom padding and 1.75rem side padding */
  }
  .value-box-title { font-size: 0.8rem !important; }                               /* Small label text at top */
  .value-box-value { font-size: 0.95rem !important; margin-bottom: 0 !important; } /* Main metric size */

  /* ---- Colored card header bars with crisp white text across all 4 panels ---- */
  .card-header {
    background-color: #2E7D32 !important; /* Primary seaweed green header fill */
    color: #ffffff !important;            /* Crisp white header text */
    font-weight: 600 !important;          /* Semi-bold title weight */
    border-bottom: none !important;       /* Remove default grey bottom border */
  }

  /* ---- Theme-matched buttons across all 4 panels ---- */
  .btn-codium-outline {
    color: #2E7D32 !important;                /* Seaweed green text & border */
    border-color: #2E7D32 !important;
    background-color: transparent !important; /* Clear background until hovered */
  }
  .btn-codium-outline:hover {
    background-color: #2E7D32 !important; /* Fill with seaweed green on hover */
    color: #ffffff !important;            /* Switch text to white on hover */
  }

  /* ---- Solid buttons keep white text and darken automatically on hover ---- */
  .btn-codium-solid, .btn-codium-teal {
    color: #ffffff !important;           /* Crisp white text */
    transition: filter 0.15s ease;       /* Smooth darkening fade on hover */
  }
  .btn-codium-solid:hover, .btn-codium-teal:hover {
    color: #ffffff !important;           /* Keep text white on hover */
    filter: brightness(85%);             /* Automatically darken button shade on hover */
  }
  .btn-codium-solid {
    background-color: #1B5E20 !important; /* Box 1 deep kelp green fill */
    border-color: #1B5E20 !important;
  }
  .btn-codium-teal {
    background-color: #00838F !important; /* Box 3 shallow reef teal fill */
    border-color: #00838F !important;
  }
  
  /* ---- Panel 1: Auto-size Leaflet legend width to fit text without wrapping ---- */
  .leaflet-control.info.legend {
    width: max-content !important;         /* Size width automatically to longest text line */
    max-height: 365px !important;          /* Cap height so legend scrolls vertically on map */
    overflow-y: auto !important;           /* Scroll vertically instead of wrapping columns */
    overflow-x: hidden !important;         /* Prevent horizontal scrollbar */
    white-space: nowrap !important;        /* Keep color swatch and taxon name on 1 line */
    font-size: 0.78rem !important;         /* Compact legend font size */
    line-height: 1.4 !important;           /* Comfortable spacing between species rows */
    padding: 8px 18px 8px 10px !important; /* Extra right padding so scrollbar never crowds text */
  }

  /* ---- Panels 2 & 3: Zoomable thumbnail hover effect & white lightbox caption ---- */
  .zoomable-img {
    cursor: zoom-in;                                       /* Show magnifying-glass cursor on hover */
    transition: transform 0.2s ease, box-shadow 0.2s ease; /* Smooth zoom and shadow animation */
  }
  .zoomable-img:hover {
    transform: scale(1.015);                    /* Slightly enlarge thumbnail on hover */
    box-shadow: 0 4px 12px rgba(0, 0, 0, 0.15); /* Add soft drop shadow on hover */
  }
  #lightbox-caption { /* Uses # (ID) since only one shared lightbox caption exists on the page */
    color: #ffffff !important; /* Keep zoom pop-up title bright white */
  }

  /* ---- Panel 4: Full Bracketed Key layout & green theme-matched jump links ---- */
  .bracketed-couplet {
    padding: 12px 16px;               /* Comfortable spacing inside each couplet block */
    border-bottom: 1px solid #dee2e6; /* Thin horizontal divider between couplets */
  }
  .bracketed-couplet:last-child {
    border-bottom: none; /* Remove divider line under the very last couplet */
  }
  .bracketed-lead {
    display: flex;                  /* Place step number, description, and destination in one row */
    justify-content: space-between; /* Push destination to far right edge */
    align-items: flex-start;        /* Align multi-line descriptions to top of row */
    gap: 16px;                      /* Space between number, text, and destination */
    padding: 4px 0;                 /* Vertical breathing room between 1a and 1b */
  }
  .bracketed-num {
    min-width: 44px;  /* Wide enough for 2-digit IDs like 10a. without wrapping */
    font-weight: 700; /* Bold couplet label (e.g., 1a., 1b.) */
    color: #495057;   /* Dark charcoal grey */
  }
  .bracketed-desc {
    flex-grow: 1; /* Let description take up all remaining middle space */
  }
  .bracketed-dest {
    text-align: right;   /* Align target step or species name flush right */
    white-space: nowrap; /* Prevent step number or species name from wrapping */
    font-weight: 600;    /* Semi-bold destination text */
  }
  .bracketed-dest-species {
    color: #212529; /* Dark text for final identified species */
  }
  .bracketed-step-link {
    color: #2E7D32;                         /* Seaweed green jump-link text */
    text-decoration: none;                  /* Hide underline until hovered */
    padding: 2px 8px;                       /* Small clickable pill padding around step number */
    border-radius: 4px;                     /* Rounded corners on hover highlight */
    cursor: pointer;                        /* Show hand pointer on hover */
    transition: background-color 0.2s ease; /* Smooth green highlight fade */
  }
  .bracketed-step-link:hover {
    background-color: #e8f5e9;  /* Soft mint-green background on hover */
    text-decoration: underline; /* Underline step number on hover */
  }
  .couplet-highlight {
    background-color: #e8f5e9 !important;       /* Flash soft green when jumped to */
    transition: background-color 1.2s ease-out; /* Gradually fade highlight back to white */
  }
"

# 2. JavaScript for photo lightbox and bracketed key jump-links
app_js <- r"(
  /* ---- Track the active photo group and current photo position for the zoom pop-up ---- */
  var $gallery = $(); /* jQuery list of all thumbnail <img> elements in the clicked group */
  var idx = 0;        /* Position of the photo currently displayed (starts at 0) */

  /* ---- Load the photo at position i, update caption + [1/2] counter, and toggle arrows ---- */
  function showSlide(i) {
    if (!$gallery.length) return;                        /* Stop if no photos are loaded */
    idx = (i + $gallery.length) % $gallery.length;       /* Wrap around cleanly at both ends */
    var $img = $gallery.eq(idx);                         /* Grab the thumbnail at position idx */
    var cap = $img.attr("data-caption") || "";           /* Read its caption (or blank if none) */
    var count = $gallery.length > 1 ? " [" + (idx + 1) + "/" + $gallery.length + "]" : "";

    $("#lightbox-img").attr("src", $img.attr("src"));    /* Copy thumbnail image into pop-up */
    $("#lightbox-caption").html(cap + count);            /* Update pop-up title and counter */
    $("#lightbox-prev, #lightbox-next").toggle($gallery.length > 1); /* Hide arrows if only 1 photo */
  }

  /* ---- Open the zoom pop-up window when any thumbnail photo is clicked ---- */
  $(document).on("click", ".zoomable-img", function() {
    $gallery = $(".zoomable-img[data-group='" + $(this).attr("data-group") + "']"); /* Find all photos in group */
    showSlide($gallery.index(this));                                                /* Show clicked photo */
    bootstrap.Modal.getOrCreateInstance(document.getElementById("imageLightbox")).show(); /* Open modal */
  });

  /* ---- Cycle backward (-1) or forward (+1) when Prev/Next arrows are clicked ---- */
  $(document).on("click", "#lightbox-prev, #lightbox-next", function() {
    showSlide(idx + (this.id === "lightbox-next" ? 1 : -1)); /* Move +1 for Next, -1 for Prev */
  });

  /* ---- Smooth-scroll to target couplet and flash green highlight in Full Bracketed Key ---- */
  $(document).on("click", ".bracketed-step-link", function(e) {
    e.preventDefault();                                                  /* Prevent default anchor jump */
    var targetEl = document.getElementById($(this).attr("data-target")); /* Find target couplet */
    if (targetEl) {
      targetEl.scrollIntoView({ behavior: "smooth", block: "center" });  /* Scroll smoothly to center of screen */
      $(targetEl).addClass("couplet-highlight");                         /* Apply soft mint-green highlight */
      setTimeout(function() {
        $(targetEl).removeClass("couplet-highlight");                    /* Fade highlight away after 1.2 seconds */
      }, 1200);
    }
  });
)"

# 3. Shared JavaScript formatter to italicize scientific names in species dropdowns
# (keeps "sp. nov.", "cf.", and '"geppiorum4"' upright while italicizing the genus & species)
taxon_selectize_render <- I("{
  /* ---- Format each species option inside the open dropdown list ---- */
  option: function(item, escape) {
    var label = escape(item.label)
      .replace(/\\s*sp\\. nov\\./g, '</i> sp. nov.<i>')                   /* Keep 'sp. nov.' upright */
      .replace(' cf. ', '</i> cf. <i>')                                   /* Keep 'cf.' upright */
      .replace('&quot;geppiorum4&quot;', '</i>&quot;geppiorum4&quot;<i>') /* Keep '\"geppiorum4\"' upright */
      .replace(/<i><\\/i>/g, '');                                         /* Remove any empty <i></i> tags */
    return '<div><i>' + label + '</i></div>';
  },
  /* ---- Format each selected species tag pill inside the input box ---- */
  item: function(item, escape) {
    var label = escape(item.label)
      .replace(/\\s*sp\\. nov\\./g, '</i> sp. nov.<i>')                   /* Keep 'sp. nov.' upright */
      .replace(' cf. ', '</i> cf. <i>')                                   /* Keep 'cf.' upright */
      .replace('&quot;geppiorum4&quot;', '</i>&quot;geppiorum4&quot;<i>') /* Keep '\"geppiorum4\"' upright */
      .replace(/<i><\\/i>/g, '');                                         /* Remove any empty <i></i> tags */
    return '<div><i>' + label + '</i></div>';
  }
}")

################### UI Layout: page_navbar() Header & Theme ####################
ui <- tagList(
  page_navbar( # Full-page Bootstrap 5 layout with top navigation bar
    # 1. Global Bootstrap 5 theme, primary accent color, and Google Fonts
    theme = bs_theme(
      version      = 5,                          # Use Bootstrap version 5
      primary      = "#2E7D32",                  # Set primary accent color across all 4 tabs
      base_font    = font_google("Inter"),       # Body and UI control font
      heading_font = font_google("Merriweather") # Heading and navbar title serif font
    ),
    
    # 2. Inject unified CSS and JavaScript into HTML <head>
    header = tags$head(
      tags$style(HTML(app_css)), # Load custom CSS rules
      tags$script(HTML(app_js))  # Load interactive JS helpers
    ),
    
    # 3. Top navigation bar title and background color
    title          = tags$span("Hawaiʻi ", tags$em("Codium"), " Diversity"), # Italicize genus name in title
    navbar_options = navbar_options(bg = "#2E7D32"),                         # Deep seaweed green top banner
    
  ### PANEL 1: Specimen Map
  nav_panel(
    title = "Specimen Map",                           # Navigation tab label
    icon  = fa("map-location-dot", height = "0.9em"), # Navigation tab icon
    
    layout_sidebar(                                   # Two-column layout with collapsible left sidebar
      fillable = TRUE,                                # Stretch layout to fill viewport height
      
      # Sidebar: Study Context & Specimen Filters
      sidebar = sidebar(
        width = 310,                                  # Set sidebar width to 310 pixels
        open  = "open",                               # Keep sidebar expanded by default on startup
        
        # Introductory paragraphs describing the study and map
        p(
          "Explore the diversity of ", strong(em("Codium")), " in Hawaiʻi from",
          " both shallow and mesophotic habitats across the Main Hawaiian Islands", 
          " and the Papahānaumokuākea National Marine Sanctuary (PNMS)."
        ),
        p(
          "The 2025 Sherwood et al. paper studied the systematics and taxonomy",
          "of ", strong(em("Codium")), " (Bryopsidales, Chlorophyta) in the Hawaiian",
          " Islands, with description of six new species, making it one of the",
          " most thoroughly collected and studied marine algal genera from Hawaiʻi."
        ),
        
        p(
          "Use the filters below to explore specimens collected in this study by",
          "taxon, islands and atolls, collection date, depth, and specimen type.",
          "Click any marker on the map for collection details."
        ),
        
        # Collapsible accordion grouping sidebar controls into three sections
        accordion(
          open = c("Map Display", "Filter Specimens", "Search & Export"), # Keep all 3 panels open initially
          
          # Accordion 1: Toggle map marker coloring mode
          accordion_panel(
            title = "Map Display",               # Panel header label
            icon  = fa("map", height = "0.9em"), # Map icon
            radioButtons(
              inputId  = "color_by",             # Server input ID
              label    = "Color Points By",      # Control label
              choices  = c(                      # Display label -> server value
                "Taxon (Default)"      = "taxon",
                "Collection Depth (m)" = "depth"
              ),
              selected = "taxon"                 # Default to coloring pins by species
            )
          ),
          
          # Accordion 2: Multi-criteria specimen filters
          accordion_panel(
            title = "Filter Specimens",             # Panel header label
            icon  = fa("filter", height = "0.9em"), # Filter funnel icon
            
            # 1. Species (Taxon) multi-select dropdown (italicizes scientific names)
            make_multi_filter("taxon_filter",  "Species (Taxon)",  taxon_choices,  "All species", taxon_selectize_render),
            
            # 2. Islands & Atolls multi-select dropdown
            make_multi_filter("island_filter", "Islands & Atolls", island_choices, "All islands & atolls"),
            
            # 3. Collection Month multi-select dropdown
            make_multi_filter("month_filter",  "Collection Month", month_choices,  "All months"),
            
            # 4. Collection Year multi-select dropdown
            make_multi_filter("year_filter",   "Collection Year",  year_choices,   "All years"),
            
            # 5. Collection Depth range slider
            sliderInput(
              inputId = "depth_filter",          # Server input ID
              label   = "Collection Depth (m)",  # Slider label
              min     = min_depth,               # Minimum depth (0 m)
              max     = max_depth,               # Maximum depth (114 m)
              value   = c(min_depth, max_depth), # Default two-sided range spanning min to max
              step    = 1,                       # Increment slider by 1 meter
              post    = " m"                     # Append " m" unit label to slider numbers
            ),
            
            # 6. Type Specimen checkboxes (Holotype / Topotype)
            checkboxGroupInput(
              inputId  = "type_filter",             # Server input ID
              label    = "Type Specimens",          # Checkbox group label
              choices  = c("Holotype", "Topotype"), # Available type categories
              selected = NULL,                      # Start unchecked (shows all specimens)
              inline   = TRUE                       # Display checkboxes side-by-side horizontally
            ),
            
            # 7. Button to clear all active filters and reset search
            actionButton(
              inputId = "reset_filters",                     # Server input ID
              label   = tagList(fa("rotate-left", height = "0.85em"), " Reset All Filters"),
              class   = "btn-sm btn-codium-solid w-100 mt-2" # Deep kelp green solid button
            )
          ),
          
          # Accordion 3: Direct specimen ID lookup and CSV export
          accordion_panel(
            title = "Search & Export",                        # Panel header label
            icon  = fa("magnifying-glass", height = "0.9em"), # Magnifying glass icon
            tags$label("Find Specimen by ID", class = "fw-semibold mb-1 d-block"), # Bold input label
            textInput(
              inputId     = "voucher_search",                 # Server input ID
              label       = NULL,                             # Omit default label (using custom label above)
              placeholder = "Sherwood, BISH, Field, GenBank", # Hint showing searchable ID columns
              width       = "100%"                            # Stretch input box to full sidebar width
            ),
            tags$div(                                        # Horizontal flex container for Search & Clear buttons
              class = "d-flex gap-2 mb-2",
              actionButton(
                inputId = "search_btn",                      # Server input ID
                label   = "Search",                          # Button label
                class   = "btn-sm btn-codium-teal flex-fill" # Shallow reef teal button
              ),
              actionButton(
                inputId = "clear_btn",                # Server input ID
                label   = "Clear",                    # Button label
                class   = "btn-sm btn-codium-outline" # Primary green outline button
              )
            ),
            uiOutput("search_result_msg"),                    # Dynamic feedback message (found vs. not found)
            downloadButton(
              outputId = "download_csv",                      # Server output ID
              label    = "Download Specimens (CSV)",          # Download button label
              class    = "btn-sm btn-codium-solid w-100 mt-2" # Deep kelp green solid download button
            )
          )
        )
      ),
      
      # Main Panel Content: Summary Boxes, Map Card & Shared Footer
      # Five Summary Value Boxes arranged in a single equal-width row
      layout_column_wrap(
        width         = 1/5,   # Force all 5 boxes into one row (20% width each)
        fill          = FALSE, # Prevent boxes from stretching vertically
        heights_equal = "row", # Keep all 5 boxes matched to exact same height
        make_summary_box("Number of Specimens", "seedling",         "n_specimens",     "#1B5E20"),
        make_summary_box("Number of Taxon",     "sitemap",          "n_taxon",         "#388E3C"),
        make_summary_box("Islands & Atolls",    "map-location-dot", "n_islands",       "#00838F"),
        make_summary_box("Collection Date",     "calendar-days",    "collection_date", "#0277BD"),
        make_summary_box("Depth Range",         "anchor",           "depth_range",     "#01579B")
      ),
      
      # Interactive Leaflet Map Card
      card(
        id          = "map-card", # HTML ID for targeting map card styles
        full_screen = TRUE,       # Add expand-to-fullscreen toggle in bottom-right
        card_header("Hawaiian ", tags$em("Codium"), " Specimen Collection Locations"),
        div(
          style = "position: relative;",          # Relative wrapper so empty-state overlay sits on map
          leafletOutput("map", height = "520px"), # Render Leaflet map widget at 520px height
          uiOutput("empty_map_overlay")           # Conditional overlay when filters return 0 specimens
        )
      ),
      
      # Shared Citation & Acknowledgment Footer
      footer_banner
    ) # Close layout_sidebar()
  ), # Close Panel 1 nav_panel()
  
  ### PANEL 2: Interactive Dichotomous Key
  nav_panel(
    title    = "Interactive Key",                        # Navigation tab label
    icon     = fa("magnifying-glass", height = "0.9em"), # Navigation tab icon
    fillable = FALSE,                                    # Let the page scroll normally down the screen
    
    div(
      class = "container-lg py-4",                       # Centers content neatly with comfortable margins
      
      # Helpful usage tip banner with lightbulb icon
      make_tip("Hover over dotted-underlined terms for definitions, or click any photo to enlarge."),
      
      uiOutput("breadcrumb_ui"), # Shows the trail of choices picked so far
      
      # Main interactive couplet card
      card(
        card_header(textOutput("step_header")), # Shows current couplet number or "Identification Complete"
        card_body(uiOutput("couplet_ui")),      # Shows the 2 morphology choices or final species result
        card_footer(
          class = "d-flex gap-2",                 # Puts Previous Step and Start Over side-by-side
          actionButton(
            inputId = "key_back_btn",             # Server input ID for stepping back
            label   = tagList(fa("arrow-left", height = "0.85em"), " Previous Step"),
            class   = "btn-sm btn-codium-outline" # Primary green outline button
          ),
          actionButton(
            inputId = "key_reset_btn",           # Server input ID for starting over
            label   = tagList(fa("rotate-left", height = "0.85em"), " Start Over"),
            class   = "btn-sm btn-codium-solid"  # Deep kelp green solid button
          )
        )
      ),
      
      # Shared Citation & Acknowledgment Footer
      footer_banner
    ) # Close container-lg
  ), # Close Panel 2 nav_panel()
  
  ### PANEL 3: Species Comparison Gallery
  nav_panel(
    title    = "Species Comparison Gallery",      # Navigation tab label
    icon     = fa("book-open", height = "0.9em"), # Navigation tab icon
    fillable = FALSE,                             # Let the page scroll normally across all species cards
    
    div(
      class = "container-lg py-4",                # Centers content neatly with comfortable margins
      
      # Helpful usage tip banner
      make_tip("Hover over dotted-underlined terms for definitions, or click any photo to enlarge."),
      
      # Filter card for picking specific species to compare side-by-side
      card(
        class = "mb-4 shadow-sm",
        card_header(
          paste0("Filter species to compare side-by-side (leave blank to view all ", length(all_species_names), "):")
        ),
        card_body(
          div(
            class = "row align-items-center g-2",
            div(
              class = "col-md-10",
              selectizeInput(
                inputId  = "compare_species", # Server input ID for gallery species filter
                label    = NULL,              # Header bar already displays the prompt label
                choices  = all_species_names, # List of all species in the key
                multiple = TRUE,              # Let users pick multiple species at once
                width    = "100%",
                options  = list(
                  placeholder    = "Select 2 or more species to compare",
                  dropdownParent = "body",                # Lets dropdown spill out cleanly over cards below
                  plugins        = list("remove_button"), # Adds an "x" button to remove selected species
                  render         = taxon_selectize_render # Italicizes scientific names in the dropdown
                )
              )
            ),
            div(
              class = "col-md-2",
              actionButton(
                inputId = "gallery_clear_btn",       # Server input ID to clear selected species
                label   = tagList(fa("trash-can", height = "0.85em"), " Clear All"),
                class   = "btn-codium-outline w-100" # Primary green outline button
              )
            )
          )
        )
      ),
      
      uiOutput("species_gallery_ui"), # 2-column grid of species cards
      
      # Shared Citation & Acknowledgment Footer
      footer_banner
    ) # Close container-lg
  ), # Close Panel 3 nav_panel()
  
  ### PANEL 4: Full Bracketed Dichotomous Key
  nav_panel(
    title    = "Full Bracketed Key",            # Navigation tab label
    icon     = fa("list-ol", height = "0.9em"), # Navigation tab icon
    fillable = FALSE,                           # Let the page scroll normally down the full key
    
    div(
      class = "container-lg py-4",              # Centers content neatly with comfortable margins
      
      # Helpful usage tip banner
      make_tip("Hover over dotted-underlined terms for definitions, or click any green step number on the right to jump to that couplet."),
      
      # Full bracketed key card
      card(
        card_header(
          tags$span(
            class = "d-flex align-items-center gap-2",
            fa("bars", height = "0.95em"), # List icon
            tags$span("Bracketed Key Format — Hawaiian ", tags$em("Codium"))
          )
        ),
        card_body(
          class = "p-0",               # Removes inner padding so divider lines reach card edges
          uiOutput("bracketed_key_ui") # Renders all bracketed couplets with jump links
        )
      ),
      
      # Shared Citation & Acknowledgment Footer
      footer_banner
    ) # Close container-lg
  )  # Close Panel 4 nav_panel()
  ), # Close page_navbar()
  
  ### Shared Pop-Up Lightbox Window (Opens when clicking any photo on any tab)
  div(
    class = "modal fade", id = "imageLightbox", tabindex = "-1", `aria-hidden` = "true", # Hidden Bootstrap pop-up container
    div(
      class = "modal-dialog modal-xl modal-dialog-centered", # Large centered pop-up box
      div(
        class = "modal-content bg-dark text-white", # Dark background with white text
        
        # Top bar holding the photo caption and close "X" button
        div(
          class = "modal-header border-secondary py-2",
          h5(
            class = "modal-title",
            id    = "lightbox-caption", # JavaScript updates this title with each photo's caption
            "Reference Photo"           # Fallback title before a photo is clicked
          ),
          tags$button(
            type              = "button",
            class             = "btn-close btn-close-white", # White "X" button to close the pop-up
            `data-bs-dismiss` = "modal",
            `aria-label`      = "Close"
          )
        ),
        
        # Middle area holding the enlarged photo and Prev/Next navigation arrows
        div(
          class = "modal-body text-center p-2 position-relative d-flex align-items-center justify-content-center",
          style = "min-height: 50vh;", # Keep pop-up at least half the screen tall
          
          # Left arrow button to view previous photo in group
          tags$button(
            id    = "lightbox-prev", # JavaScript listens for clicks on this ID
            type  = "button",
            class = "btn btn-dark bg-opacity-75 border-secondary position-absolute start-0 ms-2",
            style = "z-index: 10;",  # Keep arrow button layered above the photo
            fa("chevron-left", height = "1.1em")
          ),
          
          # Main enlarged photo container (filled dynamically by JavaScript)
          tags$img(
            id    = "lightbox-img",                                           # JavaScript swaps this image's src when clicked
            src   = "",
            style = "max-width: 100%; max-height: 82vh; object-fit: contain;" # Fit full photo on screen without cropping
          ),
          
          # Right arrow button to view next photo in group
          tags$button(
            id    = "lightbox-next", # JavaScript listens for clicks on this ID
            type  = "button",
            class = "btn btn-dark bg-opacity-75 border-secondary position-absolute end-0 me-2",
            style = "z-index: 10;",  # Keep arrow button layered above the photo
            fa("chevron-right", height = "1.1em")
          )
        )
      )
    )
  )
) # Close tagList()

################################ Server Logic ##################################
server <- function(input, output, session) {
  
  ### PANEL 1: Server Logic: Search, Filters, Summary Boxes & Map
  # 1. Multi-Column Specimen ID Search
  voucher_query <- reactiveVal("")                       # Reactive value storing active uppercase search string
  
  observeEvent(input$search_btn, {                       # Triggered when user clicks the "Search" button
    voucher_query(toupper(trimws(input$voucher_search))) # Trim whitespace, convert to uppercase, and store query
  })
  
  observeEvent(input$clear_btn, {                          # Triggered when user clicks the "Clear" button
    voucher_query("")                                      # Reset stored search query to empty string
    updateTextInput(session, "voucher_search", value = "") # Clear visible text inside the search input box
  })
  
  # Reactive subset matching the search query across all 5 ID columns at once
  search_matches <- reactive({
    q <- voucher_query()         # Retrieve current search query
    if (!nzchar(q)) return(NULL) # Return NULL if search query is empty
    
    data |>
      filter(                    # Keep rows where ANY of the 5 ID columns matches q
        if_any(c(Sherwood, BISH, Field, rbcL, tufA), ~ str_detect(toupper(coalesce(.x, "")), fixed(q)))
      )
  })
  
  # Render feedback message below the Search/Clear buttons
  output$search_result_msg <- renderUI({
    q <- voucher_query()         # Retrieve current search query
    if (!nzchar(q)) return(NULL) # Display nothing when no search is active
    matches <- search_matches()  # Retrieve matching rows
    
    if (nrow(matches) == 0) { # Show red error text if no specimens matched
      tags$small(class = "text-danger d-block mb-1", paste0("No specimen found for \u201c", q, "\u201d."))
    } else {                  # Show green confirmation with matching Sherwood ID(s)
      tags$small(
        class = "text-success d-block mb-1",
        fa("circle-check", height = "0.85em"),
        paste0(" Found ", nrow(matches), " specimen(s): ", paste(matches$Sherwood, collapse = ", "))
      )
    }
  })
  
  # 2. Filtered Dataset (Combines ID Search + Sidebar Filters)
  df_filtered <- reactive({
    # If a specific ID search is active, bypass sidebar filters and show matching specimen(s)
    if (nzchar(voucher_query())) return(search_matches())
    
    # Check whether the user moved the depth slider away from its full default range
    depth_moved <- !is.null(input$depth_filter) &&
      (input$depth_filter[1] > min_depth || input$depth_filter[2] < max_depth)
    
    # Apply all active sidebar filters in one clean pipeline
    data |>
      filter(
        length(input$taxon_filter)  == 0 | Taxon %in% input$taxon_filter,                                 # 1. Species
        length(input$island_filter) == 0 | Island %in% input$island_filter,                               # 2. Islands & Atolls
        length(input$month_filter)  == 0 | as.character(Month) %in% input$month_filter,                   # 3. Collection Month
        length(input$year_filter)   == 0 | Year %in% as.numeric(input$year_filter),                       # 4. Collection Year
        !depth_moved | (!is.na(Depth) & Depth >= input$depth_filter[1] & Depth <= input$depth_filter[2]), # 5. Depth
        length(input$type_filter)   == 0 | Type %in% input$type_filter                                    # 6. Type Specimens
      )
  })
  
  # Reset All Filters & Search when "Reset All Filters" button is clicked
  observeEvent(input$reset_filters, {
    updateSelectizeInput(session, "taxon_filter",  selected = character(0))         # Clear species dropdown
    updateSelectizeInput(session, "island_filter", selected = character(0))         # Clear islands dropdown
    updateSelectizeInput(session, "month_filter",  selected = character(0))         # Clear months dropdown
    updateSelectizeInput(session, "year_filter",   selected = character(0))         # Clear years dropdown
    updateSliderInput(   session, "depth_filter",  value = c(min_depth, max_depth)) # Reset slider to full range
    updateCheckboxGroupInput(session, "type_filter", selected = character(0))       # Uncheck Holotype/Topotype
    
    # Also clear any active ID search
    voucher_query("")                                      # Reset reactive search query
    updateTextInput(session, "voucher_search", value = "") # Clear search text input box
  })
  
  # 3. CSV Download Handler
  output$download_csv <- downloadHandler(
    filename = function() {                                   # Generate dynamic filename with today's date
      paste0("Hawaiian_Codium_Specimens_", Sys.Date(), ".csv")
    },
    content = function(file) {                                # Write currently filtered rows to UTF-8 CSV
      df_filtered() |>
        select(-any_of(c("marker_color", "legend_color"))) |> # Drop internal map & legend styling columns
        readr::write_csv(file)                                # Save CSV preserving Hawaiian diacritics
    }
  )
  
  # 4. Five Summary Value Boxes
  # Box 1: Number of specimens ("X of 118")
  output$n_specimens <- renderText({
    paste(nrow(df_filtered()), "of", nrow(data)) # Compare filtered row count to total dataset rows
  })
  
  # Box 2: Number of taxon ("X of 18")
  output$n_taxon <- renderText({
    paste(
      n_distinct(df_filtered()$Taxon, na.rm = TRUE), # Count unique taxa in filtered data
      "of",
      n_distinct(data$Taxon, na.rm = TRUE)           # Compare against total unique taxa in dataset
    )
  })
  
  # Box 3: Number of islands and atolls ("X of 16")
  output$n_islands <- renderText({
    paste(
      n_distinct(df_filtered()$Island, na.rm = TRUE), # Count unique islands/atolls in filtered data
      "of",
      n_distinct(data$Island, na.rm = TRUE)           # Compare against total unique islands/atolls
    )
  })
  
  # Box 4: Collection date (Month and Year only)
  output$collection_date <- renderText({
    dates <- df_filtered()$Date[!is.na(df_filtered()$Date)] # Extract non-NA dates from filtered data
    if (length(dates) == 0) return("-")                     # Display "-" if no valid dates remain
    min_d <- format(min(dates), "%b %Y")                    # Format earliest date as "Mon YYYY"
    max_d <- format(max(dates), "%b %Y")                    # Format latest date as "Mon YYYY"
    if (min_d == max_d) min_d else paste(min_d, "-", max_d) # Show single date if min == max, else range
  })
  
  # Box 5: Depth range (in meters)
  output$depth_range <- renderText({
    depths <- df_filtered()$Depth[!is.na(df_filtered()$Depth)] # Extract non-NA depths from filtered data
    if (length(depths) == 0) return("-")                       # Display "-" if no depth data remain
    if (min(depths) == max(depths)) {                          # Show single depth if min == max
      paste0(min(depths), "m")
    } else {                                                   # Otherwise show "min-max m" range
      paste0(min(depths), "-", max(depths), "m")
    }
  })
  
  # 5. Empty Map Overlay (shown when filters return 0 rows)
  output$empty_map_overlay <- renderUI({
    req(nrow(df_filtered()) == 0) # Only render overlay when filtered dataframe is empty
    div(                          # Semi-transparent white backdrop covering the map
      style = paste(
        "position: absolute; top: 0; left: 0; right: 0; bottom: 0;",
        "display: flex; flex-direction: column;",
        "align-items: center; justify-content: center;",
        "background: rgba(255,255,255,0.82); z-index: 500; pointer-events: none;"
      ),
      tags$div( # Centered message box inside overlay
        style = "text-align: center; padding: 24px;",
        fa("map-location-dot", height = "2.5em", fill = "#adb5bd"), # Muted grey map icon
        tags$h5("No specimens match these filters", class = "mt-3 mb-1 text-muted"), # Main heading
        tags$p( # Helpful instruction to reset filters
          class = "text-muted small mb-0",
          "Try adjusting your filters or click ",
          tags$strong("Reset All Filters"),
          " to start over."
        )
      )
    )
  })
  
  # 6. Base Leaflet Map
  output$map <- renderLeaflet({
    leaflet(options = leafletOptions(zoomSnap = 0.25)) |> # Allow fractional zoom increments (0.25 steps)
      addProviderTiles(providers$Esri.WorldImagery) |>    # Add Esri satellite imagery base layer
      setView(lng = -166.7, lat = 22.0, zoom = 5.25) |>   # Center view over full Hawaiian Archipelago & PMNM
      addEasyButton(                                                               # Button 1: Reset zoom
        easyButton(
          icon    = "ion-earth",                                                   # Globe icon from Ionicons
          title   = "Reset Map View",                                              # Hover tooltip text
          onClick = JS("function(btn, map){ map.setView([22.0, -166.7], 5.25); }") # Reset to [lat, lng], zoom
        )
      ) |>
      addEasyButton(                      # Button 2: Toggle legend visibility on/off
        easyButton(
          icon    = "fa-list",            # List icon from FontAwesome
          title   = "Show / Hide Legend", # Hover tooltip text
          onClick = JS("function(btn, map){               // Toggle Bootstrap's built-in .d-none class on legend
            document.querySelectorAll('.info.legend').forEach(el => el.classList.toggle('d-none'));
          }")
        )
      )
  })
  
  # 7. Reactive Marker & Legend Updates via leafletProxy()
  observe({
    df <- df_filtered() # Re-run whenever filtered dataset or color mode changes
    
    proxy <- leafletProxy("map") |> # Target existing map instance without redrawing tiles
      clearMarkers() |>             # Remove previous circle or awesome markers
      clearMarkerClusters() |>      # Remove previous marker cluster groups
      clearControls()               # Remove active legend before redrawing
    
    if (nrow(df) == 0) return() # Exit early if no specimens match current filters
    
    if (input$color_by == "depth") {
      # Filter to rows that have depth measurements
      df_depth <- df |> filter(!is.na(Depth)) # Keep only specimens with recorded depth values
      if (nrow(df_depth) == 0) return()       # Exit early if none of the filtered rows have depth
      
      # Calculate 7 evenly spaced tick marks across the full dataset's depth range (0 to 114 m)
      depth_breaks <- round(seq(min(data$Depth, na.rm = TRUE),
                                max(data$Depth, na.rm = TRUE),
                                length.out = 7))
      
      # Reverse viridis so shallow = bright yellow-green, deep = dark purple-blue
      pal <- colorNumeric(
        palette = "viridis",
        domain  = range(data$Depth, na.rm = TRUE),
        reverse = TRUE
      )
      
      # Draw depth-colored circle markers and add continuous color legend
      proxy |>
        addCircleMarkers(
          data        = df_depth,
          lng         = ~Long,
          lat         = ~Lat,
          radius      = 7,                   # Marker circle radius in pixels
          color       = "white",             # White outer border for contrast against satellite imagery
          fillColor   = ~pal(Depth),         # Map depth value to viridis color
          fillOpacity = 0.85,                # Slight transparency for overlapping points
          weight      = 1.5,                 # Border stroke thickness
          label       = ~lapply(paste0(format_taxon(Taxon), " (", Depth, " m)"), HTML), # Hover label
          popup       = make_popup(df_depth) # Standardized popup with clickable GenBank links
        ) |>
        addLegend(
          position = "topright",          # Place legend in upper-right corner of map
          pal      = pal,                 # Color palette function
          values   = na.omit(data$Depth), # Full depth distribution for legend gradient
          bins     = depth_breaks,        # Custom 7-step tick marks reaching 114 m
          title    = "Depth (m)",         # Legend header
          opacity  = 0.9                  # Legend background opacity
        )
    } else {
      # Default: Custom 18-taxon Ionicons Leaf Markers
      filtered_icons <- awesomeIcons(
        icon        = "ion-leaf",     # Leaf-shaped icon from Ionicons library
        library     = "ion",          # Specify Ionicons icon set
        iconColor   = "white",        # White leaf symbol inside pin
        markerColor = df$marker_color # Pre-assigned species color from assign_taxon_color()
      )
      
      # Build sorted legend table for the taxa currently visible on the map
      legend_df <- df |>
        distinct(Taxon, legend_color) |> # Extract unique visible taxa and their hex colors
        filter(!is.na(Taxon)) |>         # Exclude any NA taxa
        arrange(Taxon)                   # Sort alphabetically
      
      proxy |>
        addAwesomeMarkers(
          data  = df,
          lng   = ~Long,
          lat   = ~Lat,
          icon  = filtered_icons,
          label = ~lapply(format_taxon(Taxon), HTML), # Formatted scientific name on hover
          popup = make_popup(df),                                # Standardized popup with clickable GenBank links
          clusterOptions = markerClusterOptions(                 # Cluster nearby pins to prevent overlap at low zoom
            showCoverageOnHover     = TRUE,                      # Highlight cluster polygon boundary on hover
            maxClusterRadius        = 25,                        # Cluster pins within 25 pixels of each other
            disableClusteringAtZoom = 15                         # Uncluster into individual pins at zoom level 15+
          )
        ) |>
        addLegend(
          position = "topright",                                             # Place taxon legend in upper-right corner
          colors   = legend_df$legend_color,                                 # Hex codes matching the awesomeMarkers pins
          labels   = lapply(format_taxon(legend_df$Taxon), HTML), # Formatted HTML species names
          title    = "Taxon",                                                # Legend header
          opacity  = 0.9                                                     # Legend swatch opacity
        )
    }
  })
  
  ### PANEL 2: Server Logic: Interactive Dichotomous Key
  # 1. Track User's Path & Current Position in the Key
  # Empty table that records each couplet step the user picks along the way
  path_history <- reactiveVal(
    tibble(Couplet_ID = character(), Description = character(), Destination = character())
  )
  
  # Figure out which couplet number we're on right now (starts at "1") or the final species name
  current_node <- reactive({
    df <- path_history()           # Grab the table of choices made so far
    if (nrow(df) == 0) return("1") # If no choices made yet, start at Couplet 1
    tail(df$Destination, 1)        # Otherwise, go to wherever the last choice pointed
  })
  
  # 2. Breadcrumb Trail UI (shows a summary box of all steps picked so far)
  output$breadcrumb_ui <- renderUI({
    df <- path_history()            # Grab the table of choices made so far
    if (nrow(df) == 0) return(NULL) # Hide this box on Couplet 1 before any choice is made
    
    # Turn each past choice into a small rounded badge
    trail_items <- map(seq_len(nrow(df)), function(i) {
      # Shorten long descriptions to 45 characters so the badges stay neat and compact
      short_desc <- if (nchar(df$Description[i]) > 45) {
        paste0(str_sub(df$Description[i], 1, 45), "...")
      } else {
        df$Description[i]
      }
      span(
        class = "badge bg-light text-dark border me-2 mb-1 p-2",
        style = "font-weight: normal; font-size: 0.85rem;",
        tagList(tags$strong(paste0("Step ", df$Couplet_ID[i], ": ")), short_desc)
      )
    })
    
    # Wrap the badges inside a matching green-header card
    card(
      class = "mb-3 shadow-sm",
      card_header(
        tags$span(fa("route", fill = "#ffffff", height = "0.9em")), # White route icon on green header bar
        " Identification Path Taken:"
      ),
      card_body(
        class = "py-2 px-3", # Compact inner padding around the step badges
        div(trail_items)     # Plain div keeps step badges lined up side-by-side
      )
    )
  })
  
  # 3. Dynamic Card Header & Main Couplet / Final Species Display
  # Update the main card's green header bar depending on whether we're still choosing or finished
  output$step_header <- renderText({
    node <- current_node()              # Check current position in the key
    if (str_detect(node, "^[0-9]+$")) { # If node is a number (e.g., "1", "2"), show couplet prompt
      paste("Couplet", node, "— Select the matching morphology:")
    } else {                            # Otherwise, node is a species name so we're done!
      "Identification Complete"
    }
  })
  
  # Draw either the 2 morphology choice cards OR the final identified species screen
  output$couplet_ui <- renderUI({
    node <- current_node() # Check current position in the key
    
    if (str_detect(node, "^[0-9]+$")) {
      # Still keying out: grab the two rows (e.g., 1a and 1b) for the current couplet number
      choices_df <- key_df |> filter(Step_Num == node)
      
      # Build a clickable choice card for each option (choice_1 and choice_2)
      choice_cards <- map(seq_len(nrow(choices_df)), function(i) {
        couplet_id     <- choices_df$Couplet_ID[i]                                    # Couplet ID (e.g., "1a" or "1b")
        btn_id         <- paste0("choice_", i)                                        # Button input ID ("choice_1" or "choice_2")
        img_info       <- get_image_info(paste0("couplet_", couplet_id), captions_df) # Look for matching photos
        
        card(
          class = "shadow-sm h-100", # Make both cards match in height
          card_body(
            class = "d-flex flex-column justify-content-between", # Push "Select" button to bottom of card
            div(
              render_photo_gallery(img_info, group_id = paste0("grp_", couplet_id), max_h = "190px"), # Photos if available
              div(
                class = "mb-3",
                tags$strong(paste0(couplet_id, ". ")),               # Bold couplet ID (e.g., "1a. ")
                add_tooltips(choices_df$Description[i], glossary_df) # Couplet description with glossary tooltips
              )
            ),
            actionButton(
              inputId = btn_id,
              label   = paste("Select", couplet_id),
              class   = "btn-codium-teal w-100" # Full-width shallow reef teal button
            )
          )
        )
      })
      
      # Place both choice cards side-by-side in 2 equal columns
      layout_column_wrap(
        width         = 1/2,
        heights_equal = "row",
        !!!choice_cards
      )
      
    } else {
      # Final species reached! Build a bulleted list of all traits selected along the way
      summary_list <- render_trait_list(path_history(), glossary_df)
      species_imgs <- get_image_info(node, captions_df) # Look for reference photos of the identified species
      
      div(
        class = "alert alert-success mb-0", # Soft green completion box
        div(
          class = "row align-items-start",
          # Left column (or full width if no photos exist): species name + selected traits
          div(
            class = if (!is.null(species_imgs)) "col-md-6" else "col-12",
            h4(
              tags$span(fa("circle-check", fill = "#1B5E20", height = "1em")), # Green checkmark icon
              " Species Identified:"
            ),
            h2(HTML(format_taxon(node)), class = "mb-3"), # Italicized scientific name
            hr(),
            h6("Diagnostic Characters Selected:"),
            tags$ul(summary_list) # Bulleted summary of every step taken
          ),
          # Right column (only shown if photos exist): clickable reference photo gallery
          if (!is.null(species_imgs)) {
            div(
              class = "col-md-6",
              render_photo_gallery(species_imgs, group_id = "sp_identified", max_h = "240px")
            )
          }
        )
      )
    }
  })
  
  # 4. Button Click Handlers (Select Choice, Previous Step, Start Over)
  # Function that adds the clicked couplet row to path_history()
  record_choice <- function(choice_index) {
    choices_df   <- key_df |> filter(Step_Num == current_node())
    selected_row <- choices_df |> slice(choice_index) |> select(Couplet_ID, Description, Destination)
    path_history(bind_rows(path_history(), selected_row)) # Append new choice to bottom of history table
  }
  
  observeEvent(input$choice_1, { record_choice(1) }) # Save choice when first "Select" button is clicked
  observeEvent(input$choice_2, { record_choice(2) }) # Save choice when second "Select" button is clicked
  
  # Go back one step when "Previous Step" is clicked
  observeEvent(input$key_back_btn, {
    df <- path_history()
    if (nrow(df) > 0) {
      path_history(df |> slice(-n())) # Remove the most recent row from history
    }
  })
  
  # Reset all the way back to Couplet 1 when "Start Over" is clicked
  observeEvent(input$key_reset_btn, {
    path_history(path_history() |> slice(0)) # Empty out the entire history table
  })
  
  ### PANEL 3: Server Logic: Species Comparison Gallery
  # 1. Build the Grid of Species Comparison Cards
  output$species_gallery_ui <- renderUI({
    selected <- input$compare_species # Grab whichever species the user picked in the filter
    
    # If no species are selected in the dropdown, show all 18 species; otherwise show only the picked ones
    profiles_to_show <- if (is.null(selected) || length(selected) == 0) {
      all_species_profiles
    } else {
      keep(all_species_profiles, ~ .x$species %in% selected)
    }
    
    # Create a card for each species showing its photos and full list of diagnostic traits
    cards <- map(seq_along(profiles_to_show), function(i) {
      sp            <- profiles_to_show[[i]]$species   # Species name
      sp_imgs       <- get_image_info(sp, captions_df) # Look for matching photos & captions in Images/
      trait_bullets <- render_trait_list(profiles_to_show[[i]]$traits, glossary_df) # Turn traits into bullets
      
      card(
        class = "shadow-sm h-100",                   # Make cards in the same row match in height
        card_header(
          h5(class = "mb-0", HTML(format_taxon(sp))) # Italicized scientific name in green header bar
        ),
        card_body(
          render_photo_gallery(sp_imgs, group_id = paste0("gal_sp_", i), max_h = "200px"), # Photos if available
          h6(class = "text-muted mt-2", "Diagnostic Key Characters:"),
          tags$ul(class = "mb-0", trait_bullets) # Bulleted list of diagnostic traits
        )
      )
    })
    
    # Arrange all species cards into a clean 2-column grid
    layout_column_wrap(
      width         = 1/2,
      heights_equal = "row",
      !!!cards
    )
  })
  
  # 2. Clear Species Comparison Filter
  # Empty the species comparison dropdown when the "Clear All" button is clicked
  observeEvent(input$gallery_clear_btn, {
    updateSelectizeInput(session, "compare_species", selected = character(0))
  })
  
  ### PANEL 4: Server Logic: Full Bracketed Dichotomous Key
  # Render Every Couplet in Classic Bracketed Format with Clickable Jump-Links
  output$bracketed_key_ui <- renderUI({
    steps <- unique(key_df$Step_Num) # List of all couplet numbers in order (1, 2, 3...)
    
    # Loop through each couplet number and build its block (e.g., 1a and 1b together)
    couplet_blocks <- map(steps, function(st) {
      sub_df <- key_df |> filter(Step_Num == st)  # Get the two rows belonging to couplet number st
      
      # Build each row inside the couplet (left = ID, middle = description, right = next step or species)
      leads <- map(seq_len(nrow(sub_df)), function(r) {
        dest           <- sub_df$Destination[r]        # Where this choice leads (a number or species name)
        is_step        <- str_detect(dest, "^[0-9]+$") # TRUE if destination is another step number
        
        div(
          class = "bracketed-lead",
          div(class = "bracketed-num", paste0(sub_df$Couplet_ID[r], ".")),                 # Couplet ID (e.g., "1a.")
          div(class = "bracketed-desc", add_tooltips(sub_df$Description[r], glossary_df)), # Morphology description with tooltips
          div(
            class = paste("bracketed-dest", if (!is_step) "bracketed-dest-species"),
            if (is_step) {
              # If it jumps to another step, make the number a clickable green jump-link
              tags$a(
                class         = "bracketed-step-link",
                `data-target` = paste0("couplet-block-", dest), # Tells JavaScript which couplet ID to scroll to
                title         = paste("Jump to Couplet", dest),
                dest
              )
            } else {
              # If it ends at a species, display the formatted scientific name
              HTML(format_taxon(dest))
            }
          )
        )
      })
      
      # Wrap the two leads (e.g., 1a and 1b) together with an ID anchor so jump-links can scroll here
      div(
        id    = paste0("couplet-block-", st),
        class = "bracketed-couplet",
        leads
      )
    })
    
    div(couplet_blocks) # Combine all couplet blocks into the card body
  })
}

############################## Launch Shiny App! ###############################
shinyApp(ui, server)
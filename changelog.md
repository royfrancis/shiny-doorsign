# Versions

## v2.2.0

- 2026-12-29
- Door sign
    - One template for 1 to 5 persons instead of five templates
    - Left and right logos can be selected or uploaded, and their height can be changed
    - 4 backgrounds to select from, or upload an image
    - Settings for font, text color and trim color
    - The trim line can be hidden
- Fonts
    - Any font from Google Fonts can be selected
    - Other writing systems, symbols and emoji are printed with Noto fonts
    - A message is shown if a font can not be downloaded or if letters are missing
- Interface
    - The app can be used while a preview is created
    - A message is shown if the door sign has more than one page
    - Line breaks in the details of a person are kept
    - Update, Reset and Download stay at the bottom of the sidebar
    - Reset asks for confirmation and also clears uploaded images
    - Sliders for sizes and spacing
    - White sidebar and Geist as interface font
    - Added help for text formatting
    - Added a favicon and a description for shared links
    - SVG images can be uploaded
- Deployment
    - R 4.6.2 and Quarto 1.11.10
    - The container runs Shiny Server on port 3838 instead of 8787
    - Images are also pushed to GHCR
    - Added a pixi environment to run the app locally
- Other
    - Files of all users are also deleted when the app is stopped
    - Only 6 Lato font files are included

## v2.1.3

- 2025-01-10
- Added a setting for letter spacing

## v2.1.2

- 2025-01-10
- Corrected Lato font

## v2.1.1

- 2025-01-01
- Interface
    - Larger validation messages
- Other
    - Updated R and Quarto
    - Files are deleted when a session ends
    - Folders are copied with R instead of bash
    - Changed file name to lowercase

## v2.1

- 2024-01-13
- Door sign
    - Fixed image masking
- Interface
    - Added a message about the update button
- Other
    - PDFs are created in a temporary folder
    - Updated GitHub actions and added the `latest` image tag

## v2.0

- 2024-01-09
- Door signs are created with Quarto and Typst
- Supports up to 5 persons
- Interface
    - New layout with bslib
- Deployment
    - Added a Shiny Server config

## v1.2

- 2022-08-29
- Added an update button

## v1.1.2

- 2020-12-07
- Fixed shinyBS dependency

## v1.1.1

- 2020-12-07
- Updated formatting

## v1.1.0

- 2020-11-18
- Updated README and preview

## v1.0.0

- 2020-11-04
- First version

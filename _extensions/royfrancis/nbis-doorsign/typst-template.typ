// the sign is the left half of the paper
#let sign-width = 148.5mm
#let sign-margin = 10mm
#let sign-height = 210mm
#let content-width = sign-width - 2 * sign-margin
#let bottom-margin = 15mm

// default sizes for one to five persons, the last one is also used for more persons
#let default-sizes = (
  (profile-height: 60mm, font-size: 16pt, gap-above: 20mm, gap-below: 6mm),
  (profile-height: 40mm, font-size: 14pt, gap-above: 5mm, gap-below: 1mm),
  (profile-height: 30mm, font-size: 12pt, gap-above: 10mm, gap-below: 1mm),
  (profile-height: 30mm, font-size: 12pt, gap-above: 10mm, gap-below: 1mm),
  (profile-height: 26mm, font-size: 11pt, gap-above: 5mm, gap-below: 0mm),
)

// convert hex string to color, the dollar sign is doubled for pandoc
#let parse-color(name, value) = {
  assert(
    type(value) == str and value.match(regex("^#([0-9a-fA-F]{3,4}|[0-9a-fA-F]{6}|[0-9a-fA-F]{8})$$")) != none,
    message: name + " must be a quoted hex color that starts with #, for example \"#444444\""
  )
  rgb(value)
}

// stop if a size has no unit or a unit that is not supported, or is negative
#let check-sizes(sizes, negative: false) = {
  for (name, value) in sizes {
    assert(
      type(value) == length,
      message: name + " needs a unit (mm, cm, in, pt or em), for example 30mm or 12pt"
    )
    assert(
      negative or (value.abs >= 0pt and value.em >= 0),
      message: name + " must not be negative"
    )
  }
}

// round image, cropped from the center
#let portrait(source, size) = box(
  clip: true,
  radius: 50%,
  width: size,
  height: size,
  image(source.path, alt: source.alt, width: size, height: size, fit: "cover")
)

// name with text below
#let details(person) = stack(
  spacing: 1em,
  ..(
    if person.name != none { text(size: 1.4em, weight: 600, person.name) },
    person.text,
  ).filter(it => it != none)
)

// image above the name, reduced in size if there is not enough height for the text
#let person-stacked(person, image-size, gap-below, max-height) = context {
  let info = details(person)
  let text-height = measure(width: content-width, info).height
  let space = max-height - text-height - gap-below.to-absolute() - 1em.to-absolute()
  let size = calc.min(image-size, calc.max(space, 0pt))
  stack(
    spacing: 1em,
    ..if person.image != none { (pad(bottom: gap-below, portrait(person.image, size)),) },
    info
  )
}

// image to the left of the name, the width of the image is kept if it is missing
#let person-row(person, image-size, gap-below) = grid(
  columns: (calc.max(0.3 * content-width, image-size + 5mm), 1fr),
  if person.image != none {
    pad(bottom: gap-below, portrait(person.image, image-size))
  },
  align(start + horizon, details(person))
)

#let nbis-doorsign(

  title: none,
  persons: (),
  lang: "en",
  region: none,
  logo-left: none,
  logo-right: none,
  logo-left-height: 9mm,
  logo-right-height: 9mm,
  bg-image: none,
  profile-height: auto,
  gap-above: auto,
  gap-below: auto,
  font: "Lato",
  font-size: auto,
  tracking: 0.02em,
  text-color: "#444444",
  trim-color: "#c0c0c0",
  body

) = {

  // sizes that are not set depend on the number of persons
  let defaults = default-sizes.at(calc.clamp(persons.len(), 1, default-sizes.len()) - 1)
  let pick(name, value) = if value == auto { defaults.at(name) } else { value }
  let profile-height = pick("profile-height", profile-height)
  let gap-above = pick("gap-above", gap-above)
  let gap-below = pick("gap-below", gap-below)
  let font-size = pick("font-size", font-size)

  check-sizes((
    logo-left-height: logo-left-height,
    logo-right-height: logo-right-height,
    profile-height: profile-height,
    gap-above: gap-above,
    gap-below: gap-below,
    font-size: font-size,
  ))
  check-sizes((tracking: tracking), negative: true)
  assert(font-size.abs > 0pt or font-size.em > 0, message: "font-size must be larger than zero")

  // sizes in em are relative to the font size
  let font-size = font-size.abs + font-size.em * 11pt
  let absolute(size) = size.abs + size.em * font-size

  // the image is beside the text for more than two persons, and leaves space for the text
  let stacked = persons.len() <= 2
  let max-image = if stacked { content-width } else { content-width / 2 }
  let image-size = calc.min(absolute(profile-height), max-image)

  // pdf metadata
  set document(title: title)

  let text-color = parse-color("text-color", text-color)

  // body font, all other text sizes are relative to this
  // letters that the font does not have are taken from other installed fonts
  set text(
    font-size,
    font: font,
    fill: text-color,
    weight: "regular",
    tracking: tracking,
    lang: lang,
    region: region
  )
  show raw: set text(font: font)

  // styles that a brand file can change are set, so that the template keeps its own
  set par(leading: 0.65em)
  set line(stroke: black)
  set table.hline(stroke: black)
  show link: set text(fill: text-color)
  show heading: set text(font: font, fill: text-color, weight: "bold", style: "normal")
  show heading: set par(leading: 0.65em)

  // space above and below the logos
  let logo-top = 15.5mm
  let logo-bottom = 10.5mm
  let logo-space = calc.max(absolute(logo-left-height), absolute(logo-right-height)) + logo-bottom

  let top-margin = logo-top + logo-space + absolute(gap-above)
  let content-height = sign-height - top-margin - bottom-margin

  set page(
    paper: "a4",
    flipped: true,
    fill: auto,
    numbering: none,
    margin: (
      left: sign-margin,
      right: 297mm - sign-width + sign-margin,
      top: top-margin,
      bottom: bottom-margin
    ),
    header-ascent: 0pt,

    // image on the sign, and a line for cutting or folding
    background: {
      if bg-image != none {
        place(top + left, image(bg-image.path, alt: bg-image.alt, width: sign-width, height: 100%, fit: "cover"))
      }
      if trim-color != none {
        place(top + left, dx: sign-width, line(
          angle: 90deg,
          length: 100%,
          stroke: (paint: parse-color("trim-color", trim-color), thickness: 1pt, dash: "dashed")
        ))
      }
    },

    // the logos keep their side for all languages
    header: align(top, pad(top: logo-top, text(dir: ltr, grid(
      columns: (1fr, 1fr),
      column-gutter: 5mm,
      align(left + horizon, if logo-left != none {
        image(logo-left.path, alt: logo-left.alt, height: logo-left-height, fit: "contain")
      }),
      align(right + horizon, if logo-right != none {
        image(logo-right.path, alt: logo-right.alt, height: logo-right-height, fit: "contain")
      }),
    ))))
  )

  // persons that do not fit continue on a new sign
  let has-images = persons.any(person => person.image != none)
  for (i, person) in persons.enumerate() {
    block(
      above: if i == 0 { 0pt } else { 1.5em },
      below: 0pt,
      width: 100%,
      breakable: false,
      if stacked {
        person-stacked(person, image-size, gap-below, content-height)
      } else if has-images {
        person-row(person, image-size, gap-below)
      } else {
        details(person)
      }
    )
  }

  // optional free text
  v(2em, weak: true)
  body
}

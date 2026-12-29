#show: nbis-doorsign.with(
  $if(title)$
    title: [$title$],
  $endif$

  $if(persons)$
    persons: (
      $for(persons)$
        (
          name: $if(it.name)$[$it.name$]$else$none$endif$,
          text: $if(it.text)$[$it.text$]$else$none$endif$,
          image: $if(it.image)$ $it.image$ $else$none$endif$
        ),
      $endfor$
    ),
  $endif$

  $if(lang)$
    lang: "$lang$",
  $endif$

  $if(region)$
    region: "$region$",
  $endif$

  $if(logo-left)$
    logo-left: $logo-left$,
  $endif$

  $if(logo-right)$
    logo-right: $logo-right$,
  $endif$

  $if(logo-left-height)$
    logo-left-height: $logo-left-height$,
  $endif$

  $if(logo-right-height)$
    logo-right-height: $logo-right-height$,
  $endif$

  $if(bg-image)$
    bg-image: $bg-image$,
  $endif$

  $if(profile-height)$
    profile-height: $profile-height$,
  $endif$

  $if(gap-above)$
    gap-above: $gap-above$,
  $endif$

  $if(gap-below)$
    gap-below: $gap-below$,
  $endif$

  $if(font)$
    font: $font$,
  $endif$

  $if(font-size)$
    font-size: $font-size$,
  $endif$

  $if(tracking)$
    tracking: $tracking$,
  $endif$

  $if(text-color)$
    text-color: $text-color$,
  $endif$

  $if(trim-color)$
    trim-color: $trim-color$,
  $endif$
)

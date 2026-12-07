#import "@preview/slydst:0.1.4" as slydst
#import "@preview/diagraph:0.3.5" as diagraph
#import "@preview/lovelace:0.3.0" as lovelace

#let raw-render = diagraph.raw-render
#let pseudocode-list = lovelace.pseudocode-list

#let course-slides(lang: "en", title: "", body) = {
  set text(lang: lang)
  show: slydst.slides.with(
    title: title,
    subtitle: none,
    date: none,
    authors: ("Jose Storopoli, PhD",),
    layout: "medium",
    ratio: 4 / 3,
    title-color: orange,
  )
  set text(size: 16pt)
  show link: set text(blue)
  body
}

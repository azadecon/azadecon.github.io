// The list of cool things on the home page, newest first.
// To add one, copy a block to the top of the list and change it:
//   kind: "found" (something you came across) or "made" (something you built)
//   tag:  "essays", "tools", "code" or "ideas" (or any new word)
//   link: the address, or "" if there is none
//   note: your one line on why it's cool
window.THINGS = [
  {
    kind: "made", tag: "tools",
    title: "Background remover",
    link: "remove-bg/index.html",
    note: "Drop in a photo and the background disappears, all inside your browser with nothing uploaded."
  },
  {
    kind: "made", tag: "essays",
    title: "My reading library",
    link: "library/library.html",
    note: "157 Aeon and Marginalian essays in one searchable shelf, with a dice button for a random one by tag."
  },
  {
    kind: "found", tag: "ideas",
    title: "My poetry's inspiration",
    link: "https://poetrymehfil.wordpress.com/2012/12/05/my-poetrys-inspiration/",
    note: "cool"
  },
  {
    kind: "made", tag: "code",
    title: "R in the browser, on real data",
    link: "https://azadecon.github.io/demo-webR.html",
    note: "A webR demo that loads a property tax CSV and runs R on it, nothing to install."
  },
  {
    kind: "made", tag: "code",
    title: "44 million rows, scraped",
    link: "",
    note: "I scraped 44 million observations using arrow, future and plain old httr."
  },
  {
    kind: "found", tag: "tools",
    title: "webR",
    link: "https://docs.r-wasm.org/webr/latest/",
    note: "Magic that runs R in your browser. Nice documentation, too."
  },
  {
    kind: "found", tag: "tools",
    title: "DJ Navarro on webR",
    link: "https://blog.djnavarro.net/posts/2023-04-09_webr/",
    note: "A webR demo by the ever amazing DJ Navarro."
  },
  {
    kind: "found", tag: "tools",
    title: "fst",
    link: "https://www.fstpackage.org/",
    note: "A cool package for working with big(ish) data sets."
  },
  {
    kind: "found", tag: "tools",
    title: "arrow",
    link: "https://r4ds.hadley.nz/arrow.html",
    note: "Another cool one for big(ish) data: read files far bigger than memory."
  }
];

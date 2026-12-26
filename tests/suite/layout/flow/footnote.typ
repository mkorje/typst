// Test footnotes.

--- footnote-basic paged html ---
#footnote[Hi]

--- footnote-space-collapsing paged html ---
// Test space collapsing before footnote.
A#footnote[A] \
A #footnote[A]

--- footnote-nested paged html ---
First \
Second #footnote[A, #footnote[B, #footnote[C]]]
Third #footnote[D, #footnote[E]] \
Fourth #footnote[F]

--- footnote-nested-break-across-pages paged ---
#set page(height: 80pt)
A #footnote([I: ] + lines(6) + footnote[II])
B #footnote[III]

--- footnote-entry paged ---
// Test customization.
#show footnote: set text(red)
#show footnote.entry: set text(8pt, style: "italic")
#set footnote.entry(
  indent: 0pt,
  gap: 0.6em,
  clearance: 0.3em,
  separator: repeat[.],
)

Beautiful footnotes. #footnote[Wonderful, aren't they?]

--- footnote-entry-html html ---
#show footnote.entry: it => {
  if it.note.body == [A] {
    [The A is replaced!]
  } else if it.note.body == [B] {
    none
  } else {
    show "C": emph
    it
  }
}

A #footnote[A]
B #footnote[B]
C #footnote[C]

--- footnote-container-set-rule-html html ---
// Set rule applies to everything.
//
// This is similar to page-marginal-style-text-set.
#set smartquote(quotes: ("[", "]"))
An "A" #footnote[A "B"]

--- footnote-container-show-set-rule-html html ---
// Set rule does not apply to footnote even though the par
// covers the whole document.
//
// This is similar to page-marginal-style-show-rule-with-set-page.
#show par: set smartquote(quotes: ("[", "]"))
An "A" #footnote[A "B"]

--- footnote-break-across-pages paged ---
#set page(height: 200pt)

#lines(2)
#footnote[ // 1
  I
  #footnote[II ...] // 2
]
#lines(6)
#footnote[III: #lines(8, "1")] // 3
#lines(6)
#footnote[IV: #lines(15, "1")] // 4
#lines(6)
#footnote[V] // 5

--- footnote-break-across-pages-block paged ---
#set page(height: 100pt)
#block[
  #lines(3) #footnote(lines(6, "1"))
  #footnote[Y]
  #footnote[Z]
]

--- footnote-break-across-pages-float paged ---
#set page(height: 180pt)

#lines(5)

#place(
  bottom,
  float: true,
  rect(height: 50pt, width: 100%, {
    footnote(lines(6, "1"))
    footnote(lines(2, "I"))
  })
)

#lines(5)

--- footnote-break-across-pages-nested paged ---
#set page(height: 120pt)
#block[
  #lines(4)
  #footnote[
    #lines(6, "1")
    #footnote(lines(3, "I"))
  ]
]

--- footnote-in-columns paged ---
#set page(height: 120pt, columns: 2)

#place(
  top + center,
  float: true,
  scope: "parent",
  clearance: 12pt,
  strong[Title],
)

#lines(3)
#footnote(lines(4, "1"))

#lines(2)
#footnote(lines(2, "1"))

--- footnote-in-list paged ---
#set page(height: 120pt)

- A #footnote[a]
- B #footnote[b]
- C #footnote[c]
- D #footnote[d]
- E #footnote[e]
- F #footnote[f]
- G #footnote[g]

--- footnote-block-at-end paged ---
#set page(height: 50pt)
A
#block(footnote[hello])

--- footnote-block-fr paged ---
#set page(height: 110pt)
A
#block(width: 100%, height: 1fr, fill: aqua)[
  B #footnote[I] #footnote[II]
]
C

--- footnote-float-priority paged ---
#set page(height: 100pt)

#lines(3)

#place(
  top,
  float: true,
  rect(height: 40pt)
)

#block[
  V
  #footnote[1]
  #footnote[2]
  #footnote[3]
  #footnote[4]
]

#lines(5)

--- footnote-in-caption paged ---
// Test footnote in caption.
Read the docs #footnote[https://typst.app/docs]!
#figure(
  image("/assets/images/graph.png", width: 70%),
  caption: [
    A graph #footnote[A _graph_ is a structure with nodes and edges.]
  ]
)
More #footnote[just for ...] footnotes #footnote[... testing. :)]

--- footnote-in-place paged ---
A
#place(top + right, footnote[A])
#figure(
  placement: bottom,
  caption: footnote[B],
  rect(),
)

--- footnote-duplicate paged ---
// Test duplicate footnotes.
#let lang = footnote[Languages.]
#let nums = footnote[Numbers.]

/ "Hello": A word #lang
/ "123": A number #nums

- "Hello" #lang
- "123" #nums

+ "Hello" #lang
+ "123" #nums

#table(
  columns: 2,
  [Hello], [A word #lang],
  [123], [A number #nums],
)

--- footnote-invariant paged ---
// Ensure that a footnote and the first line of its entry
// always end up on the same page.
#set page(height: 120pt)

#lines(5)

A #footnote(lines(6, "1"))

--- footnote-ref paged ---
// Test references to footnotes.
A footnote #footnote[Hi]<fn> \
A reference to it @fn

--- footnote-self-ref paged ---
// Error: 2-16 footnote cannot reference itself
#footnote(<fn>) <fn>

--- footnote-ref-multiple paged html ---
// Multiple footnotes are refs
First #footnote[A]<fn1> \
Second #footnote[B]<fn2> \
First ref @fn1 \
Third #footnote[C] \
Fourth #footnote[D]<fn4> \
Fourth ref @fn4 \
Second ref @fn2 \
Second ref again @fn2

--- footnote-ref-forward paged ---
// Forward reference
Usage @fn \
Definition #footnote[Hi]<fn>

--- footnote-ref-in-footnote paged ---
// Footnote ref in footnote
#footnote[Reference to next @fn]
#footnote[Reference to myself @fn]<fn>
#footnote[Reference to previous @fn]

--- footnote-styling paged ---
// Styling
#show footnote: text.with(fill: red)
Real #footnote[...]<fn> \
Ref @fn

--- footnote-ref-call paged ---
// Footnote call with label
#footnote(<fn>)
#footnote[Hi]<fn>
#ref(<fn>)
#footnote(<fn>)

--- footnote-in-table paged ---
// Test footnotes in tables. When the table spans multiple pages, the footnotes
// will all be after the table, but it shouldn't create any empty pages.
#set page(height: 100pt)

= Tables
#table(
  columns: 2,
  [Hello footnote #footnote[This is a footnote.]],
  [This is more text],
  [This cell
   #footnote[This footnote is not on the same page]
   breaks over multiple pages.],
  image("/assets/images/tiger.jpg"),
)

#table(
  columns: 3,
  ..range(1, 10)
    .map(numbering.with("a"))
    .map(v => upper(v) + footnote(v))
)

--- footnote-multiple-in-one-line paged ---
#set page(height: 100pt)
#v(50pt)
A #footnote[a]
B #footnote[b]

--- issue-1433-footnote-in-list paged ---
// Test that footnotes in lists do not produce extraneous page breaks. The list
// breaks before the item whose entry doesn't fit, so that the item moves on
// with its entry.
#set page(height: 100pt)
#block(height: 50pt, width: 100%, fill: aqua)

- #footnote[1]
- #footnote[2]

--- issue-footnotes-skip-first-page paged ---
// In this issue, we would get an empty page at the beginning because footnote
// layout didn't properly check for in_last.
#set page(height: 50pt)
#footnote[A]
#footnote[B]

--- issue-4454-footnote-ref-numbering paged ---
// Test that footnote references are numbered correctly.
A #footnote(numbering: "*")[B]<fn>, C @fn, D @fn, E @fn.

--- issue-5354-footnote-empty-frame-infinite-loop paged ---
// Test whether an empty footnote would cause infinite loop
#show footnote.entry: it => {}
#lorem(3) #footnote[A footnote]

--- issue-5256-multiple-footnotes-in-footnote paged ---
// Test whether all footnotes inside another footnote are listed.
#footnote[#footnote[A]#footnote[B]#footnote[C]]

--- issue-5435-footnote-migration-in-floats paged ---
// Test that a footnote should not prompt migration when in a float that was
// queued to the next page (due to the float being too large), even if the
// footnote does not fit, breaking the footnote invariant.
#set page(height: 50pt)

#place(
  top,
  float: true,
  {
    v(100pt)
    footnote[a]
  }
)
#place(
  top,
  float: true,
  footnote[b]
)

--- issue-5496-footnote-never-fits paged ---
// Test whether a footnote which is always too large would cause an infinite
// loop.
#set page(width: 20pt, height: 20pt)
#set footnote.entry(indent: 0pt)

#footnote(text(size: 15pt)[a] * 100)

--- issue-5496-footnote-in-float-never-fits paged ---
// Test whether an overlarge footnote in a float also does not cause an
// infinite loop.
#set page(width: 20pt, height: 20pt)

#place(
  top,
  float: true,
  footnote(text(size: 15pt)[a] * 100)
)

--- issue-5496-footnote-never-fits-multiple paged ---
// Test whether multiple overlarge footnotes are properly split up across
// pages.
#set page(width: 20pt, height: 20pt)
#set footnote.entry(indent: 0pt)

A

#footnote(text(size: 15pt)[a] * 100)
#footnote(text(size: 15pt)[b] * 100)
#footnote[Fit]

B

C

--- issue-5496-footnote-separator-never-fits paged ---
// Test whether an overlarge footnote separator does not cause an infinite
// loop and compiles.
#set page(height: 2em)
#set footnote.entry(separator: v(5em))

#footnote[]

--- footnote-entry-continued-below-separator paged ---
// A footnote entry that continues on the next page is laid out into the space
// below the separator there, so that the separator stays in the page's body
// instead of moving into the top margin.
#set page(height: 100pt, background: place(top, dy: 10pt, line(length: 100%, stroke: 0.5pt + red)))
#set footnote.entry(clearance: 6pt, gap: 2pt)
#set text(size: 8pt)
A#footnote[#for i in range(1, 30) [Line #i.\ ]]

--- issue-5314-footnote-orphan-prevention paged ---
// The footnote's entry takes the space that orphan prevention needs, so its
// line moves to the next page. The entry must move with it.
#set page(width: 10cm, height: 5.3cm, margin: 0.8cm)
#set text(11pt)

Foots

Foots

Foots

Foot #footnote[foot] \ foot

--- issue-5314-footnote-sticky-headings paged ---
// Sticky headings with footnotes move to the next page with what follows
// them. Their entries must move, too.
#set page(width: 10cm, height: 6.3cm, margin: 0.8cm)

#box(height: 0cm)[a]

= a #footnote[abc]

= b #footnote[dominoes]

Foot #footnote[foot] \ foot

--- issue-5314-footnote-sticky-block paged ---
// The headings, their entries and the block don't fit on one page together.
// The headings stay with the block, and their entries come after them.
#set page(width: 10cm, height: 6.3cm, margin: 0.8cm)

#box(height: 0cm)[a]

= a #footnote[abc]

= b #footnote[dominoes]

#block(breakable: false, width: 100%, height: 3cm, fill: aqua)

--- issue-5314-footnote-table-cell paged ---
// The footnote is in the first row of a table that moves to the next page.
#set page(height: 200pt, width: 150pt)
#lorem(24)
#table(columns: 1, [Line one#footnote[Note.] \ b \ c \ d \ e], [x])

--- issue-5314-footnote-long-entry paged ---
// A long entry starts on the page of its reference, below the lines that
// orphan prevention keeps together with it.
#set page(width: 120pt, height: 120pt, margin: 8pt)
#set text(size: 8pt)
#lorem(5)
#footnote(lorem(60))
#lorem(30)

--- footnote-break-block-before-reference paged ---
// The reference is in the part of a breakable block on the second page, but
// its entry doesn't fit below it. The block breaks before the reference's line
// instead of deferring the entry.
#set page(width: 120pt, height: 100pt, margin: 10pt)
#set footnote.entry(clearance: 4pt, gap: 2pt)
#block(breakable: true, stroke: red, width: 100%)[
  #for i in range(11) [Line #i \ ]
  Note #footnote[The entry.] \
  After \
  End
]

--- footnote-break-block-keeps-earlier-references paged ---
// The second entry doesn't fit below its reference. Breaking the block before
// the reference's line would leave an orphan, so that the line with the first
// reference would move on, too, away from its entry. So the block doesn't
// break early, and the second entry comes after its reference.
#set page(width: 120pt, height: 100pt, margin: 10pt)
#set footnote.entry(clearance: 4pt, gap: 2pt)
#block(breakable: true, stroke: red, width: 100%)[
  #for i in range(8) [Line #i \ ]

  A #footnote[a] \
  B #footnote[b \ b \ b] \
  C \
  D
]

--- footnote-entry-outside-show-everything paged ---
// Footnote entries are laid out with the styles of the page, which don't
// include those of a show rule for the whole document.
#set page(height: 80pt)
#show: align.with(center)
Hello#footnote[World]

--- footnote-custom-head-html html ---
#html.html({
  html.head()
  html.body[
    // Error: 12-32 footnotes are not currently supported in combination with a custom `<html>` or `<body>` element
    // Hint: 12-32 you can still use footnotes with a custom footnote show rule
    Hello #footnote[Footnote 1]
  ]
})

--- footnote-custom-head-html-show-none html ---
#show footnote: none
#html.html({
  html.head()
  html.body[
    Hello #footnote[Footnote 1]
  ]
})

--- footnote-bundle bundle ---
// These two documents have a shared footnote counter.
#document("a.html", footnote[A])
#document("b.pdf", footnote[B])

// From now on, each document has its own.
#show document: it => counter(footnote).update(()) + it
#document("standalone/c.html")[#footnote[C1], #footnote[C2]]
#document("standalone/d.html")[#footnote[D1], #footnote[D2]]
#document("standalone/e.pdf" )[#footnote[E1], #footnote[E2]]

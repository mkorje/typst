--- flow-fr paged ---
#set page(height: 2cm)
#set text(white)
#rect(fill: forest)[
          #v(1fr)
  #h(1fr) Hi you!
]

--- issue-flow-overlarge-frames paged ---
// In this bug, the first line of the second paragraph was on its page alone an
// the rest moved down. The reason was that the second block resulted in
// overlarge frames because the region wasn't finished properly.
#set page(height: 70pt)
#block(lines(3))
#block(lines(5))

--- issue-flow-trailing-leading paged ---
// In this bug, the first part of the paragraph moved down to the second page
// because trailing leading wasn't trimmed, resulting in an overlarge frame.
#set page(height: 60pt)
#v(19pt)
#block[
  But, soft! what light through yonder window breaks?
  It is the east, and Juliet is the sun.
]

--- issue-flow-weak-spacing paged ---
// In this bug, there was a bit of space below the heading because weak spacing
// directly before a layout-induced column or page break wasn't trimmed.
#set page(height: 60pt)
#rect(inset: 0pt, columns(2)[
  Text
  #v(12pt)
  Hi
  #v(10pt, weak: true)
  At column break.
])

--- issue-flow-frame-placement paged ---
// In this bug, a frame intended for the second region ended up in the first.
#set page(height: 105pt)
#block(lorem(20))

--- issue-flow-layout-index-out-of-bounds paged ---
// This bug caused an index-out-of-bounds panic when layouting paragraphs needed
// multiple reorderings.
#set page(height: 200pt)
#lines(10)

#figure(placement: auto, block(height: 100%))

#lines(3)

#lines(3)

--- issue-3641-float-loop paged ---
// Flow layout should terminate!
#set page(height: 40pt)

= Heading
#lines(2)

--- issue-3355-metadata-weak-spacing paged ---
#set page(height: 50pt)
#block(width: 100%, height: 30pt, fill: aqua)
#metadata(none)
#v(10pt, weak: true)
Hi

--- issue-3866-block-migration paged ---
#set page(height: 120pt)
#set text(costs: (widow: 0%, orphan: 0%))
#v(50pt)
#columns(2)[
  #lines(6)
  #block(rect(width: 80%, height: 80pt), breakable: false)
  #lines(6)
]

--- issue-5024-spill-backlog paged ---
#set page(columns: 2, height: 50pt)
#columns(2)[Hello]

--- flow-spill-restart-widow paged ---
// A float queued to the next page shrinks it. The block breaks assuming the
// full next page, moving the widow pair "CCC" and "DDD" along. Since the pair
// doesn't fit below the float, it must move on once more without losing "CCC",
// and without leaving an empty part of the block behind.
#set page(width: 200pt, height: 200pt, margin: 10pt)
#set text(size: 10pt)
#for i in range(10) [Filler #i.\ ]
#place(auto, float: true, rect(width: 100%, height: 150pt, fill: aqua))
#block(breakable: true, stroke: red)[AAA.\ BBB.\ CCC.\ DDD.]

--- flow-spill-restart-table paged ---
// The same inside of a table cell. A table always draws its cells, so here, an
// empty part is left behind.
#set page(width: 200pt, height: 200pt, margin: 10pt)
#set text(size: 10pt)
#for i in range(10) [Filler #i.\ ]
#place(auto, float: true, rect(width: 100%, height: 150pt, fill: aqua))
#table(columns: 1, inset: 0pt, stroke: red)[AAA.\ BBB.\ CCC.\ DDD.]

--- flow-spill-skip-full-region paged ---
// The block's remains have no height. When the page they spill into is taken
// up by a float, they must not be dropped, but move to the page after.
#set page(width: 120pt, height: 100pt, margin: 10pt)
Hello
#place(auto, float: true, rect(width: 100%, height: 100%, fill: aqua))
#block(breakable: true, stroke: blue, width: 100%)[
  #rect(width: 100%, height: 50pt)
  #line(length: 100%, stroke: red + 2pt)
]
After

--- flow-spill-block-width-consistent paged ---
// The block's first region checks that its frames have the same width with
// predictions of the upcoming regions. The float on the third page leaves no
// room for the widow pair, so the block's frame there is empty. It must still
// be as wide as the others.
#set page(width: 200pt, height: 100pt, margin: 10pt)
#set par(spacing: 4pt, leading: 4pt)
Hello
#v(36pt)
#place(auto, float: true, rect(width: 100%, height: 40pt, fill: aqua))
#place(auto, float: true, rect(width: 100%, height: 40pt, fill: teal))
#block(breakable: true, stroke: blue)[
  #for i in range(4) [#box(width: 150pt, height: 10pt, fill: gray)\ ]
  #box(width: 20pt, height: 10pt, fill: red)
]

#show figure: set block(breakable: false)
#figure( // start preamble figure
  
  kind: table, // end preamble figure

block[ // start block

  #let style-dict = (
    // tinytable style-dict after
    "0_1": 0, "1_1": 0, "2_1": 0, "3_1": 0, "4_1": 0, "5_1": 0, "6_1": 0, "7_1": 0, "8_1": 0, "9_1": 0, "10_1": 0, "11_1": 0, "12_1": 0, "13_1": 0, "14_1": 0, "15_1": 0, "16_1": 0, "17_1": 0, "18_1": 0, "19_1": 0, "20_1": 0, "21_1": 0, "22_1": 0, "23_1": 0, "24_1": 0, "0_0": 1, "1_0": 1, "2_0": 1, "3_0": 1, "4_0": 1, "5_0": 1, "6_0": 1, "7_0": 1, "8_0": 1, "9_0": 1, "10_0": 1, "11_0": 1, "12_0": 1, "13_0": 1, "14_0": 1, "15_0": 1, "16_0": 1, "17_0": 1, "18_0": 1, "19_0": 1, "20_0": 1, "21_0": 1, "22_0": 1, "23_0": 1, "24_0": 1
  )

  #let style-array = ( 
    // tinytable cell style after
    (align: center,),
    (align: left,),
  )

  // Helper function to get cell style
  #let get-style(x, y) = {
    let key = str(y) + "_" + str(x)
    if key in style-dict { style-array.at(style-dict.at(key)) } else { none }
  }

  #show table.cell: it => {
    if style-array.len() == 0 { return it }
    
    let style = get-style(it.x, it.y)
    if style == none { return it }
    
    let tmp = it
    if ("fontsize" in style) { tmp = text(size: style.fontsize, tmp) }
    if ("color" in style) { tmp = text(fill: style.color, tmp) }
    if ("indent" in style) { tmp = pad(left: style.indent, tmp) }
    if ("underline" in style) { tmp = underline(tmp) }
    if ("italic" in style) { tmp = emph(tmp) }
    if ("bold" in style) { tmp = strong(tmp) }
    if ("mono" in style) { tmp = math.mono(tmp) }
    if ("strikeout" in style) { tmp = strike(tmp) }
    if ("smallcaps" in style) { tmp = smallcaps(tmp) }
    tmp
  }

  // tinytable align-figure before
  #let tinytable-coldata = (
    ([ ], [Feb.], [], [Mar.], [], [Apr.], [], [May], [], [Jun.], [], [Jul.], [], [Aug.], [], [Sep.], [], [Oct.], [], [Nov.], [], [Dec.], [], [Num.Obs.], [R2]),
    ([(1)], [0.00068], [(0.00056)], [0.00176\*\*], [(0.00054)], [0.00206\*\*\*], [(0.00055)], [7.4e\-05], [(5.5e\-04)], [0.00031], [(0.00054)], [0.00077], [(0.00055)], [0.00009], [(0.00054)], [0.00017], [(0.00055)], [0.00117\*], [(0.00054)], [0.00030], [(0.00056)], [0.00131\*], [(0.00055)], [38594], [0.003]),
  )

  #context layout(size => {
    let tinytable-naturals = tinytable-coldata.map(col => measure(grid(columns: 1, inset: 5pt, ..col)).width)
    let tinytable-total = calc.min(tinytable-naturals.sum(), size.width)
    block(width: tinytable-total)[

  #table( // tinytable table start
    columns: tinytable-naturals.map(w => w.pt() * 1fr),
    stroke: none,
    rows: auto,
    align: (x, y) => {
      let style = get-style(x, y)
      if style != none and "align" in style { style.align } else { left }
    },
    fill: (x, y) => {
      let style = get-style(x, y)
      if style != none and "background" in style { style.background }
    },
 table.hline(y: 1, start: 0, end: 2, stroke: 0.05em),
 table.hline(y: 23, start: 0, end: 2, stroke: 0.05em),
 table.hline(y: 25, start: 0, end: 2, stroke: 0.08em),
 table.hline(y: 0, start: 0, end: 2, stroke: 0.08em),
    // tinytable lines before

    // tinytable header start
    table.header(
      repeat: true,
[ ], [(1)],
    ),
    // tinytable header end

    // tinytable cell content after
[Feb.], [0.00068],
[], [(0.00056)],
[Mar.], [0.00176\*\*],
[], [(0.00054)],
[Apr.], [0.00206\*\*\*],
[], [(0.00055)],
[May], [7.4e\-05],
[], [(5.5e\-04)],
[Jun.], [0.00031],
[], [(0.00054)],
[Jul.], [0.00077],
[], [(0.00055)],
[Aug.], [0.00009],
[], [(0.00054)],
[Sep.], [0.00017],
[], [(0.00055)],
[Oct.], [0.00117\*],
[], [(0.00054)],
[Nov.], [0.00030],
[], [(0.00056)],
[Dec.], [0.00131\*],
[], [(0.00055)],
[Num.Obs.], [38594],
[R2], [0.003],

    // tinytable footer after

    table.footer(
      repeat: false,
      // tinytable notes after
    table.cell(align: left, colspan: 2, text([\+ p \< 0.1, \* p \< 0.05, \*\* p \< 0.01, \*\*\* p \< 0.001])),
    ),
    

  ) // end table

  ]
  })

  // tinytable align-figure after

] // end block
) // end figure

// Advent of Code 2026 – Überblick über die Aufgaben (Tag 1–12)
// Kompilieren: typst compile overview.typ

// ---------------------------------------------------------------------------
// Farben
// ---------------------------------------------------------------------------
#let pine     = rgb("#0c3b2a")
#let pine-hi  = rgb("#155a40")
#let berry    = rgb("#c8102e")
#let gold     = rgb("#f2c14e")
#let snow     = rgb("#f8f6f0")
#let ice      = rgb("#cfe8f3")
#let bulbs    = (rgb("#ff4d4d"), gold, rgb("#4dd97a"), rgb("#4da6ff"), rgb("#ff8c1a"), rgb("#c77dff"))

#let W = 28cm
#let H = 15.75cm

// ---------------------------------------------------------------------------
// Deterministischer Zufall (LCG) für Schneeflocken
// ---------------------------------------------------------------------------
#let lcg(seed, n) = {
  let xs = ()
  let s = seed
  for _ in range(n) {
    s = calc.rem(s * 1103515245 + 12345, 2147483648)
    xs.push(s / 2147483648)
  }
  xs
}

#let snowflakes(seed) = {
  let r = lcg(seed, 3 * 34)
  for i in range(34) {
    let (x, y, s) = (r.at(3 * i), r.at(3 * i + 1), r.at(3 * i + 2))
    let size = 7pt + s * 14pt
    place(dx: x * W, dy: 1.4cm + y * (H - 3cm),
      text(font: "DejaVu Sans", size: size, fill: snow.transparentize(72% + s * 18%))[❄])
  }
}

// ---------------------------------------------------------------------------
// Verzierungen
// ---------------------------------------------------------------------------
#let candy-cane = box(width: W, height: 7pt, clip: true, {
  place(rect(width: 100%, height: 100%, fill: snow, stroke: none))
  for i in range(-1, int(W / 14pt) + 2) {
    place(dx: i * 14pt, polygon(fill: berry, stroke: none,
      (0pt, 7pt), (7pt, 7pt), (11pt, 0pt), (4pt, 0pt)))
  }
})

// Lichterkette am oberen Rand
#let garland(n: 14, sag: 0.55cm, top: 7pt) = {
  let sw = W / n
  for i in range(n) {
    let x0 = i * sw
    place(dx: x0, dy: top, curve(
      stroke: 1.2pt + rgb("#2b2b2b"),
      curve.move((0pt, 0pt)),
      curve.quad((sw / 2, 2 * sag), (sw, 0pt)),
    ))
    let c = bulbs.at(calc.rem(i, bulbs.len()))
    let bx = x0 + sw / 2
    let by = top + sag
    // Glühen
    place(dx: bx - 0.42cm, dy: by - 0.15cm,
      circle(radius: 0.42cm, fill: gradient.radial(c.transparentize(55%), c.transparentize(100%))))
    // Fassung + Birne
    place(dx: bx - 2.5pt, dy: by - 2pt, rect(width: 5pt, height: 5pt, fill: rgb("#555"), radius: 1pt))
    place(dx: bx - 4.5pt, dy: by + 2.5pt,
      ellipse(width: 9pt, height: 13pt, fill: gradient.radial(c.lighten(60%), c, center: (35%, 30%))))
  }
}

// Schneehügel am unteren Rand
#let snow-ground = place(bottom + left, curve(
  fill: snow, stroke: none,
  curve.move((0pt, H)),
  curve.line((0pt, H - 0.8cm)),
  curve.cubic((4cm, H - 1.4cm), (7cm, H - 0.3cm), (11cm, H - 0.75cm)),
  curve.cubic((15cm, H - 1.2cm), (18cm, H - 0.35cm), (22cm, H - 0.9cm)),
  curve.cubic((24.5cm, H - 1.2cm), (26.5cm, H - 0.8cm), (W, H - 0.95cm)),
  curve.line((W, H)),
  curve.close(),
))

// kleiner Tannenbaum
#let star-shape(r, fill: gold) = {
  let pts = range(10).map(i => {
    let a = -90deg + i * 36deg
    let q = if calc.even(i) { r } else { 0.42 * r }
    (r + q * calc.cos(a), r + q * calc.sin(a))
  })
  polygon(fill: fill, stroke: none, ..pts)
}

#let tree(scale: 1) = {
  let s = scale * 1cm
  box(width: 3 * s, height: 4 * s, {
    for (i, (w, y)) in ((2.6, 2.3), (2.0, 1.45), (1.3, 0.65)).enumerate() {
      place(dx: (3 - w) / 2 * s, dy: y * s, polygon(
        fill: gradient.linear(pine-hi.lighten(15%), pine-hi.darken(25%), angle: 90deg),
        stroke: none,
        (w / 2 * s, -0.25 * s), (w * s, 1.2 * s), (0pt, 1.2 * s)))
    }
    place(dx: 1.3 * s, dy: 3.5 * s, rect(width: 0.4 * s, height: 0.5 * s, fill: rgb("#6b3e1f")))
    // Spitze des obersten Dreiecks liegt bei (1.5s, 0.4s)
    place(dx: 1.5 * s - 0.34 * s, dy: 0.4 * s - 0.36 * s, star-shape(0.34 * s))
    for (x, y, c) in ((1.1, 1.5, berry), (1.9, 2.2, gold), (0.8, 3.0, rgb("#4da6ff")),
                      (2.2, 3.2, berry), (1.5, 2.7, rgb("#c77dff")), (1.6, 1.0, rgb("#ff8c1a"))) {
      place(dx: x * s, dy: y * s, circle(radius: 0.11 * s, fill: c))
    }
  })
}

// Christbaumkugel mit Tagesnummer
#let ornament(n, size: 1.05cm) = box(width: size, height: size * 1.15, {
  place(dx: size / 2 - 0.12cm, dy: 0pt, rect(width: 0.24cm, height: 0.2cm, fill: gold, radius: 1pt))
  place(dy: size * 0.15, circle(radius: size / 2,
    fill: gradient.radial(berry.lighten(45%), berry, berry.darken(35%), center: (35%, 30%)),
    align(center + horizon, text(fill: snow, weight: "bold", size: 0.5 * size / 1cm * 28pt)[#n])))
})

// ---------------------------------------------------------------------------
// Seite & Text
// ---------------------------------------------------------------------------
#set document(title: "Advent of Code 2026 – Überblick")
#set text(font: "Fira Sans", size: 18pt, fill: snow, lang: "de")
#set par(justify: false, leading: 0.6em)
#set list(marker: text(fill: gold)[✦], spacing: 0.7em)
#show raw: set text(font: "FiraMono Nerd Font", size: 0.9em)
#show raw.where(block: false): it => box(
  fill: snow.transparentize(85%), inset: (x: 3pt), outset: (y: 3pt), radius: 3pt, it)
#show strong: set text(fill: gold)
#show emph: set text(fill: ice)

#set page(
  width: W, height: H,
  margin: (top: 1.75cm, bottom: 1.35cm, x: 1.6cm),
  fill: gradient.linear(pine.darken(30%), pine, pine-hi, angle: 90deg),
  background: context {
    snowflakes(17 + 31 * here().page())
    place(top, candy-cane)
    garland()
    snow-ground
  },
  foreground: context place(bottom, dx: 0pt, dy: -0.25cm, block(width: 100%, inset: (x: 0.9cm),
    text(size: 10pt, fill: pine.darken(20%), weight: "bold")[
      Advent of Code 2026 #h(1fr) #counter(page).display() / #counter(page).final().first()
    ])),
)

// ---------------------------------------------------------------------------
// Bausteine
// ---------------------------------------------------------------------------
#let card(title, body) = block(
  breakable: false, width: 100%, inset: 9pt, radius: 9pt,
  fill: snow.transparentize(90%), stroke: 1pt + gold.transparentize(55%),
  {
    text(fill: gold, weight: "bold", size: 0.9em)[#title]
    v(-0.35em)
    body
  })

#let day-slide(n, title, intro, part1, part2, illus: none, ratio: (1.5fr, 1fr)) = {
  pagebreak(weak: true)
  grid(columns: (auto, 1fr), column-gutter: 0.5cm, align: horizon,
    ornament(n),
    [
      #text(size: 11pt, fill: ice, tracking: 2pt)[TAG #n] \
      #text(size: 23pt, weight: "bold")[#title]
    ])
  v(0.1cm)
  set text(size: 14.5pt)
  let left = {
    intro
    v(0.05cm)
    card([Teil 1], part1)
    card([Teil 2], part2)
  }
  if illus == none { left } else {
    grid(columns: ratio, column-gutter: 0.7cm, left, align(center + horizon, illus))
  }
}

// ===========================================================================
// Titel
// ===========================================================================
#{
  place(right + bottom, dx: 0.6cm, dy: 0.2cm, tree(scale: 2.4))
  place(right + bottom, dx: -4.6cm, dy: 0.1cm, tree(scale: 1.3))
  v(1.9cm)
  text(size: 20pt, fill: gold, weight: "bold", tracking: 6pt)[2026]
  v(-0.1cm)
  text(size: 50pt, weight: "black")[Advent of Code]
  v(-0.5cm)
  text(size: 26pt, fill: ice)[Die Aufgaben im Überblick]
  v(0.4cm)
  text(size: 16pt)[12 Tage mit der Weihnachtsbahn · in Haskell]
}

// ===========================================================================
// Adventskalender
// ===========================================================================
#pagebreak()
#text(size: 26pt, weight: "bold")[Der Adventskalender]
#v(0.1cm)
#text(size: 14pt, fill: ice)[
  Seit Tagen fliegen keine Flugzeuge – den Elfen gehen die Bauteile aus.
  Mit einer alten Weihnachtsbahn geht es über das stillgelegte Schienennetz,
  und bis zum *12. Dezember* müssen wir mit allen Vorräten zurück sein.
]
#v(0.3cm)
#let door(n, title, done) = block(
  width: 100%, height: 2.25cm, radius: 8pt, inset: 8pt,
  fill: if done { snow.transparentize(88%) } else { pine.darken(35%).transparentize(30%) },
  stroke: if done { 1.2pt + gold.transparentize(30%) } else { (paint: snow.transparentize(70%), dash: "dashed") },
  {
    text(size: 22pt, weight: "bold", fill: if done { gold } else { snow.transparentize(60%) })[#n]
    h(1fr)
    if not done { text(fill: snow.transparentize(60%))[🔒] }
    v(-0.45em)
    text(size: 12pt, fill: if done { snow } else { snow.transparentize(60%) })[#title]
  })
#grid(columns: 6, gutter: 0.35cm,
  ..(
    ("Häufigkeiten", true), ("Farbroboter", true), ("Baumquadrate", true),
    ("Lückenhafte Muster", true), ("Mikrowelle", true), ("Verwürfeltes Gitter", true),
    ("Schatzkarte", true), ("Endloses Passwort", true), ("Rohrleitungen", true),
    ("?", false), ("?", false), ("?", false),
  ).enumerate().map(((i, (t, d))) => door(i + 1, t, d)))

// ===========================================================================
// Tag 1
// ===========================================================================
#day-slide(1, [Dusty Shed – Häufigkeiten],
  [
    In einem verstaubten Schuppen am Rand des Nordpols steht eine alte
    Weihnachtsbahn. Bevor sie abfahren kann, fehlen noch sechs Arten von
    Teilen – doch die Inventurliste ist verloren, und niemand weiß mehr,
    welche Container-ID wofür steht.
  ],
  [Eine Elfe erinnert sich: Apparate, Dingsbumse und Kontraptionen gab es
    früher _reichlich_. Gesucht: Produkt der *drei häufigsten* IDs.],
  [Großvater klagte, Schrauben & Co. seien _immer knapp_ gewesen.
    Gesucht: Produkt der *drei seltensten* IDs.],
  illus: {
    set text(size: 13pt)
    let data = ((57, 6), (43, 5), (76, 4), (78, 3), (45, 2), (55, 1))
    grid(columns: 3, column-gutter: 6pt, row-gutter: 5pt, align: (right, left, left),
      ..data.map(((id, k)) => (
        raw(str(id)),
        box(width: k * 0.62cm, height: 0.5cm, radius: 3pt,
          fill: if k >= 4 { gold } else if k <= 3 and k >= 1 and id in (78, 45, 55) { berry.lighten(10%) } else { ice }),
        text(fill: ice)[#k×],
      )).flatten())
    v(0.3cm)
    text(size: 12pt)[#text(fill: gold)[■] $57 dot 43 dot 76 = 186276$ \
      #text(fill: berry.lighten(10%))[■] $78 dot 45 dot 55 = 193050$]
  })

// ===========================================================================
// Tag 2
// ===========================================================================
#day-slide(2, [Der Farbroboter],
  [
    Beim Beladen hilft ein alter Lastenroboter. Um die Ladefläche stehen
    farbige Wegpunkte im Kreis –
    #text(fill: rgb("#ff4d4d"))[r] #text(fill: rgb("#ff8c1a"))[o] #text(fill: gold)[y]
    #text(fill: rgb("#4dd97a"))[g] #text(fill: rgb("#4da6ff"))[b] #text(fill: rgb("#c77dff"))[v] –
    und sein Programm ist eine Folge von Farben. Leider kennt er nur
    eine Richtung: vorwärts zum nächsten Wegpunkt der gesuchten Farbe.
  ],
  [Wie viele Schritte braucht er für sein Programm? \ #text(size: 13pt)[`rgb` ⇝ 1 + 3 + 1 = 5]],
  [Ein Elf „räumt auf“ und *sortiert* das Programm (r < v < b < g < y < o) –
    ausgerechnet gegen die Laufrichtung. \ #text(size: 13pt)[`rgb` ⇝ `rbg` ⇝ 1 + 4 + 5 = 10]],
  illus: {
    let cs = ("r", "o", "y", "g", "b", "v")
    let col = (rgb("#ff4d4d"), rgb("#ff8c1a"), gold, rgb("#4dd97a"), rgb("#4da6ff"), rgb("#c77dff"))
    let R = 3cm
    box(width: 2 * R + 1cm, height: 2 * R + 1cm, {
      place(dx: 0.5cm, dy: 0.5cm, circle(radius: R, stroke: (paint: snow.transparentize(60%), dash: "dashed", thickness: 1.5pt)))
      for i in range(6) {
        let a = -90deg + i * 60deg
        let (x, y) = (R + 0.5cm + R * calc.cos(a), R + 0.5cm + R * calc.sin(a))
        place(dx: x - 0.45cm, dy: y - 0.45cm, circle(radius: 0.45cm, fill: col.at(i),
          align(center + horizon, text(fill: pine.darken(40%), weight: "bold")[#cs.at(i)])))
      }
      place(dx: R + 0.5cm - 0.6cm, dy: R + 0.5cm - 0.7cm, text(size: 32pt)[🤖])
      place(dx: R + 0.5cm + 0.9cm, dy: 0.1cm, text(size: 20pt, fill: gold)[↻])
    })
  })

// ===========================================================================
// Tag 3
// ===========================================================================
#day-slide(3, [Baumquadrate],
  [Die Bahn rollt durch einen verschneiten Wald (`#` Baum, `.` Lichtung).
    Die Elfen wollen Lichterketten aufhängen – natürlich als perfekte
    Quadrate, mit einem Baum an jeder Ecke.],
  [Wie viele *achsenparallele* Quadrate lassen sich spannen?],
  [Ein Elf merkt: Quadrate dürfen auch *schräg* im Wald stehen. Wie viele
    sind es jetzt?],
  illus: {
    let n = 8
    let s = 0.75cm
    let trees = ((1, 1), (1, 4), (4, 1), (4, 4), (2, 6), (5, 7), (6, 3), (3, 2), (0, 6), (7, 0), (6, 6))
    let axis = ((1, 1), (1, 4), (4, 4), (4, 1))
    let rot = ((3, 2), (2, 6), (6, 7), (7, 3))
    let trees = trees + ((6, 7), (7, 3))
    box(width: n * s, height: n * s, {
      for i in range(n) { for j in range(n) {
        place(dx: i * s, dy: j * s, rect(width: s, height: s, stroke: 0.4pt + snow.transparentize(80%)))
      } }
      let c(p) = (p.at(0) * s + s / 2, p.at(1) * s + s / 2)
      place(polygon(stroke: 2pt + gold, fill: gold.transparentize(85%), ..axis.map(c)))
      place(polygon(stroke: (paint: berry.lighten(20%), thickness: 2pt, dash: "dashed"),
        fill: berry.transparentize(85%), ..rot.map(c)))
      for p in trees {
        let (x, y) = c(p)
        place(dx: x - 0.28cm, dy: y - 0.36cm, text(size: 15pt)[🎄])
      }
    })
    v(0.2cm)
    text(size: 12pt)[#text(fill: gold)[━] Teil 1 #h(1em) #text(fill: berry.lighten(20%))[╍] Teil 2]
  })

// ===========================================================================
// Tag 4
// ===========================================================================
#day-slide(4, [Lückenhafte Muster],
  [
    An der nächsten Station sind die Farbcodes auf den Kisten verwittert:
    viele Farben `r o y g b v` sind nicht mehr lesbar (`?`). Zum Glück
    wiederholt sich jeder Code – wir suchen die *kürzeste Periode*.
  ],
  [Bestimme für jede Kiste die kürzeste mögliche Periode und summiere sie.],
  [Die Zeilen waren in Wahrheit Stücke *eines* langen Codes – welche
    Periode hat er?],
  illus: {
    set text(size: 15pt)
    let row(s, p) = {
      grid(columns: s.len(), gutter: 3pt,
        ..s.clusters().enumerate().map(((i, ch)) => box(width: 0.7cm, height: 0.8cm, radius: 3pt,
          fill: if calc.rem(calc.quo(i, p), 2) == 0 { gold.transparentize(70%) } else { ice.transparentize(75%) },
          stroke: if ch == "?" { (paint: snow.transparentize(40%), dash: "dotted") } else { none },
          align(center + horizon, raw(ch)))))
    }
    row("gb?g?bg", 3)
    v(0.15cm)
    text(size: 13pt)[$p = 3$: Muster `gb?` ✓ #h(0.6em) ($p = 1, 2$ ✗)]
    v(0.5cm)
    row("ro?or?", 2)
    v(0.15cm)
    text(size: 13pt)[$p = 2$: Muster `ro` ✓]
  })

// ===========================================================================
// Tag 5
// ===========================================================================
#day-slide(5, [Rhythmic Factory – Mikrowelle],
  [
    In der Rhythmic Factory gibt es warmes Essen für die Zugcrew – aus
    einer sehr eigenwilligen Mikrowelle. Ihre Tasten verändern die
    angezeigte Zahl $X$ (Start: $0$):
    #set text(size: 14pt)
    #grid(columns: 2, column-gutter: 0.6cm, row-gutter: 0.45em,
      [`[A]` Ziffer anhängen], [`[*A]` mal $A$],
      [`[/A]` ganzzahlig durch $A$], [`[A->B]` Ziffern ersetzen],
      [`[oct]` als Oktalzahl schreiben], [`[bksp]` letzte Ziffer weg])
  ],
  [Welche Garzeiten schafft man mit *höchstens drei* Tastendrücken? (Summe)],
  [Und welche sind *überhaupt* erreichbar (bis $9999$)? #h(0.3em) ⇝ BFS],
  illus: {
    set text(size: 15pt)
    block(fill: snow.transparentize(90%), radius: 10pt, inset: 12pt, stroke: 1pt + ice.transparentize(60%), {
      text(fill: ice, size: 12pt)[Beispiel]
      $
           & 0 [3][*1111][3->6]["bksp"]["oct"] \
        =  & 3333 [3->6]["bksp"]["oct"] \
        =  & 6666 ["bksp"]["oct"] \
        =  & 666 ["oct"] = bold(1232)
      $
    })
  })

// ===========================================================================
// Tag 6
// ===========================================================================
#day-slide(6, [Das verwürfelte Gitter],
  [
    Am Bahnhof hängt ein riesiges $41 times 41$-Lichtergitter. Bei der
    Wartung wurden alle Lichter zufällig neu nummeriert – übrig ist nur
    eine Liste, welches Licht mit welchem verkabelt ist.
  ],
  [Der Stern gehört in die *Mitte*: Um sie wachsen die Abstandsschalen
    wie $1, 4, 8, 12, dots$ am längsten. Welches Licht ist es?],
  [Von drei Lichtern ist die Position bekannt. Wo hängt Licht `2026`?
    ⇝ Koordinaten *rekonstruieren*],
  illus: {
    let n = 7
    let s = 0.85cm
    let r = lcg(2026, n * n)
    let c = 3
    box(width: n * s, height: n * s, {
      for i in range(n) { for j in range(n) {
        let x = i * s + s / 2
        let y = j * s + s / 2
        if i + 1 < n { place(line(start: (x, y), end: (x + s, y), stroke: 0.6pt + snow.transparentize(65%))) }
        if j + 1 < n { place(line(start: (x, y), end: (x, y + s), stroke: 0.6pt + snow.transparentize(65%))) }
      } }
      for i in range(n) { for j in range(n) {
        let d = calc.abs(i - c) + calc.abs(j - c)
        let col = if d == 0 { berry } else { bulbs.at(calc.rem(d, bulbs.len())).transparentize(if d <= 3 { 0% } else { 55% }) }
        place(dx: i * s + s / 2 - 0.2cm, dy: j * s + s / 2 - 0.2cm, circle(radius: 0.2cm, fill: col))
        place(dx: i * s + s / 2 - 0.3cm, dy: j * s + s / 2 + 0.13cm, box(width: 0.6cm,
          align(center, text(size: 6pt, fill: snow.transparentize(30%))[#int(r.at(i * n + j) * 1681)])))
      } }
    })
    v(0.15cm)
    text(size: 12pt)[Schalen um die Mitte: $1, 4, 8, 12, dots$]
  })

// ===========================================================================
// Tag 7
// ===========================================================================
#day-slide(7, [Die Schatzkarte],
  [Irgendwo wurde ein Ersatzteillager vergraben. Die alte Karte beschreibt
    Orte nur relativ zueinander:
    #set text(size: 14pt)
    - `DR is at 15411,12009`
    - `QRT is +146,+19 from QHMKN`
    - `HC is between PT and PMTFN` #h(0.3em) (Mittelpunkt)
  ],
  [Zuerst brauchen wir eine Schaufel: Wo liegt die `SHOVEL`?],
  [Die Hinweise zum Schatz verweisen *im Kreis* aufeinander. Wo ist das
    `X`? ⇝ lineares Gleichungssystem über $QQ^2$],
  illus: {
    box(width: 7.5cm, height: 6cm, {
      place(rect(width: 100%, height: 100%, radius: 8pt, fill: rgb("#e9d8a6"), stroke: 2pt + rgb("#8a6a3b")))
      let pts = ((1.2cm, 1.3cm), (5.8cm, 1.0cm), (3.5cm, 1.15cm), (2.4cm, 4.6cm))
      place(curve(stroke: (paint: berry, thickness: 2pt, dash: "dashed"),
        curve.move(pts.at(0)), curve.line(pts.at(2)), curve.line(pts.at(1)),
        curve.quad((7cm, 4cm), (4.6cm, 4.4cm)), curve.line(pts.at(3))))
      for (p, l) in pts.zip(("A", "B", "M", "C")) {
        place(dx: p.at(0) - 0.15cm, dy: p.at(1) - 0.15cm, circle(radius: 0.15cm, fill: rgb("#5a3d1e")))
        place(dx: p.at(0) + 0.1cm, dy: p.at(1) + 0.15cm, text(size: 11pt, fill: rgb("#5a3d1e"))[#l])
      }
      place(dx: 4.3cm, dy: 3.9cm, text(size: 30pt, fill: berry, weight: "black")[✕])
      place(dx: 0.3cm, dy: 5.1cm, text(size: 11pt, fill: rgb("#5a3d1e"))[M is between A and B])
    })
  })

// ===========================================================================
// Tag 8
// ===========================================================================
#day-slide(8, [Das endlose Passwort],
  [
    Das Lagertor hat ein Zahlenschloss. Das Passwort stammt aus einem
    String, der aus einem kurzen Seed endlos weiterwächst: Block $k$ ist
    die *Umkehrung* von $k$ Zeichen ab Position $k$.
  ],
  [Lies die $ell$ Zeichen ab Position $s$ ab.],
  [Das Schloss wurde umgestellt: Das Passwort beginnt jetzt erst bei
    $s + 10^14$. ⇝ Index rekursiv in den Seed zurückverfolgen],
  illus: {
    set text(size: 15pt)
    let blocks = (("abc", snow), ("a", gold), ("cb", rgb("#4dd97a")), ("cac", rgb("#4da6ff")), ("cbca", rgb("#ff8c1a")), ("…", snow))
    text(fill: ice, size: 12pt)[Seed `abc`]
    v(0.1cm)
    for (b, c) in blocks {
      box(inset: (x: 4pt, y: 6pt), radius: 4pt, fill: c.transparentize(70%), stroke: 1pt + c,
        text(font: "FiraMono Nerd Font")[#b])
      h(2pt)
    }
    v(0.4cm)
    set text(size: 13pt)
    grid(columns: 2, column-gutter: 0.4cm, row-gutter: 0.5em, align: (left, left),
      [$k = 1$], [rev(`a`) = `a`],
      [$k = 2$], [rev(`bc`) = `cb`],
      [$k = 3$], [rev(`cac`) = `cac`],
      [$k = 4$], [rev(`acbc`) = `cbca`])
  })

// ===========================================================================
// Tag 9
// ===========================================================================
#day-slide(9, [Rohrleitungen],
  [
    Die Lok verliert Dampf! Im Kessel fehlen Rohrstücke: Der Plan zeigt
    `| - F 7 L J`, Wände `#` und leere Stellen `.`. Welche Stücke gehören
    in die Lücken, damit alle Anschlüsse passen?
  ],
  [Setze alle Stücke ein, die sich aus den Nachbarn *eindeutig* ergeben.],
  [Der Dampf muss durch *eine einzige geschlossene Schleife* fließen –
    damit ist jede Lücke bestimmt.],
  illus: {
    let g = (
      "F-7.F--7",
      "|.|.|..|",
      "|.L-J.#|",
      "|.....FJ",
      "L-----J#",
    )
    let known = (
      "F-7.F..7",
      "|...|..|",
      "|.L-..#|",
      "|.....FJ",
      "L--..-J#",
    )
    let s = 0.72cm
    let segs = (
      "|": ((0.5, 0), (0.5, 1)), "-": ((0, 0.5), (1, 0.5)),
      "F": ((1, 0.5), (0.5, 0.5), (0.5, 1)), "7": ((0, 0.5), (0.5, 0.5), (0.5, 1)),
      "L": ((0.5, 0), (0.5, 0.5), (1, 0.5)), "J": ((0.5, 0), (0.5, 0.5), (0, 0.5)),
    )
    box(width: 8 * s, height: 5 * s, {
      for (r, row) in g.enumerate() {
        for (c, ch) in row.clusters().enumerate() {
          let x = c * s
          let y = r * s
          let guessed = known.at(r).clusters().at(c) == "."
          place(dx: x, dy: y, rect(width: s, height: s, stroke: 0.4pt + snow.transparentize(80%),
            fill: if ch == "#" { rgb("#5a3d1e") } else if guessed and ch != "." { gold.transparentize(85%) } else { none }))
          if ch in segs {
            let pts = segs.at(ch).map(((a, b)) => (x + a * s, y + b * s))
            place(curve(stroke: (paint: if guessed { gold } else { ice }, thickness: 4pt, cap: "round", join: "round"),
              curve.move(pts.first()), ..pts.slice(1).map(p => curve.line(p))))
          }
        }
      }
    })
    v(0.2cm)
    text(size: 12pt)[#text(fill: ice)[━] gegeben #h(1em) #text(fill: gold)[━] ergänzt]
  })

// ===========================================================================
// Tag 10 – 12 (noch verschlossen)
// ===========================================================================
#let gift(c, ribbon) = box(width: 6cm, height: 6.2cm, {
  place(dx: -0.5cm, dy: -0.3cm, circle(radius: 3.5cm,
    fill: gradient.radial(gold.transparentize(70%), gold.transparentize(100%))))
  place(dx: 0.6cm, dy: 2.4cm, rect(width: 4.8cm, height: 3.6cm, fill: c, radius: 3pt))
  place(dx: 0.3cm, dy: 1.7cm, rect(width: 5.4cm, height: 0.9cm, fill: c.lighten(12%), radius: 3pt))
  place(dx: 2.65cm, dy: 1.7cm, rect(width: 0.7cm, height: 4.3cm, fill: ribbon))
  place(dx: 0.6cm, dy: 3.8cm, rect(width: 4.8cm, height: 0.6cm, fill: ribbon))
  place(dx: 1.3cm, dy: 0.55cm, ellipse(width: 1.9cm, height: 1.2cm, stroke: 6pt + ribbon))
  place(dx: 2.8cm, dy: 0.55cm, ellipse(width: 1.9cm, height: 1.2cm, stroke: 6pt + ribbon))
  place(dx: 2.65cm, dy: 1.0cm, rect(width: 0.7cm, height: 0.75cm, fill: ribbon, radius: 2pt))
  place(dx: 0.6cm, dy: 2.4cm, box(width: 4.8cm, height: 3.6cm,
    align(center + horizon, text(size: 54pt, weight: "black", fill: snow.transparentize(25%))[?])))
})

#let locked-slide(n, title, intro, c, ribbon) = day-slide(n, title, intro,
  text(fill: snow.transparentize(45%))[Öffnet sich am *#n. Dezember*.],
  text(fill: snow.transparentize(45%))[Wird nach Teil 1 freigeschaltet.],
  illus: gift(c, ribbon))

#locked-slide(10, [Noch verschlossen],
  [Die Bahn dampft weiter über das alte Schienennetz – der Kessel hält
    wieder dicht. Welche Station als Nächstes wartet, verrät erst das
    zehnte Türchen.],
  berry, gold)

#locked-slide(11, [Noch verschlossen],
  [Die Waggons sind fast voll, die Vorräte beinahe komplett. Nur noch ein
    letzter Halt vor der Rückfahrt …],
  rgb("#2f6fd6"), snow)

#locked-slide(12, [Endstation Nordpol],
  [Heute muss die Weihnachtsbahn mit allen Vorräten zurück sein – sonst
    werden die Geschenke nicht rechtzeitig fertig. Das letzte Türchen
    entscheidet, ob Weihnachten gerettet ist.],
  rgb("#1f8a5b"), berry)

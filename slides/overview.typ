// Advent of Code 2026 – Willkommensfolie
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

// ---------------------------------------------------------------------------
// Weihnachtsbahn (fährt nach rechts, Schienenoberkante bei y = 7u)
// ---------------------------------------------------------------------------
#let iron = rgb("#2b2b2b")

#let wheel(cx, cy, r, u) = {
  place(dx: (cx - r) * u, dy: (cy - r) * u,
    circle(radius: r * u, fill: iron, stroke: 1.4pt + gold))
  place(dx: (cx - 0.25) * u, dy: (cy - 0.25) * u, circle(radius: 0.25 * u, fill: gold))
}

#let locomotive(u) = box(width: 10 * u, height: 7 * u, {
  // Rauch
  for (x, y, r, t) in ((7.0, -0.6, 0.6, 30%), (5.9, -1.6, 0.8, 45%), (4.3, -2.3, 1.0, 60%), (2.4, -2.7, 1.2, 75%)) {
    place(dx: (x - r) * u, dy: (y - r) * u, circle(radius: r * u, fill: snow.transparentize(t)))
  }
  // Schornstein
  place(polygon(fill: iron, stroke: none,
    (6.5 * u, 0.4 * u), (7.9 * u, 0.4 * u), (7.45 * u, 2.5 * u), (6.95 * u, 2.5 * u)))
  place(dx: 6.4 * u, dy: 0.25 * u, rect(width: 1.6 * u, height: 0.35 * u, fill: gold, radius: 1pt))
  // Dom
  place(dx: 4.4 * u, dy: 1.7 * u, ellipse(width: 1.3 * u, height: 1.5 * u, fill: gold))
  // Kessel
  place(dx: 3.6 * u, dy: 2.3 * u, rect(width: 5.4 * u, height: 2.4 * u,
    fill: gradient.linear(berry.lighten(20%), berry.darken(25%), angle: 90deg),
    radius: (right: 0.6 * u)))
  for x in (5.0, 6.6, 8.2) {
    place(dx: x * u, dy: 2.3 * u, rect(width: 0.25 * u, height: 2.4 * u, fill: gold))
  }
  // Laterne
  place(dx: 8.1 * u, dy: 0.7 * u, circle(radius: 1.2 * u,
    fill: gradient.radial(gold.transparentize(40%), gold.transparentize(100%))))
  place(dx: 8.85 * u, dy: 1.45 * u, rect(width: 0.9 * u, height: 0.9 * u, fill: gold, radius: 2pt))
  // Führerhaus
  place(dx: 0.4 * u, dy: 1.3 * u, rect(width: 3.4 * u, height: 3.4 * u,
    fill: gradient.linear(berry.lighten(10%), berry.darken(30%), angle: 90deg)))
  place(dx: 0 * u, dy: 0.8 * u, rect(width: 4.2 * u, height: 0.6 * u, fill: iron, radius: 2pt))
  place(dx: 1.2 * u, dy: 1.9 * u, rect(width: 1.8 * u, height: 1.4 * u, fill: gold.lighten(30%), radius: 2pt))
  // Fahrgestell
  place(dx: 0.3 * u, dy: 4.6 * u, rect(width: 8.9 * u, height: 0.8 * u, fill: iron, radius: 2pt))
  // Schienenräumer
  place(polygon(fill: iron, stroke: 1pt + gold,
    (8.9 * u, 4.7 * u), (9.3 * u, 4.7 * u), (10.2 * u, 6.8 * u), (8.9 * u, 6.8 * u)))
  // Räder + Kuppelstange
  wheel(2.2, 5.7, 1.3, u)
  wheel(5.6, 6.15, 0.85, u)
  wheel(7.6, 6.15, 0.85, u)
  place(dx: 2.2 * u, dy: 5.95 * u, rect(width: 5.4 * u, height: 0.22 * u, fill: gold.darken(10%), radius: 1pt))
})

#let present(w, h, c, ribbon, u) = box(width: w * u, height: h * u, {
  place(rect(width: 100%, height: 100%, fill: c, radius: 1.5pt))
  place(dx: (w / 2 - 0.15) * u, rect(width: 0.3 * u, height: 100%, fill: ribbon))
  place(dy: (h / 2 - 0.15) * u, rect(width: 100%, height: 0.3 * u, fill: ribbon))
  place(dx: (w / 2 - 0.55) * u, dy: -0.45 * u, ellipse(width: 0.6 * u, height: 0.5 * u, stroke: 1.5pt + ribbon))
  place(dx: (w / 2 - 0.05) * u, dy: -0.45 * u, ellipse(width: 0.6 * u, height: 0.5 * u, stroke: 1.5pt + ribbon))
})

#let wagon(body-fill, cargo, u) = box(width: 7 * u, height: 7 * u, {
  place(dx: 0.3 * u, dy: 0 * u, box(width: 6.4 * u, height: 3.7 * u, align(center + bottom, cargo)))
  place(dx: 0.3 * u, dy: 3.7 * u, rect(width: 6.4 * u, height: 1.9 * u,
    fill: gradient.linear(body-fill.lighten(15%), body-fill.darken(25%), angle: 90deg),
    stroke: 1pt + gold, radius: 2pt))
  place(dx: 0.3 * u, dy: 4.5 * u, rect(width: 6.4 * u, height: 0.2 * u, fill: gold))
  wheel(1.6, 6.2, 0.8, u)
  wheel(5.4, 6.2, 0.8, u)
})

#let coupling(u) = box(width: 0.6 * u, height: 7 * u,
  place(dy: 5.0 * u, rect(width: 100%, height: 0.3 * u, fill: iron)))

#let train(u) = stack(dir: ltr,
  wagon(rgb("#2f6fd6"), stack(dir: ltr, spacing: 0.25 * u,
    present(2.0, 1.8, berry, gold, u),
    present(1.6, 2.6, gold, berry, u),
    present(2.0, 1.5, rgb("#c77dff"), snow, u)), u),
  coupling(u),
  wagon(rgb("#8a5a2b"), tree(scale: 0.62 * u / 0.5cm), u),
  coupling(u),
  wagon(rgb("#1f8a5b"), stack(dir: ltr, spacing: 0.25 * u,
    present(2.2, 2.2, snow, berry, u),
    present(2.0, 1.6, berry, snow, u)), u),
  coupling(u),
  locomotive(u),
)

#let rail-y = H - 0.95cm
#let track = {
  for i in range(int(W / 0.6cm) + 1) {
    place(dx: i * 0.6cm, dy: rail-y - 1pt, rect(width: 0.28cm, height: 0.2cm, fill: rgb("#6b3e1f")))
  }
  place(dy: rail-y - 2pt, rect(width: W, height: 2.5pt, fill: rgb("#9aa3a8")))
}

// ---------------------------------------------------------------------------
// Seite
// ---------------------------------------------------------------------------
#set document(title: "Advent of Code 2026")
#set text(font: "Fira Sans", size: 18pt, fill: snow, lang: "de")

#let u = 0.42cm
#set page(
  width: W, height: H,
  margin: (top: 1.75cm, bottom: 1.35cm, x: 1.6cm),
  fill: gradient.linear(pine.darken(30%), pine, pine-hi, angle: 90deg),
  background: {
    snowflakes(48)
    place(top, candy-cane)
    garland()
    snow-ground
    track
    place(dx: 1.4cm, dy: rail-y - 7 * u, train(u))
  },
)

// ===========================================================================
// Titel
// ===========================================================================
#place(right + bottom, dx: 0.6cm, dy: 0.2cm, tree(scale: 2.4))
#place(right + bottom, dx: -4.6cm, dy: 0.1cm, tree(scale: 1.3))
#v(2.2cm)
#stack(spacing: 0.45cm,
  text(size: 22pt, fill: gold, weight: "bold", tracking: 6pt)[2026],
  text(size: 60pt, weight: "black")[Advent of Code])

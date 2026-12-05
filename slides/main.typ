
#import "@preview/typslides:1.4.0": *

#show: typslides.with(
  ratio: "16-9",
  theme: "bluey",
  font: "Fira Sans",
  font-size: 20pt,
  link-style: "color",
  show-progress: true,
)

#set list(spacing: 1em * calc.sqrt(1.618))

#front-slide(
  title: "Suchverfahren in Haskell",
  // subtitle: [],
  authors: "Melf Kammholz",
  // info: [],
)

#slide(title: "Day 5: Rhythmic Factory")[
  Eine #emph[fancy] Mikrowelle hat ein Bedienfeld besteht aus verschiedenen
  Tastentypen, die durch Betätigen einen Zustand $X in NN_0$ verändern.
  Für $A, B in {0, 1, ..., 9}$ betrachten wir:
  - $[A]$: Hängt die Zahl $A$ an $X$ an
  - $[*A]$: Multipliziert $X$ mit $A$
  - $[\/A]$: Dividiert $X$ mit $A$
  - $[A->B]$: Substituiert jedes Vorkommen von $A$ durch $B$ in $X$
  - $["oct"]$: Stellt $X$ als Octal-Zahl dar
  - $["bksp"]$: Entfernt die rechteste Ziffer von $X$
  Finde (1) alle Zustände, die mit höchstens drei Tastendrücken erreichbar sind,
  und (2) alle erreichbaren Zustände.
]

#slide(title: "Beispiel")[
  $
    & 0[3][*1111][3->6]["bskp"]["oct"] \
  = & 3[*1111][3->6]["bskp"]["oct"] \
  = & 3333[3->6]["bskp"]["oct"] \
  = & 6666["bskp"]["oct"] \
  = & 666["oct"] \
  = & 1232
  $
]

#slide(title: "Datentyp & Parser")[
  #set text(17pt)
  #grid(
    columns: (1fr, 1.6fr),
    align: top,
    [
      *Datentyp*
      ```hs

      data Button
        = App Int        -- [A]
        | Mult Int       -- [*A]
        | Div Int        -- [/A]
        | Subst Int Int  -- [A->B]
        | Oct            -- [oct]
        | Bksp           -- [bksp]
        deriving Show
      ```
    ],
    [
      *Parser*
      ```hs
      buttonP :: ReadP Button
      buttonP = between (char '[') (char ']') $
        choice [ App <$> digitP
               , Mult <$> (char '*' *> digitP)
               , Div <$> (char '/' *> digitP)
               , Subst <$> digitP <*> (string "->" *> digitP)
               , string "oct" *> pure Oct
               , string "bksp" *> pure Bksp
               ]

      buttonsP :: ReadP [Button]
      buttonsP = sepBy buttonP (char ' ')
      ```
    ]
  )
]

#slide(title: "Semantik")[
  #set text(17pt)

  #grid(
    columns: (1fr, 1.45fr),
    align: top,
    [
      *Formale Spezifikation der Semantik*
      - $X[A] = X dot 10 + A$
      - $X[*A] = X dot A$
      - $X[\/A] = floor(X\/A)$
      - $X[A -> B] = X[A |-> B]$
      - $X["oct"] = "oct"(X)$ wobei
        $
        "oct" : & NN_0 -> NN_0, \
                & sum_(n in NN_0) x_n 8^n |-> sum_(n in NN_0) x_k 10^k \
                & "mit" x_n in {0, 1, ..., 7}
        $
      - $X["bksp"] = floor(X\/10)$
    ],
    [
      *Implementierung in Haskell*
      ```hs
      apply :: Int -> Button -> Int
      apply x (App y)     = x * 10 + y
      apply x (Mult y)    = x * y
      apply x (Div y)     = x `div` y
      apply 0 (Subst 0 z) = z
      apply x (Subst y z) = go x
        where go 0 = 0
              go x = let (q, r) = quotRem x 10
                      in go q * 10 + if r == y then z else r
      apply x Oct         = go x
        where go 0 = 0
              go y = let (q, r) = quotRem y 8
                      in go q * 10 + r
      apply x Bksp        = x `div` 10
      ```
    ]
  )
]

#slide(title: "Lösung")[
  #set text(17pt)
  + Alle Zustände erreichbar mit drei Tastendrücken
    ```hs
    solve :: [Button] -> IO ()
    solve bs = print (sum reachable)
      where reachable = visited $
        bfs ((\s -> apply s <$> bs)                  -- next states
                `pruning` (\_ -> (>= 3) <$> depth))  -- prune by depth
              exhaustive                             -- visited all reachable states
              0                                      -- start state
    ```

  + Alle erreichbaren Zustände
    ```hs
    solve :: [Button] -> IO ()
    solve bs = print (sum reachable)
      where reachable = visited $ bfs ((\s -> apply s <$> bs) `pruning` (> 9999))
                                      exhaustive
                                      0
    ```

  Ich möchte über die Abstraktion hinter dem Suchverfahren sprechen. \
  #text(0.8em)[
    Inspiriert von #link("https://github.com/devonhollowood/search-algorithms")[search-algorithms]
    von Devon Hollowood.
  ]
]

#slide(title: "Suchverfahren")[
  Für eine Suche benötigen wir Folgendes:
  1. Ein Startzustand
  2. Ausgehend von einem Zustand neue erreichbare Zustände ausfindig machen
  3. Ein Ziel bzw. Abbruchkriterium

  Weiter ist für die Art der Suche interessant:
  1. In welcher Reihenfolge besuchen wir Zustände?
  2. Metadaten wie z.B. die Tiefe des aktuell besuchten Zustands

  Wie es sich für Haskell gehört, implementieren diese Idee wir
  #emph[unnötig kompliziert].
]

#slide(title: `Frontier`)[
  #grid(
    columns: (1fr, 1fr),
    align: top,
    [
      Wie gehen wir mit zu besuchenden Zuständen um?
      ```hs
      class Frontier f where
        type Item f
        empty :: f
        pop  :: f -> Maybe (Item f, f)
        push :: f -> Item f -> f
      ```
    ],
    [
      Implementierung der Typklasse für eine Warteschlange bzw. BFS

      ```hs
      newtype Queue a = Queue (Seq a)

      instance Frontier (Queue a) where
        type Item (Queue a) = a
        empty = Queue Seq.empty
        pop (Queue q) = case Seq.viewl q of
          EmptyL  -> Nothing
          x :< q' -> Just (x, Queue q')
        push (Queue q) x = Queue (q |> x)
      ```
    ]
  )


]

#slide(title: "Metadaten & Ergebnis")[
  ```hs
  -- Metadaten, die während der Suche verwaltet werden
  data State f s = State
    { current  :: s            -- aktueller Zustand
    , depth    :: Int          -- Tiefe des aktuellen Zustands
    , frontier :: f            -- die zu besuchenden Zustände
    , paths    :: Map s [s] }  -- die aktuellen Adjazenzlisten des induzierten
                               -- Suchbaums

  -- Ergebnis einer Suche
  data Result s =
    Result { goal :: Maybe s       -- optionaler Zielzustand
           , paths :: Map s [s] }  -- Adjazenzlisten des induzierten Suchbaums

  -- Such-Monade basierend auf Reader-Monade (führt die Metadaten implizit mit)
  type SearchT f s = ReaderT (State f s)
  type Search f s = SearchT f s Identity
  ```
]

#slide(title: `searchM`)[
  ```hs
  searchM
    :: forall f s m. (Frontier f, Item f ~ s, Ord s, Monad m)
    => (s -> SearchT f s m [s])   -- schlägt neue Zustände vor
    -> (s -> SearchT f s m Bool)  -- bestimmt, ob das Ziel erreicht ist
    -> s                          -- Startzustand
    -> m (Result s)               -- Ergebnis
  ```

  #v(2em)

  #text(0.8em)[Zu finden im #link("https://github.com/melfkammholz/aoc26/blob/main/Utils/Search.hs")[```hs Utils.Search```-Modul] meines Repositorys.]
]

#slide(title: [`bfsM` & `bfs`])[
  ```hs
  bfsM :: (Ord s, Monad m)
       => (s -> SearchT (Queue s) s m [s])
       -> (s -> SearchT (Queue s) s m Bool)
       -> s -> m (Result s)
  bfsM = searchM @(Queue _)

  bfs :: Ord s
      => (s -> Search (Queue s) s [s])
      -> (s -> Search (Queue s) s Bool)
      -> s
      -> Result s
  bfs next found = runIdentity . bfsM next found
  ```
]

#slide(title: [`pruning` & `exhaustive`])[
  ```hs
  -- Entfernt die Zustände, die durch `next` vorgeschlagen werden
  pruning :: Test m r => (s -> [s]) -> (s -> r) -> s -> m [s]
  pruning next p s = filterM (fmap not . test . p) (next s)

  -- Ziel wird nie erreicht ~> alle Zustände werden besucht
  exhaustive :: Applicative m => s -> m Bool
  exhaustive _ = pure False
  ```
]

#slide(title: "Lösung")[
  #set text(17pt)
  + Alle Zustände erreichbar mit drei Tastendrücken
    ```hs
    solve :: [Button] -> IO ()
    solve bs = print (sum reachable)
      where reachable = visited $
        bfs ((\s -> apply s <$> bs)                  -- next states
                `pruning` (\_ -> (>= 3) <$> depth))  -- prune by depth
              exhaustive                             -- visited all reachable states
              0                                      -- start state
    ```

  + Alle erreichbaren Zustände
    ```hs
    solve :: [Button] -> IO ()
    solve bs = print (sum reachable)
      where reachable = visited $ bfs ((\s -> apply s <$> bs) `pruning` (> 9999))
                                      exhaustive
                                      0
    ```
]

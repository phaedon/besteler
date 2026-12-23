\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

agirlama = \relative c' {
  \mark \markup \small "(AĞIRLAMA)"
  % Source page 1
  a'8 r r c16( bfc) a( bfc a g) a16.( bfc32 c16 a) bfc( g) |
  \repeat volta 2 {
    a8-. r fb'16( efb d c) bfc( a bfc g) a16.( bfc32 c16 a) bfc( g)
  }
  \repeat volta 2 {
    a8-. r g16( a bfc c) d( efb d c) d( efb fb d) efb( c) |
    d8-. r g,16( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
    bfc( g)
  }
  \repeat volta 2 {
    a8-. r efb'16( d efb c) efb( d efb c) d( efb fb d) efb( c) |
    d8-. r g,16( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
    bfc( g)
  }
  \repeat volta 2 {
    a8-. r g16( a bfc c) d( efb fb g) a( bfk a g) fb( efb) |
    d( efb d c) bfc( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
    bfc( g)
  }
  \repeat volta 2 {
    a8.( g'16) fb( efb d c) bfc( a bfc g) a( bfc c a) bfc( g)
  }
}

bulbulKondu = \relative c' {
  % Source page 1
  a'4 r8 bfc16( c d8) r efb8.( d16) c8 |
  d( \slashedGrace fb efb16 d) d4 r efb8\noBeam d\noBeam c |
  c16( bfc) bfc( a) a4 r g' g8 |
  fb( g16 a g8 fb efb16 d c8) d( efb16[ d]) c8 |
  d( \slashedGrace fb efb16 d) d4 r efb8\noBeam d\noBeam c |
  c16( bfc) bfc( a) a4~ a g' g8 |
  fb( g16 a g8 fb efb16 d c8) d efb16[( d]) c8 |
  d( \slashedGrace fb efb16 d) d4~ d f8\noBeam f\noBeam f |
  e8.( d16 c8) e d( c) bfc( a bfc) |
  c4( \slashedGrace efb8 d c bfc16 a g8) a a8.[( bfc16]) |
  c8( bfc16 c) d4 r f8\noBeam f\noBeam f |
  e8.( d16 c8) e d( c) bfc[( a bfc]) | c4~ c~ c c8\noBeam c\noBeam c |
  c4 c~ c bfk8\noBeam bfk\noBeam bfk | bfk8.( a16) bfk( a g fb g4) g' g8 |
  fb16( g a4 g16 fb efb d c8) d \slashedGrace fb efb16[( d]) c8 |
  fb( efb16 d) d4~ d efb8\noBeam d\noBeam c |
  c16( bfc) bfc( a) a4~ a g' g8 |
  fb16( g a4 g16 fb efb d c8) d( efb16 d) c8 |
  d( \slashedGrace fb efb16 d) d4~ d e8 f4 |
  efb8.( d16 c8) efb d( c) bfc( a bfc) |
  c4( \slashedGrace efb8 d c bfc16 a g8) a4 bfc8 | c( bfc16 c) d4 r e8 fb4 |
  efb8.( d16 c8) efb d( c) d16( c bfc8 bfc16 a) |
  a4 r8 \SpanTextUp "(SAZ)" c16(\startTextSpan bfc a8) r d16( e fb d) e( c)
  |
  d8-. r efb!16( d c bfc) c8-. r d16( e fb d) e( c) |
  d8-. r efb!16( d c bfc) c4 fb16( g a bfc) c( bfc) |
  a( g fb efb) d( c bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
  bfc( g) |
  % Source page 2
  \repeat volta 2 {
    a8 r fb'16( efb d c) bfc( a bfc g) a( bfc c a) bfc( g)\stopTextSpan
  }
}

ikimiziDa = \relative c' {
  % Source page 2
  a'4 r8 bfc16( c d8) r efb8.( d16) c8 |
  d( \slashedGrace fb efb16 d) d4 r efb8( d) c |
  c16( bfc) bfc( a) a4 a g' g8 |
  fb( g16 a g8 fb efb16 d c8) d( \slashedGrace fb efb16 d) c8 |
  d( \slashedGrace fb efb16 d) d4 r efb8( d) c |
  c16( bfc) bfc( a) a4 r g' g8 |
  fb( g16 a g8 fb efb16 d c8) d( \slashedGrace fb efb16 d) c8 |
  d( \slashedGrace fb efb16 d) d4~ d f8 f4 |
  e8.( d16 c8) e d( c) bfc( a bfc) |
  c4( \slashedGrace efb8 d c bfc16. a32 g8) a4 bfc8 |
  c( bfc16 c) d4~ d e8 f4 | efb8.( d16 c8) efb d( c) bfc[( a bfc]) |
  c4~ c~ c c8\noBeam c\noBeam c | c4 c~ c bfk8\noBeam bfk\noBeam bfk |
  bfk8.( a16) bfk( a g fb g4) g' g8 |
  fb16( g a4 g16 fb efb d c8) d \slashedGrace fb efb16( d) c8 |
  d( \slashedGrace fb efb16 d) d4~ d efb8\noBeam d\noBeam c |
  c16( bfc bfc a) a4~ a g' g8 |
  fb16( g a4 g16 fb efb d c8) d( \slashedGrace fb efb16 d) c8 |
  d( \slashedGrace fb efb16 d) d4 r f8\noBeam f\noBeam f |
  e8.( d16 c8) e d( c) bfc[( a bfc]) |
  c4( \slashedGrace efb8 d c bfc16 a g8) a4 bfc8 | c( bfc16 c) d4 r e8 f4 |
  efb8.( d16 c8) efb d( c) d16( c bfc8 bfc16 a) |
  a4 r8 \SpanTextUp "(SAZ)" c16\startTextSpan bfc a4 d16( efb f e) f( g) |
  e8.( d16) e( d c bfc) c8 r d16( e f e!) f( g) |
  e8.( d16) e( d c bfc) c4 fb!16( g a bfc) c( bfc) |
  a( g fb efb) d( c bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
  bfc( g)
  \repeat volta 2 {
    a8 r fb'16( efb d c) bfc16.( a32 bfc16 g) a16.( bfc32 c16 a) bfc(
    g)\stopTextSpan
  }
}

gelDerim = \relative c' {
  % Source page 2
  \repeat volta 2 {
    a'8.( g16) bfc8\noBeam c\noBeam d4 d16( efb fb g fb efb |
    d8. c16) fb8 efb16( d) d4 f16( e d8 c16 bfc)
  }
  a8.( g16) bfc8 c d4 efb d8 | g4.( fb8) fb16( efb) efb( d) d4. |
  fb16( g a4) g16( fb) fb( efb) efb( d) d4 bfc16( c) |
  \repeat volta 2 {
    \SpanTextUp "(SAZ)" d(\startTextSpan efb d c) bfc( a bfc c) d( efb d c) d(
    efb fb d) efb( c)
  }
  d4 g,16( a bfc c) d( efb d c) d( efb fb d) efb( c) |
  d4 bfc16( a bfc c) d( efb d c) d( efb fb d) efb( c |
  d4)\stopTextSpan g8\noBeam g\noBeam g4 bfk16( a g fb efb d |
  d8 c) fb efb16( d) d4 \slashedGrace efb8 fb16( e d8 c16 bfc |
  % Source page 3
  a8. g16) bfc8\noBeam c\noBeam d4 d16( efb! fb! g fb efb |
  d8. c16) fb8 efb16( d) d( c) c( bfc) c4 r8 |
  d( efb4.~ efb8 d g16 fb efb d c8) |
  d( efb) fb( g) fb( efb16 d) d( efb d c) c( bfc) |
  bfc4~ bfc r \SpanTextUp "(SAZ)" g8.(\startTextSpan ab16) bfc8 |
  ab bfc4.~ bfc4 g8. ab16 bfc8 | c2 r4 bfc8( c) d |
  c( d4.) r4 c8.( d16) efb8 | d( efb4.) r4 d8.( efb16) fb8 |
  efb( fb4 efb8) d4 a'8[( g fb]) | fb( efb) efb( d) d8.( c16) bfc8[( c d]) |
  bfc4\stopTextSpan d8( e) f( e!) a( g) f |
  f( e) e8.( d16) d( f! e! d) d8( \slashedGrace e d e |
  d c) d e f( e!) d4 c8 | bfc( a) bfc( c) bfc( a) g4( a8 |
  g) r bfc c d4 a'16( g f e d8) | c8.( bfc16) c8( d) c( bfc) bfc a4 |
  \bar "||"
  \cadenzaOn s2.^\markup \small "(TAKSİM)" \cadenzaOff \bar "||"
  \bar "||" a4 r8 \SpanTextUp "(SAZ)" g'16(\startTextSpan fb) e4 e16( fb g
  e) fb( d) |
  e8 r a, g'16( fb) e!8.( d16) e( fb g e) fb( d) |
  efb8 r a, g'16( fb) e8.( d16) e( fb g bfk) a( g) |
  f( e d c) bfc( c d e) f!( e! d c) bfc8( \slashedGrace c bfc16 a) bfc( g) |
  \repeat volta 2 {
    a4 fb'16( efb d c) bfc( a bfc g) a( bfc c a) bfc( g)\stopTextSpan
  }
}

uzakdanGecer = \relative c' {
  % Source page 3
  \repeat volta 2 {
    a'8 r bfc c d4 d16( efb fb g fb efb |
    d4) fb8 efb16( d) d4 f16( e d8 c16 bfc)
  }
  a8.( g16) bfc8 c d4 efb!( d8) | g4.( fb8) fb16( efb) efb( d) d4. |
  fb16( g) a4 g16( fb) fb( efb) efb( d) d4 r8 |
  \SpanTextUp "(SAZ)" a'4(\startTextSpan bfk) a16( g fb g) a4 r8 |
  fb4 g16( a g fb) fb( efb) efb( d) d( efb fb g) a8 |
  a4 bfk16( c bfk a) a( g fb g) a( bfk! a bfk) a( g) |
  fb4 g16( a g fb) fb( efb) efb( d) d4\stopTextSpan r8 |
  r4 fb8 g g4 bfk16( a g fb efb d |
  d8. c16) fb8 efb16( d) d4 f16( e d8 c16 bfc |
  a8. g16) bfc8 c d4 d16( efb! fb! g fb efb |
  d8. c16) fb8 efb16( d) d( c) c( bfc) c4 r8 |
  d( efb4.~ efb8 d g16 fb efb d c8) |
  d( efb) fb( g) \slashedGrace g fb( efb16 d) d( efb d c) c( bfc) |
  bfc2 r4 \SpanTextUp "(SAZ)" c8.(\startTextSpan bfc16) a8 |
  g4( bfc) r bfc8.[( a16 g8]) | g4( c) r c8.( bfc16) a8 |
  a'( g) f( e) d( c) bfc[( c d] | bfc4)\stopTextSpan d8( e)
  % Source page 4
  f( e) a( g) f | f( e) e8.( d16) d8( e!16 d) d8( \slashedGrace e d e |
  d8. c16) d8 e f( e!) d4 c8 | bfc8.( a16) bfc8( c) bfc( a) g4( a8 |
  g) r bfc c d( a') a16( g f e d8) | c8.( bfc16) c8( d) c( bfc) bfc a4
}

yuruDilber = \relative c' {
  % Source page 4
  a'8 r \SpanTextUp "(SAZ)" a(\startTextSpan bfc) | c( d16 e d8 c) |
  bfc16( a g8 a bfc) | c( d16 e d8 c) | bfc16( a g8 a bfc) | c r d( bfc) |
  c4.( fb!8) | g\stopTextSpan r e fb | g4 g | g8( fb g a) | a[( g f e] |
  d c) d e | f( e) a( g) | f( e4 d8) | d c4( bfc8) |
  \SpanTextUp "(SAZ)" a8.(\startTextSpan g16 a8 bfc) | c( d16 e d8 c) |
  bfc( g) a( bfc) | c( d16 e d8 c) | bfc16( a g8 a bfc) | c4 d8( bfc |
  c4) r8 fb! | g4\stopTextSpan e8 fb | g4 g | g8( fb g a) | a[( g f e] |
  d c) d e | f( e) a( g) | f( e4 d8) | d c4( bfc8) |
  \SpanTextUp "(SAZ)" a8.(\startTextSpan g16 a8 bfc) | c( d c bfc) |
  c( d e f) | e16( d c4 bfc8) | a( g a bfc) | c( d c bfc | c4) r8 fb! |
  g\stopTextSpan r e fb | g4 g | g8( fb g a) | a[( g f efb] | d c) bfc c |
  d[( e) fb!( g]) | e[( d c bfc]) | d4. c16( bfc) | a8 r a r |
  \SpanTextUp "(SAZ)" a'4(\startTextSpan g | fb! g) | a4.( g8) |
  \Triplet { f( e d) } \Triplet { c( bfc a) } | a'4( g | fb! g) | a r |
  a,8 r a r | a'4( g | fb g) | a4.( g8) | fb( e) d4 | d8( c' bfc a) |
  g16( fb e8 fb a | g)\stopTextSpan r e fb | g4 g | g8( fb g a) |
  a[( g f e] | d c) bfc c | d[( e) f( g]) | e[( d c bfc]) | d4. c16( bfc)
}

araNagme = \relative c' {
  \partial 8*5
  % Source page 4
  a'8 r \SpanTextUp "(SAZ)" c-.[\startTextSpan c-. c-.] |
  bfc4( a bfc) c8-.[ c-. c-.] | bfc[( c a bfc] g) r c-.[ c-. c-.] |
  bfc4( a bfc) c8-.[ c-. c-.] | bfc[( c a bfc] g) r d'[( efb fb]) |
  efb4( d c) efb8[( d c]) | bfc[( c a bfc] g) r d'[( efb fb]) |
  efb4( d c) efb8[( d c]) | bfc[( c a bfc] g) r d'[( efb fb]) |
  % Source page 5
  g( fb efb d) efb4 efb8[( d c]) | bfc[( c a bfc]) g r d'[( efb fb]) |
  g( fb efb d) efb4 efb8[( d c]) | bfc[( c a bfc]) g4 d'8[( c d]) |
  bfc r d( c) d r d[( c d]) | bfc[( c a bfc]) g r d'[( c d]) |
  bfc r d( c d) r d[( c d]) | bfc[( c a bfc]) g r f'( e d) |
  c( bfc d4) c8( bfc) a4( g8) | bfc[( c d efb!]) fb!( g) bfk[( a g]) |
  fb( efb d c) bfc( c) a4( g8) | bfc[( c d efb]) c4 g'8[( fb efb]) |
  d[( c) c( bfc]) bfc( a) a4 fb'16( g\stopTextSpan |
}

benliyiAldim = \relative c' {
  % Source page 5
  a''8) r fb8. g16 a4 a4. | a4 a a bfk( a16 g | g8) r fb g g4 a8[( g fb]) |
  fb8.( efb16) efb8.( d16) d8( \slashedGrace fb efb16 d) d8.( c16 bfc c |
  d8) r bfc c d4 efb8.( d16 c8) |
  d4 efb8( d16 c) c8( c16 bfc) c4(~ c16 bfc) |
  c8 r \slashedGrace fb g\noBeam g\noBeam g4 a8[( g fb]) |
  fb( efb) efb( \slashedGrace fb efb16 d) d8( efb16 d) d4( c8) |
  d16( efb fb4 efb16 d) d4~ d4.~ | d4~ d~ d( efb8. d16 c8) |
  d4 efb8.( d16) c8( \slashedGrace d c16 bfc) c4 r8 |
  \SpanTextUp "(SAZ)" g4(\startTextSpan a) bfc( c)\stopTextSpan r8 |
  d4 efb8.( d16) c8.( bfc16) c4 \SpanTextUp "(SAZ)" a'8\startTextSpan |
  g[( fb efb d]) c bfc c4(~ c16 bfc |
  c8)\stopTextSpan r d efb efb( d fb[ efb d]) |
  d4~ d~ d( \slashedGrace fb8 efb[ d c]) | bfc( c) d4 d efb8[ d( c]) |
  bfc( c) d4 d efb8.( d16) c8 |
  g'\noBeam g\noBeam \slashedGrace a g( fb) efb( d) efb[ d( c]) |
  bfc( c) d4 d efb8.( d16) c8 | d16( efb fb4 efb16 d) d4 f( e8) |
  e[( d) d( c]) c[( bfc) c( bfc] bfc16 a) |
  a4~ a~ a \SpanTextUp "(SAZ)" g'16(\startTextSpan fb! g a) fb( efb!) |
  \repeat volta 2 {
    d4 r r g8[( fb efb]) |
    d8.( c16) efb( d c bfc c8) r g'16( fb g a) fb( efb) |
    d4 r r g8[( fb efb]) | d8.( c16) efb( d c bfc c8) r g'[( fb g]) |
    a16( bfc c d) c( bfk a g) fb( efb d c) c( d c bfc) bfc( a) |
  }
  \alternative {
    {
      a4 r r g'16( fb g a) fb( efb)
    }
    {
      a,4 r8 g' fb!( g) a16( bfk a g) fb( g)\stopTextSpan
    }
  }
}

birinciCik = \relative c' {
  % Source page 5
  a''8 r fb g a4 a4. | a4 a a bfk( a16 g | g4) g8 g g4 a8[( g fb]) |
  fb8.( efb16) efb8( \slashedGrace fb efb16 d) d8( \slashedGrace fb efb16 d)
  d8.( c16 bfc c |
  d4) bfc8 c
  % Source page 6
  d4 efb8.( d16 c8) |
  d4 efb8.( d16) c8( \slashedGrace d c16 bfc) c4( c16 bfc) |
  c8 r fb g g4 a8[( g fb]) |
  fb8.( efb16) efb8.( d16) d8( \slashedGrace fb efb16 d) d4( c8) |
  d16( efb fb4 efb16 d) d4~ d4.~ | d4~ d~ d( efb8[ d c]) |
  d4 efb8.( d16) c8( \slashedGrace d c16 bfc) c4 r8 |
  \SpanTextUp "(SAZ)" g4(\startTextSpan a) bfc( c)\stopTextSpan r8 |
  d4 efb8.( d16) c8( \slashedGrace d c16 bfc) c4 \SpanTextUp "(SAZ)"
  a'8\startTextSpan |
  g[( fb efb d]) c( bfc) c4 c16( bfc |
  c8)\stopTextSpan r d efb efb( d fb efb \slashedGrace fb efb16 d) |
  d4~ d~ d~ d r8 | bfc( c) d4 d efb8.( d16) c8 |
  bfc( c) d4 d efb8.( d16) c8 | g' g g( fb) efb( d) efb8.( d16) c8 |
  bfc( c) d4 d efb8.( d16) c8 | d16( efb fb4 efb16 d) d4 f( e8) |
  e( d) \slashedGrace e d( c) c( bfc) \slashedGrace d c( bfc bfc16 a) |
  \repeat volta 2 {
    <<
      {
        \voiceOne \SpanTextUp "(SAZ)" fb'!8(\startTextSpan g) a( bfc) g4 c8(
        bfc) a
      } \new Voice { \voiceTwo a,2~ a4 r8 s4 }
    >> \oneVoice |
    a'8[( g fb efb]) fb( g) a4 r8 | bfc,[( c d efb]) c4 g'8[( fb efb]) |
    d[( c) c( bfc]) bfc a a4\stopTextSpan r8
  }
}

elemCekme = \relative c' {
  % Source page 6
  c'8[( d e d]) e!4 c8\noBeam d\noBeam e! |
  \repeat volta 2 {
    e4 e e g8[( fb! e!] | fb g e4 e!8 d) d( c) d | e4 e d a'8[( g f]) |
  }
  \alternative {
    {
      e[( d c bfc]) c4 c8\noBeam d\noBeam( e!)
    }
    {
      e[( d c bfc]) c4 d e!8
    }
  }
  d4 d e8( fb!) a[( g f] | e[ d c bfc] a4) bfc8( a) d |
  c[( bfc) bfc( a]) a4 d8[( c e] | d[ c bfc a] g4) a bfc8 |
  c4 d e8( f) a[( g f] | e[ d c bfc] a g) c( bfc) d |
  c[( bfc) bfc( a]) a( g) \SpanTextUp "(SAZ)" a4\startTextSpan d8 |
  c( d) e( d) e!4\stopTextSpan c8\noBeam d\noBeam( e) |
  \repeat volta 2 {
    e4 e e! g8[( f e!] | fb! g e4 e!8 d) d( c) d | e4 e d a'8( g f) |
  }
  \alternative {
    {
      e[( d c bfc]) c r c[ d( e!])
    }
    {
      e[( d c bfc]) c r d4 d8
    }
  }
  d4 d e8( f) a[( g f] | e[ d c bfc] a g) bfc( a) d |
  c[( bfc) bfc( a]) a4 d8( c e | d c bfc a g4) a bfc8 |
  c4 d e8( f) a[( g f] | e[ d c bfc] a g) c( bfc) d |
  c( bfc) bfc( a) a( g) a4 r8 | \bar "||"
  \cadenzaOn s2.^\markup \small "(TAKSİM)" \cadenzaOff \bar "||"
}

yabandanGeldim = \relative c' {
  % Source page 7
  \SpanTextUp "(SAZ)" bfc'8.[(\startTextSpan c16 d8 efb]) fb[( d efb c]) |
  d16( efb d efb) fb8( g) fb[( efb d c]) | bfc[( c d efb]) fb[( d efb c]) |
  d4 r8 g fb[( efb d c]) | bfc8.[( c16 d8 efb]) fb[( d efb c]) |
  d8.( efb16) \Triplet { fb8( g a) } \Triplet { g( fb efb) } \Triplet {
    efb(
    d c)
  } |
  g'8.( fb16) efb8( g) fb[( d) efb( c])\stopTextSpan \bar "||" d4^\markup
  \small "(SOLO)" fb8 g g4 g8( fb) |
  efb[( d efb) fb] g[( fb efb d]) |
  d4.( efb8) \Triplet { g( fb efb) } \Triplet { efb( d c) } |
  \SpanTextUp "(SAZ)" bfc8.[(\startTextSpan c16 d8 efb]) fb[( d efb c]) |
  d8.( efb16) \Triplet { fb8( g a) } \Triplet { g( fb efb) } \Triplet {
    efb(
    d c)
  } |
  g'8.( fb16) efb8( g) fb[( d) efb( c] \bar "||" d4)\stopTextSpan fb8\noBeam
  g\noBeam g4 g8( fb) |
  efb8.[( d16 efb8) fb] \slashedGrace a g[( fb efb d]) |
  d4^\markup \small "(SERBEST)" bfc8\noBeam c\noBeam d4 d |
  d8( c d) efb fb4\fermata efb8( d16 c)
}

aleylim = \relative c' {
  % Source page 7
  d'8^\markup \small "(BERABER)" efb4.(~ efb8 d) g[( fb efb]) |
  d4.( c8) c( bfc) bfc4 g8 |
  \SpanTextUp "(SAZ)" bfc[(\startTextSpan c d efb]) c4 g'8[( fb efb]) |
  d8.(_\markup \small \italic "(rit. . . . )" c16 d8 efb) d( c) bfc4
  fb'8-.\stopTextSpan
}

cobanoglu = \relative c' {
  % Source page 7
  g''8-. r fb\noBeam g\noBeam g4 \slashedGrace a8 g( fb) |
  efb( d) efb fb g[( fb efb d]) |
  c r d\noBeam efb\noBeam d[( c) \slashedGrace d c( bfc]) |
  bfc[( afk) afk( g]) g4.( bfc8)
}

sazBir = \relative c' {
  % Source page 7
  \SpanTextUp "(SAZ)" c'4\startTextSpan bfc16( c d c) |
  bfc4 bfc16( g afk bfc) | c4 bfc16( c d c) | bfc4 bfc16( g afk bfc) |
  c4 bfc16( c d c) | bfc8.( afk16) bfc( c d efb) |
  d( c) c( bfc) bfc( afk) afk( g) | g8.( c16) bfc( c d efb) |
  d( c8 bfc16) bfc( afk g afk) | bfc8.( afk16) bfc( c d efb) |
  d( c8 bfc16) bfc( afk) afk( g)\stopTextSpan
}

yabaninYolari = \relative c' {
  % Source page 7
  g'8 r fb' g g4 g8( fb) | efb[( d efb) fb] g[( fb efb d]) |
  d4.( fb8) efb8.( d16) c4 |
  \SpanTextUp "(SAZ)" bfc8.[(\startTextSpan c16 d8 efb]) fb[( d efb c]) |
  d8.( efb16) \Triplet { fb8( g a) } \Triplet { g( fb efb) } \Triplet {
    efb(
    d c)
  } |
  g'8.( fb16) efb8( g) fb[( d) efb( c]) \bar "||" d\stopTextSpan r fb g g4
  g8( fb) |
  efb( d) efb fb g[( fb efb d]) | d4 bfc8 c d d4 r8
}

sevdaCeken = \relative c' {
  % Source page 7
  d'8 efb fb4\fermata efb16( d c8) r4 r8 | d efb4.(~ efb8 d) g[( fb efb] |
  d4 d8 c c bfc bfc4) r8 |
  \SpanTextUp "(SAZ)" g4\startTextSpan bfc8 bfc bfc4 bfc'8( c4) |
  c8[( bfk) bfk( a]) bfk( g) bfk( c4) | bfk8[( a) a( g]) g( fb) g( a4) |
  a8[( g) g( fb]) fb( efb) fb( g4) | g8[( fb) fb( efb]) efb( d) d( c4) |
  bfc8[( c d efb]) c4 g'8[( fb efb]) |
  d4.( c8) c( bfc) bfc4( fb'8)\stopTextSpan
}

gelGidelim = \relative c' {
  % Source page 7
  g''8-. r fb\noBeam g\noBeam g4 g8( fb) |
  % Source page 8
  efb( d) efb fb g[( fb efb d]) | c4 d8\noBeam efb\noBeam d[( c c bfc]) |
  bfc[( afk) afk( g]) g4. r8
}

sazIki = \relative c' {
  % Source page 8
  \SpanTextUp "(SAZ)" g''16(\startTextSpan f) f( e) e( d d f) |
  f( e) e( d) d( c c g') | g( f) f( e) e( d d f) | f( e) e( d) d( c) c( e) |
  f( e) e( d) f( e f e) | f( afk g f) e d c8 |
  f16( efb d c) bfc( afk) afk g | g8. c16 bfc( c d efb) |
  d( c) c( bfc) bfc( afk g afk) | bfc8.( afk16) bfc( c d efb) |
  d( c8 bfc16) bfc( afk) afk( g)\stopTextSpan
}

yineYol = \relative c' {
  % Source page 8
  g'4 efb'8[( d c]) | d( bfc) c4( g8) | c4 efb8[( d c]) | d( bfc) c4( g8) |
  c4 efb8[( d c]) | d( efb) fb[( g a]) | g( fb) efb( d) c | d( bfc) c4 r8 |
  g'4 g16( fb efb d efb8) | fb4 g16( fb efb d c8) |
  g'4 g16( fb efb d efb8) | fb4( g) r8 | g4 g16( fb efb d efb8) |
  fb4 g16( fb efb d a'8) | g( fb) efb[( d c]) |
  d( bfc) c4 r8 \bar "||" e\noBeam f\noBeam g g4 |
  g8\noBeam g\noBeam a g[( f]) | g4 a8( g) f | g4 c8( bfk16 a g8) |
  g4 g8[ fb!( efb!]) | fb16( g a bfk) c8( bfk!16 a g8) |
  g( fb) efb[( d) c] | d( efb) d16( c bfc afk g8) | g4 efb'8 d[( c]) |
  d( bfc) c4 r8 | \SpanTextUp "(SAZ)" g4\startTextSpan c( d8) |
  e( f) g4( a8) | g( f) e4( d8) | d( c) bfc[( a bfc]) | g4 c( d8) |
  e( f) g4( a8) | g( f) e4( d8) | d( bfc) c4\stopTextSpan r8 |
  fb!\noBeam g\noBeam a a4 | a8\noBeam bfc\noBeam c( bfc) a |
  g( f) e e[( d]) | d\noBeam c\noBeam efb!( d) c |
  c( bfc) d16( c bfc8) bfc16( a) |
  a4 \SpanTextUp "(SAZ)" efb'8[(\startTextSpan d c]) | bfc( c) d( efb fb) |
  g4 g16( fb efb d c8) | c( bfc) bfc[( a g]) | a4 efb'8[( d c]) |
  bfc( c) d[( efb fb]) | g4 g16( fb efb d c8) | c( bfc) bfc[( a g]) |
  a( g) a[( bfc c]) | d( bfc) c[( \slashedGrace d c bfc]) |
  a( g) a[( bfc c]) | d( bfc) c4 r8 | a(\p g) a[( bfc c]) |
  d( bfc) c[( \slashedGrace d c bfc]) | a( g) a[( bfc c]) |
  d( bfc)\stopTextSpan c4.~\mf | c4~ c4. | c8\noBeam c\noBeam c c4 |
  c8\noBeam c\noBeam efb d[( c]) | c4 efb8\noBeam d\noBeam( c) | c4 g'4. |
  g8( fb) efb d[( c]) | d( efb) d16( c bfc afk g8) | g4 efb'8 d[( c]) |
  d( bfc) c4. | \SpanTextUp "(SAZ)" g'8(\startTextSpan f) e4( c8) |
  d( e) f[( g a]) | g( f) e4( c8) | d( bfc) c( bfc16 a) g8 |
  g'( f) e4( c8) | d( e) f[( g a]) | g( f) e4( c8) |
  d( c) c4\stopTextSpan r8 |
}

gelAyvazim = \relative c' {
  % Source page 9
  fb'8\noBeam g\noBeam a a4 | a8\noBeam bfc\noBeam c( bfc) a |
  g( f) e e[( d]) | d c e d[( c]) | c( bfc) bfc4( a8) |
  a4 \SpanTextUp "(SAZ)" c'8[(\startTextSpan bfk a]) | g( fb) efb[( d c]) |
  fb( g) c[( bfk a]) | g( fb g4) r8 | fb( g) c[( bfk a]) |
  g( fb) efb[( d c]) | g'( fb) efb[( d c]) | bfc( a) a4 r8 |
  a( g) a[( bfc c]) | d( bfc) c[( \slashedGrace d c bfc]) |
  a( g) a[( bfc c]) | d( bfc) c4 r8 | a( g) a[( bfc c]) |
  d( bfc) c4( bfc8) | a( g) a[( bfc c]) | d( bfc) c4\stopTextSpan r8 |
  e\noBeam f\noBeam g g4 | g8\noBeam g\noBeam a g[( f]) | g4 a8( g) f |
  g4 c8( bfk16 a g8) | g4 g8( fb) efb | fb16( g a bfc) c8( bfc16 a) g8 |
  g( fb) efb[( d) c] | d( efb) d16( c bfc afk g8) | g4 efb'8( d) c |
  d( bfc) c4. |
  \repeat volta 2 {
    \SpanTextUp "(SAZ)" g'4\startTextSpan g16( f e db e8) |
    fb!4 g16( fb efb! d) <<
      { \voiceTwo c8_\markup \tiny "1." \oneVoice } \new
      Voice { \voiceOne a'8^\markup \tiny "2." }
    >> |
  }
  \alternative {
    {
      g4 g16( f e db e8) | fb4( g) r8
    }
    {
      g8.( fb16) efb8[( d c]) | d( bfc) c4.\stopTextSpan
    }
  }
  fb8\noBeam g\noBeam a a4 | a8\noBeam bfc\noBeam c( bfc) a |
  g[( f) e] e[( d]) | d\noBeam c\noBeam efb d[( c]) | c( bfc) bfc4( a8) |
  a4 \SpanTextUp "(SAZ)" efb'8[(\startTextSpan d c]) |
  bfc( c) d[( efb fb]) | g4 g16( fb efb d c8) | c( bfc) bfc[( a g]) |
  a4 efb'8[( d c]) | bfc( c) d[( efb fb]) | g4 g16( fb efb d c8) |
  c( bfc) bfc[( a g]) | a( g) a[( bfc c]) |
  d( bfc) c[( \slashedGrace d c bfc]) | a( g) a[( bfc c]) | d( bfc) c4 r8 |
  a(\p g) a[( bfc c]) | d( bfc) c4( bfc8) | a( g) a[ bfc c] |
  d( bfc)\stopTextSpan c4.~ | c4~ c r8 | c\noBeam\mf c\noBeam c c4 |
  c8\noBeam c\noBeam efb( d) c | c4 efb8( d) c | c4 g'4. |
  g8( fb) efb d[( c]) | d( efb) d16( c bfc afk g8) | g4 efb'8( d) c |
  d( bfc) c4 r8 | \SpanTextUp "(SAZ)" c(\startTextSpan g) c4( d8) |
  e( c) d4( e8) | f( d) efb4( fb8) | g( fb \slashedGrace a g4) r8 |
  c,( g) c4( d8) | efb( c) d4( a'8) | g( fb) efb4( c8) |
  d( bfc c4)\stopTextSpan r8 | fb\noBeam g\noBeam a a4 |
  a8 bfc c bfc[( a]) | g( fb) efb efb[( d]) | d\noBeam c\noBeam efb( d) c |
  c( bfc) bfc( \slashedGrace c bfc a) | a4~ a4.
}

yineDeKaynadi = \relative c' {
  % Source page 9
  \repeat volta 2 {
    \SpanTextUp "(SAZ)" fb'16(\startTextSpan g a g a fb) g8. bfk16 a( g fb
    efb) |
    fb( g a g a fb)
  }
  \alternative {
    {
      g8 c,16-. c-. c8-. c-.
    }
    {
      g'2\stopTextSpan
    }
  }
  \bar "||"
  efb4 fb8 g4 a | g8 a8.[( g16])
  % Source page 10
  a( c bfc a) g8( fb) | efb4 fb8 d4 bfk'16( a g fb) |
  g4. a16( c) bfc( a) g( fb efb8) |
  a8.( g16) g( fb) fb8.( efb16) efb( d) d( c) | g'4.(~ g4~ g16 fb efb8) |
  efb4( d16 c~ c4.) r8 |
  \repeat volta 2 {
    \SpanTextUp "(SAZ)" bfc16(\startTextSpan c d c) d( bfc) c8.( g'16) fb( efb
    d c) |
    bfc( c d c) d( bfc)
  }
  \alternative {
    {
      c8 g16-. g-. g8-. g-.
    }
    {
      c8.( bfc16) a4\stopTextSpan
    }
  }
  g'8 a4 a a | efb8 efb8.[( d16]) efb( d) c( bfc) a4 |
  g' a8 bfk16( a g fb efb d) c( bfc) | c4( bfc8 bfc16 a bfc c bfc a g8) |
  g'4 efb8 efb4 efb | d8 efb8.[( d16]) efb( d) c( bfc) a4 |
  g' a8 bfk16( a g fb efb d) c( bfc) | c4( bfc8 bfc16 a bfc c bfc a g8 |
  a) r \SpanTextUp "(SAZ)" fb'16(\startTextSpan g) a8.( g16) fb( efb fb g) |
  a( bfc c a) bfc( g) a( bfc a g) fb( efb fb g) |
  a( bfc c a) bfc( g) a4 d,16( efb fb g) |
  a( bfc c a) bfc( g) a( bfc a g) fb( efb fb g) |
  a( bfc c a) bfc( g) c4~ c | bfk~ bfk8 bfk!16( a g fb) g4~ | g~ g8~ g4~ g |
  \repeat volta 2 {
    fb16( g a g a fb) g8.( bfk16) a( g fb efb) | fb( g a g a fb)
  }
  \alternative {
    {
      g8 c,16-. c-. c8-. c-.
    }
    {
      g'2\stopTextSpan
    }
  }
  \bar "||"
  efb4 fb8 g4 a | g8 a8.[( g16]) a( c bfc a g8 fb) |
  efb4 fb8 d4 bfk'16( a g fb) | g4. a16( c) bfc( a) g( fb efb8) |
  a8.( g16) g( fb) fb8.( efb!16) efb( d) d( c) | g'4.(~ g4~ g16 fb efb8 |
  efb4 d16 c c4~ c) |
  \repeat volta 2 {
    \SpanTextUp "(SAZ)" f\startTextSpan f16-. f-. f8. efb16 f efb f8 |
    e4 e16-. e-. e8 e16( d) e( d c8) |
  }
  \alternative {
    {
      bfc16( c d c) d( bfc) c4 r
    }
    {
      bfc16( c d c) d( bfc) c8.( g'16) fb( a g8)
    }
  }
  bfc,16( c d c) d( bfc) c8.( bfc16) a4\stopTextSpan | g'8 a4 a a |
  efb8 efb8.[( d16]) efb( d) c( bfc) a4 |
  g' a8 bfc16( a g fb efb d) c( bfc) | c4( bfc8 bfc16 a bfc c bfc a g8) |
  g'4 efb8 efb4 efb | d8 efb8.[( d16]) efb( d) c( bfc) a4 |
  g' a8 bfk16( a g fb efb d) c( bfc) | c4( bfc8 bfc16 a bfc c bfc a g8)
}

agirlamaSon = \relative c' {
  \mark \markup \small "(AĞIRLAMA)"
  % Source page 10
  a'8 r r c16( bfc) a( bfc a g) a16.( bfc32 c16 a) bfc( g) |
  \repeat volta 2 {
    a4 fb'16( efb d c) bfc( a bfc g) a( bfc c a) bfc( g)
  }
  \repeat volta 2 {
    a8 r g16( a bfc c) d( efb d c) d( efb fb d) efb( c) |
    d8 r g,16( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) } bfc(
    g)
  }
  \repeat volta 2 {
    a8 r efb'16( d efb c) efb( d efb c) d( efb fb d) efb( c) |
    d8 r g,16( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) } bfc(
    g)
  }
  \repeat volta 2 {
    a8 r g16( a bfc c) d( efb fb g) a( bfc a g) fb( efb) |
    d( efb d c) bfc( a bfc c) d( efb d c) bfc8 \TripletSixteen { c16( bfc a) }
    bfc( g)
  }
  \repeat volta 2 {
    a8.( g'16) fb( efb d c) bfc( a bfc g) a( bfc c a) bfc( g)
  }
  a4~ a r r r8_\markup \small "(SON)"
}

BarlinesForm = {
  % agirlama
  \repeat unfold 9 { \AksakBars }
  % bulbulKondu
  \repeat unfold 29 { \AksakBars }
  % ikimiziDa
  \repeat unfold 29 { \AksakBars }
  % gelDerim
  \repeat unfold 27 { \AksakBars }
  s2.
  \repeat unfold 5 { \AksakBars }
  % uzakdanGecer
  \repeat unfold 14 { \AksakBars }
  s2 \bar "!" \noBreak \grace s8 s8*5
  \repeat unfold 10 { \AksakBars }
  % yuruDilber
  \repeat unfold 68 { s2 }
  % araNagme
  s8*5
  \repeat unfold 21 { \AksakBars }
  % benliyiAldim
  \repeat unfold 30 { \AksakBars }
  % birinciCik
  \repeat unfold 26 { \AksakBars }
  % elemCekme
  \repeat unfold 26 { \AksakBars }
  s2.
  % yabandanGeldim
  \repeat unfold 17 { s1 }
  % aleylim
  \repeat unfold 4 { \AksakBars }
  % cobanoglu
  \repeat unfold 4 { s1 }
  % sazBir
  \repeat unfold 11 { s2 }
  % yabaninYolari
  \repeat unfold 9 { s1 }
  % sevdaCeken
  \repeat unfold 10 { \AksakBars }
  % gelGidelim
  \repeat unfold 4 { s1 }
  % sazIki
  \repeat unfold 11 { s2 }
  % yineYol
  \repeat unfold 72 { s8*5 }
  % gelAyvazim
  \repeat unfold 81 { s8*5 }
  % yineDeKaynadi
  \repeat unfold 2 { \DevriHindiBars }
  s8*4
  \repeat unfold 9 { \DevriHindiBars }
  s8*4
  \repeat unfold 17 { \DevriHindiBars }
  s8*4
  \repeat unfold 20 { \DevriHindiBars }
  % agirlamaSon
  \repeat unfold 10 { \AksakBars }
}

% Where each line ends, chosen to follow the verses and repeats
TheBreaks = {
  % agirlama
  \repeat unfold 3 { s8*9*2 \break }
  s8*9*3 \break
  % bulbulKondu
  s8*9*4 \break
  \repeat unfold 7 { s8*9*3 \break }
  \repeat unfold 2 { s8*9*2 \break }
  % ikimiziDa
  s8*9*4 \break
  \repeat unfold 7 { s8*9*3 \break }
  \repeat unfold 2 { s8*9*2 \break }
  % gelDerim
  s8*9*2 \break
  s8*9*3 \break
  s8*9*2 \break
  \repeat unfold 2 { s8*9*3 \break }
  \repeat unfold 2 { s8*9*4 \break }
  s8*9*3 \break
  s8*9*3 s8*6 \break
  s8*9*3 \break
  s8*9*2 \break
  % uzakdanGecer
  s8*9*2 \break
  \repeat unfold 4 { s8*9*3 \break }
  s8*9*4 \break
  s8*9*3 \break
  s8*9*4 \break
  % yuruDilber
  \repeat unfold 2 { s8*4*8 \break }
  s8*4*7 \break
  s8*4*8 \break
  s8*4*7 \break
  \repeat unfold 3 { s8*4*8 \break }
  s8*4*6 \break
  % araNagme
  s8*5 s8*9*3 \break
  \repeat unfold 6 { s8*9*3 \break }
  % benliyiAldim
  \repeat unfold 2 { s8*9*3 \break }
  s8*9*4 \break
  s8*9*3 \break
  s8*9*4 \break
  \repeat unfold 2 { s8*9*3 \break }
  s8*9*4 \break
  s8*9*3 \break
  % birinciCik
  \repeat unfold 2 { s8*9*3 \break }
  s8*9*4 \break
  s8*9*3 \break
  s8*9*4 \break
  \repeat unfold 3 { s8*9*3 \break }
  % elemCekme
  \repeat unfold 4 { s8*9*4 \break }
  s8*9*3 \break
  s8*9*4 \break
  s8*9*3 s8*6 \break
  % yabandanGeldim
  s8*8*4 \break
  \repeat unfold 3 { s8*8*3 \break }
  s8*8*4 \break
  % aleylim
  s8*9*4 \break
  s8*8*4 \break
  s8*4*6 \break
  s8*4*5 \break
  s8*8*4 \break
  s8*8*3 \break
  s8*8*2 s8*9 \break
  s8*9*4 \break
  s8*9*3 \break
  s8*9*2 s8*8 \break
  s8*8*3 s8*4 \break
  \repeat unfold 2 { s8*4*5 \break }
  % yineYol
  \repeat unfold 3 { s8*5*6 \break }
  s8*5*5 \break
  \repeat unfold 2 { s8*5*6 \break }
  s8*5*5 \break
  s8*5*6 \break
  s8*5*5 \break
  s8*5*6 \break
  \repeat unfold 3 { s8*5*5 \break }
  % gelAyvazim
  s8*5*6 \break
  \repeat unfold 2 { s8*5*5 \break }
  s8*5*6 \break
  \repeat unfold 2 { s8*5*5 \break }
  s8*5*6 \break
  s8*5*5 \break
  s8*5*6 \break
  s8*5*5 \break
  s8*5*6 \break
  \repeat unfold 2 { s8*5*5 \break }
  s8*5*6 \break
  s8*5*5 \break
  % yineDeKaynadi
  s8*7*2 s8*4 \break
  \repeat unfold 2 { s8*7*4 \break }
  s8*7 s8*4 s8*7*2 \break
  \repeat unfold 2 { s8*7*4 \break }
  s8*7*3 \break
  s8*7*4 s8*4 \break
  \repeat unfold 5 { s8*7*4 \break }
  % agirlamaSon
  \repeat unfold 2 { s8*9*2 \break }
  s8*9*3 \break
  s8*9*3
}

MelodyForm = {
  \Aksak
  \key a \karcigar
  \agirlama \SectionBreak
  \bulbulKondu \SectionBreak
  \ikimiziDa \SectionBreak
  \gelDerim \SectionBreak
  \uzakdanGecer \bar "||" \SectionBreak
  \NimSofyan
  \yuruDilber \bar "||" \SectionBreak
  \Aksak
  \araNagme \SectionBreak
  \benliyiAldim \bar "||" \SectionBreak
  \birinciCik \SectionBreak
  \elemCekme \bar "||" \SectionBreak
  \Sofyan
  \yabandanGeldim \bar "||" \SectionBreak
  \Aksak
  \aleylim \bar "||"
  \Sofyan
  \cobanoglu \bar "||"
  \NimSofyan
  \sazBir \bar "||"
  \Sofyan
  \yabaninYolari \bar "||"
  \Aksak
  \sevdaCeken \bar "||"
  \Sofyan
  \gelGidelim \bar "||"
  \NimSofyan
  \sazIki \bar "||" \SectionBreak
  \TurkAksagi
  \yineYol \SectionBreak
  \gelAyvazim \bar ".|:-||" \SectionBreak
  \DevriHindi
  \yineDeKaynadi \bar "||" \SectionBreak
  \Aksak
  \agirlamaSon \bar "|."
}

LyricsOne={
  \new Lyrics \lyricsto "MelodyForm" {
    % bulbulKondu
    \MySkip #50 Bül -- bül ol -- sam ko -- na -- da bil -- _ sem dal -- le -- re
    Bül -- bül ol -- sam ko -- na -- da bil -- _ sem dal -- le -- re A -- kan da
    çeş -- mim ya -- şı da dön -- dü sel -- le -- re A -- kan çeş -- mim ya --
    şı da dön -- dü sel -- le -- re A -- lam da se -- ni ka -- çam da gur -- bet
    el -- le -- re A -- lam da se -- ni ka -- çam da gur -- _ bet el -- le -- re
    İn -- sa -- fa gel be -- hey za -- lim in -- sa -- fa müp -- te -- lâ -- yım
    o kaş -- la -- rı ke -- ma -- na
    % ikimiziDa
    \MySkip #26 İ -- ki -- mi -- zi bir o -- da -- _ ya _ koy -- sa -- lar İ --
    ki -- mi -- zi bir o -- da -- _ ya koy -- sa -- lar Üs -- tü -- mü -- ze al
    -- tın ki -- lit vur -- sa -- lar Üs -- tü -- mü -- ze al -- tın ki -- lit
    vur -- sa -- lar Be -- ni de sa -- na se -- ni de ba -- na ver -- se -- ler
    Be -- ni de sa -- na se -- ni de ba -- na ver -- se -- ler İn -- sa -- fa
    gel be -- hey de za -- lim in -- sa -- fa müp -- te -- lâ -- yım o kaş -- la
    -- rı ke -- ma -- ne
    % gelDerim
    \MySkip #27 Gel de -- rim gel mey ya -- nı -- ma _ Ce -- fâ -- lar e -- _
    der ca -- _ nı -- ma a -- man a -- man \MySkip #16 Ö -- lü -- rüm gir -- me
    ka -- nı -- ma Ö -- lü -- rüm gir -- me ka -- nı -- _ ma yar me -- le -- ğim
    a -- _ man \MySkip #24 Ben kan ağ -- la -- rım ağ -- la -- rım ka -- re --
    ler bağ -- la -- rım bağ -- la -- rım ta -- bi -- bim -- sin ya -- nar ağ --
    la -- _ rım
    % uzakdanGecer
    \MySkip #27 U -- zak -- dan geç -- me gö -- rür -- ler _ Ka -- re -- ler giy
    -- me bi -- _ lir -- ler a -- _ man a -- man \MySkip #19 Se -- ni e -- lim
    -- den a -- lır -- lar Se -- ni e -- lim -- den a -- lır -- _ lar yar me --
    le -- ğim a -- _ man \MySkip #11 Ben kan ağ -- la -- rım ağ -- la -- rım ka
    -- re -- ler bağ -- la -- rım bağ -- la -- rım ta -- bi -- bim -- sin ya --
    nar ağ -- la --
    % yuruDilber
    _ rım \MySkip #9 Yü -- rü dil -- ber yü -- rü sa -- çın sü -- rün -- sün a
    -- man \MySkip #10 Kal -- dır ni -- ka -- bı -- nı yü -- zün gö -- rün --
    sün a -- man \MySkip #8 Ev -- vel be -- nim i -- din şim -- di ki -- min --
    sin yar a -- man \MySkip #15 Â -- kı -- bet bu hâ -- le dü -- şür -- dün be
    -- ni yar a --
    % araNagme
    man
    % benliyiAldim
    \MySkip #67 Ben -- li -- yi al -- dım ka -- çak -- dan ben -- li -- yi al --
    dım ka -- çak -- dan Gö -- rün -- mez ol -- du sa -- çak -- dan _ Ar -- zum
    al -- ma -- dım kö -- çek -- den ben -- li O -- lur ben -- li \MySkip #2 Ol
    -- maz ben -- li \MySkip #5 Ni -- çin ol -- maz El -- ler kı -- na -- lı göz
    -- ler sür -- me -- li ne -- re -- de bul -- ma -- lı sa -- tın al -- ma --
    lı ben -- li ah gel sür -- me -- li gel
    % birinciCik
    \MySkip #27 Bi -- rin -- ce -- cik tü -- tün tü -- ter bi -- rin -- ce --
    cik tü -- tün tü -- ter Gül -- da -- _ da bül -- bül ö -- ter _ Be -- nim yâ
    -- rim ba -- na ye -- ter ben -- li O -- lur ben -- li \MySkip #2 Ol -- maz
    ben -- li \MySkip #5 Ni -- çin ol -- maz El -- ler kı -- na -- lı göz -- ler
    sür -- me -- li ne -- re -- de bul -- ma -- lı sa -- tın al -- ma -- lı ben
    -- li ah gel sür -- me -- li Gel
    % elemCekme
    \MySkip #17 E -- lem _ çek -- me gö -- nül böy -- le ka -- lın -- maz ah
    \MySkip #2 e -- lem \MySkip #2 Tek ba -- şın sağ ol -- sun yar mı bu -- lun
    -- maz ey tek ba -- şın sağ ol -- sun yar mı bu -- lun -- maz \MySkip #5 Kul
    ol -- dum ka -- pın -- da kad -- rim bi -- lin -- mez ah \MySkip #2 kul ol
    \MySkip #2 İş -- te gi -- di -- yo -- rum şur -- da nem kal -- dı ah Kar --
    şı -- ki dağ -- lar -- da bir da -- nem kal -- dı vay
    % yabandanGeldim
    \MySkip #21 Ya -- ban -- dan gel -- dim ya -- ban -- dan a -- man \MySkip
    #10 Ha -- be -- rin al -- dın ço -- ban -- dan A -- la -- yım se -- ni ba --
    ban -- dan
    % aleylim
    A -- ley -- lim
    % cobanoglu
    \MySkip #12 Gel gi -- de -- lim Ço -- ban _ oğ -- lu a -- ley -- lim _ a --
    _ man
    % yabaninYolari
    \MySkip #26 Ya -- ba -- nın yol -- la -- rı di -- ken a -- man \MySkip #11
    Ay -- rı -- lık -- dır be -- lim _ bü -- ken fe -- lâh ol -- maz
    % sevdaCeken
    Sev -- dâ çe -- ken A -- ley -- lim
    % gelGidelim
    \MySkip #28 Gel gi -- de -- lim Ço -- ban _ oğ -- lu a -- ley -- lim a -- _
    man
    % yineYol
    \MySkip #67 Yi -- ne yol ver -- me -- di A -- cem dağ -- la -- rı hey hey
    dağ -- la -- rı a -- man dağ -- la -- rı a -- man dağ -- la -- rı yar yar
    \MySkip #16 Göz -- le -- rim -- den e -- şim e -- şim ağ -- la -- rım kö --
    len o -- lam sız -- la -- _ rım \MySkip #30 Of Sen -- siz dün -- yâ ba -- na
    ha -- ram ney -- le -- rim yar yar ney -- le -- yim a -- man ney -- le --
    yim gel gel
    % gelAyvazim
    \MySkip #17 Gel Ay -- va -- zım do -- la -- na -- lım dağ -- la -- rı kö --
    len o -- lam çöl -- le -- ri \MySkip #30 Gel gi -- de -- lim Ka -- ra -- ma
    -- na yo -- ku -- şa hey hey yo -- ku -- şa a -- man _ yo -- ku -- şa a --
    man yo -- ku -- şa vay vay \MySkip #12 Ak ger -- da -- na si -- yah per --
    çem ya -- kı -- şa kö -- len o -- lam ya -- kı -- şa \MySkip #32 Of Mâ -- il
    ol -- dum o sen -- de -- ki ba -- kı -- şa yar yar ba -- kı -- şa a -- man
    ba -- kı -- şa hey hey \MySkip #14 Gel Ay -- va -- zım do -- la -- na -- lım
    dağ -- la -- rı kö -- len o -- lam çöl -- le -- ri
    % yineDeKaynadi
    \MySkip #11 Yi -- ne de kay -- na -- dı coş -- tu dağ -- la -- rın ta -- şı
    a -- ba -- bam dağ -- la -- rın ta -- şı hey hey \MySkip #13 A -- kıt -- tım
    gö -- züm -- den a -- ba -- bam kan i -- le ya -- şı a -- kıt -- tım gö --
    züm -- den a -- ba -- bam kan i -- le ya -- şı \MySkip #31 A -- lın -- ca
    şiş -- ha -- ne -- yi seğ -- men -- ler ba -- şı a -- ba -- bam seğ -- men
    -- ler ba -- şı hey \MySkip #25 Bi -- ze mes -- ken ol -- du a -- ba -- bam
    U -- rum el -- le -- ri ar -- pa -- lık -- tır bi -- ze a -- ba -- bam ser
    -- vi köy -- le -- ri
  }
}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markuplist {
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Bülbül olsam kona da bilsem dallere"
      "Akan da çeşmim yaşı da döndü sellere"
      "Alam da seni kaçam da gurbet ellere"
      "İnsafa gel behey zalim insafa"
      "Müptelâyım o kaşları kemana"
      \vspace #1
    }
    \column {
      "İkimizi bir odaya koysalar"
      "Üstümüze altın kilit vursalar"
      "Beni de sana seni de bana verseler"
      "İnsafa gel behey de zalim insafa"
      "Müptelâyım o kaşları kemane"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Gel derim gel mey yanıma"
      "Cefâlar eder canıma aman aman"
      "Ölürüm girme kanıma yar meleğim aman"
      "Ben kan ağlarım, kareler bağlarım"
      "Tabibimsin yanar ağlarım"
      \vspace #1
    }
    \column {
      "Uzakdan geçme görürler"
      "Kareler giyme bilirler aman aman"
      "Seni elimden alırlar yar meleğim aman"
      "Ben kan ağlarım, kareler bağlarım"
      "Tabibimsin yanar ağlarım"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Yürü dilber yürü saçın sürünsün aman"
      "Kaldır nikabını yüzün görünsün aman"
      "Evvel benim idin şimdi kiminsin yar aman"
      "Âkıbet bu hâle düşürdün beni yar aman"
      \vspace #1
    }
    \column {
      "Benliyi aldım kaçakdan"
      "Görünmez oldu saçakdan"
      "Arzum almadım köçekden benli"
      "Olur benli, olmaz benli, niçin olmaz"
      "Eller kınalı, gözler sürmeli"
      "Nerede bulmalı, satın almalı"
      "Benli ah gel sürmeli gel"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Birincecik tütün tüter"
      "Gülda da bülbül öter"
      "Benim yârim bana yeter benli"
      "Olur benli, olmaz benli, niçin olmaz"
      "Eller kınalı, gözler sürmeli"
      "Nerede bulmalı, satın almalı"
      "Benli ah gel sürmeli gel"
      \vspace #1
    }
    \column {
      "Elem çekme gönül böyle kalınmaz ah"
      "Tek başın sağ olsun yar mı bulunmaz ey"
      "Kul oldum kapında kadrim bilinmez ah"
      "İşte gidiyorum şurda nem kaldı ah"
      "Karşıki dağlarda bir danem kaldı vay"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Yabandan geldim yabandan aman"
      "Haberin aldın çobandan"
      "Alayım seni babandan aleylim"
      "Gel gidelim Çoban oğlu aleylim aman"
      \vspace #1
    }
    \column {
      "Yabanın yolları diken aman"
      "Ayrılıkdır belim büken"
      "Felâh olmaz sevdâ çeken aleylim"
      "Gel gidelim Çoban oğlu aleylim aman"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Yine yol vermedi Acem dağları"
      "Gözlerimden eşim eşim ağlarım"
      "Sensiz dünyâ bana haram neylerim"
      "Gel Ayvazım dolanalım dağları"
      "Kölen olam çölleri"
      \vspace #1
    }
    \column {
      "Gel gidelim Karaman'a yokuşa"
      "Ak gerdana siyah perçem yakışa"
      "Mâil oldum o sendeki bakışa"
      "Gel Ayvazım dolanalım dağları"
      "Kölen olam çölleri"
      \vspace #1
    }
  }
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Yine de kaynadı coştu dağların taşı"
      "Ababam dağların taşı hey hey"
      "Akıttım gözümden ababam kan ile yaşı"
      \vspace #1
    }
    \column {
      "Alınca şişhaneyi seğmenler başı"
      "Ababam seğmenler başı hey"
      "Bize mesken oldu ababam Urum elleri"
      "Arpalıktır bize ababam servi köyleri"
      \vspace #1
    }
  }
}

usulcreate = {
  %\aksakPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KarcigarText \KocekTakimiText}
  titleLC = \markup {\KarcigarTextLC \KocekTakimiTextLC}
  formUC = \KocekTakimiText
  formLC = \KocekTakimiTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \Anonim}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakText}
  tempopiece = \markup {""}
  musicsource = \markup {"Radyo Külliyâtından"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 23, 2026"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  %system-system-spacing.padding = #1 % default
  %system-system-spacing.basic-distance = #12 % default
  system-system-spacing.basic-distance = #14
  score-system-spacing =
  #'((basic-distance . 12)
     (minimum-distance . 6)
     (padding . 1)
     (stretchability . 12))%}
}

\book {
  \score {
    <<
      \new Staff <<
        \new Voice = "BarlinesForm" <<
          \BarlinesForm
        >>
        \new Voice = "BreaksForm" <<
          \TheBreaks
        >>
        \new Voice = "MelodyForm" \transpose d d <<
          \StaffOverides \MelodyForm
        >>
        \LyricsOne \LyricsTwo \LyricsThree
      >>
      %\new DrumStaff << \kudumstaff \UsulForm >>
    >>
    \layout {
      ragged-right=##f
      \context { \Score \remove "Bar_number_engraver" }
      \context {
        \Lyrics
        \override LyricText.font-size = #-0.5
        \override LyricSpace.minimum-distance = #0.9
        \override LyricHyphen.minimum-distance = #0.6
      }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

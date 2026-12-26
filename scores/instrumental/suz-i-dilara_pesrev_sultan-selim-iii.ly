\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn

sectionOne = \relative c'' {
  % Source page 1
  \repeat volta 2 {
    g8 fk g a g4 a8 b |
    a8 fk g4 b8 c b4 |
    c8 d c4 d8 e d4 |
    \tuplet 3/2 { g8 f e } \tuplet 3/2 { d8 c b } a4 e'8 d |
    e4 f8 g f e4 f8 |
    e8 d4-> e8 d c4-> d8 |
    c4 b \slashedGrace e8 d8 c d e |
    d4 e a, e'8( d) |
    e4 f8 g f e4 f8 |
    f16( e d c) d4 e8( fk) g( a) |
    f8( g) e( f) d( f) e-. d-. |
    c8 b a g a4 e'8( d) |
    e4 f8 g f e4-> f8 |
    e8 d c4 d8( f) e-. d-. |
    c8( e) d-. c-. b d c b |
    a8( c) b-. a-. \slashedGrace a8 g8 fk g a |
    g4 a8 bfk c d4 c8 |
    bfk8( a) g-. bfk-. a g fk g |
    fk8 g a b g r c4 |
    b8( c) a( b) g( a) fk( g) |
  }
  \alternative {
    { e8 fk d4 g8 r a4 | }
    { a16 g fk g a4 \slashedGrace a8 g8 a g fk | }
  }
}

sectionTwo = \relative c'' {
  \repeat volta 2 {
    g8 r a2~ a4 |
    bfk2~ bfk8 a bfk-. c-. |
    \slashedGrace c8 b8( a) g-. a-. g b a g |
    f8 e d c d4 a'8 g |
    a4 b c8( d) b-. c-. |
    d2 c4 d8 c |
    bfk4 \slashedGrace d8 c8 bfk a4 bfk8 a |
    g4 fk g2 |
    a8 bfk a bfk cb d4-> cb8 |
    bfk8 a g4 a8 r c r |
    b8( c) a-. b-. g( a) fk-. g-. |
    e8 fk d2 a'8 bfk |
    a4 bfk cb8( d) bfk-. cb-. |
    d2 e8( fk) e-. d-. |
    c8( bfk) c-. d-. e( fk) e-. d-. |
    cb8 bfk a2 e'8 d |
    e4 fk8 g fk e4-> fk8 |
    e8( d) c4-. d8( f) e-. d-. |
    c8( e) d-. c-. b( d) c-. b-. |
    a8( c) b-. a-. \slashedGrace a8 g8( fk) g-. a-. |
    g4 a8 bfk cb d4-> cb8 |
    bfk8( a) g-. bfk-. a( g) fk-. g-. |
  }
  \alternative {
    { fk8 g a b g r a r | }
    {
      fk8 g a b g r a r \bar "||"
      % Half a bar in the source, leading into the next section
      \set Timing.measureLength = #1/2
      g8[ g' fk a] |
    }
  }
}

sectionThree = \relative c'' {
  \set Timing.measureLength = #1
  \repeat volta 2 {
    g'2 fk |
    g8( fk) g-. a-. g( a) g-. fk-. |
    e8 f e d e4 fk |
    g8 a g fk g4 a~ |
    a4 fk8 g fk4 g |
    a2 bfk |
    bfk8 a bfk c bfk a g a |
    g8 bfk a g f e d cb |
    % Three beats in the source
    \set Timing.measureLength = #3/4
    d4 a'8 g bfk c |
    \set Timing.measureLength = #1
    bfk8 a4-> bfk8 a g4-> a8 |
    g8 f4 g8 f4 e |
    f8 e f g f a g4 |
    r4 e8 f e4 f |
    g2 a |
    g4 a8 g f4 g8 f |
    e8( f) e( g) f2 |
    r4 fk8 e fk4 a8 g |
    g8 a g fk fk g fk e |
    % Three beats in the source
    \set Timing.measureLength = #3/4
    \tuplet 3/2 { e16([ f e) } d8-.] \slashedGrace f8 g4~ g8. f16 |
    \set Timing.measureLength = #1
    efk8 d c b \slashedGrace d8 c8[ b] c[ d] |
    c8 e d4 r b8 c |
    b4 c d2 |
    e2 f8 a g f |
    e8 g f e d f e d |
    % Source page 2
    c8 b a g a4 e'8 d |
    e4 f8 g f e4 f8 |
    e8 d c4 d8( f) e-. d-. |
    c8( e) d-. c-. b( d) c-. b-. |
    a8( c) b-. a-. \slashedGrace a8 g8 fk g a |
    g4 a8 bfk cb d4 cb8 |
    bfk8.[ a16] g8[ bfk] a g fk g |
  }
  \alternative {
    { fk8 g a b g g' fk a | }
    {
      bfk,8.[ a16] g8[ bfk] a g fk g |
      g4 r g c8 b |
    }
  }
}

sectionFour = \relative c'' {
  \bar ".|:-||"
  c4 dfk c2 |
  bfc2 c8 dfk e f |
  e8 dfk c dfk c bfc a bfc |
  c8 dfk c bfc a bfc c4 |
  r4 a8 g a4 bfc |
  c8 dfk bfc c dfk2 |
  e8 g f e dfk c bfc dfk |
  c8 bfc c dfk c4 d8 e |
  d8 c bfc c bfc4 c |
  d8 e cb d e2 |
  d8( f) e-. d-. c( e) d-. c-. |
  b8 d c b a b g4 |
  a8( b) c-. d-. b( c) a( b) |
  g8 a fk g e fk d4 |
  e4~ e8[ fk] e[ fk] d4 |
  r4 e8 fk g4 fk |
  g8( a) fk( g) a( b) g( a) |
  b8( c) a( b) c( d) b( c) |
  d8( e) cb( d) \tuplet 3/2 { e8([ f e)] } \tuplet 3/2 { d8[ cb b] } |
  a4 e'8 d e4 f8 g |
  f8 e4-> f8 f16( e d cb) d4 |
  e8( fk) g( a) fk( g) e( f) |
  d8 fk e d c[ b] e16([ d c b)] |
  a4 e'8 d e4 f8 g |
  f8 e4-> f8 e4 d8 c |
  d8( f) e-. d-. b( d) c-. b-. |
  a8( c) b-. a-. g( fk) g-. a-. |
  g4 a8 bfk cb d4-> cb8 |
  bfk8.[ a16] g8[ bfk] a g fk g |
  fk8 g a b g4 r-\tweak self-alignment-X #RIGHT _\markup \italic "D.C." |
  \textEndMark \markup \musicglyph "scripts.ufermata"
  \tweak direction #DOWN \textEndMark \markup \musicglyph "scripts.dfermata"
  \bar "||"
}

BarlinesForm = { }

TheBreaks = {
  % sectionOne
  \repeat unfold 4 { s1*4 \break }
  \repeat unfold 2 { s1*3 \break }
  % sectionTwo
  \repeat unfold 5 { s1*4 \break }
  s1*4 s2 \break
  % sectionThree
  s1*4 \break
  s1*4 \break
  s2. s1*3 \break
  s1*4 \break
  s1*2 s2. s1 \break
  s1*4 \break
  s1*4 \break
  s1*3 \break
  s1*3 \break
  % sectionFour
  \repeat unfold 6 { s1*4 \break }
  \repeat unfold 2 { s1*3 \break }
}

MelodyForm = {
  \time 4/4
  \key g \suzidilara
  \sectionOne \SectionBreak
  \sectionTwo \SectionBreak
  \sectionThree \SectionBreak
  \sectionFour
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\SuzidilaraText \PesrevText}
  titleLC = \markup {\SuzidilaraTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {"(Σουζτιλαράκη. Πιστρέφη.)"}
  composername = \SultanSelimIII
  composerdate = \SultanSelimIIIDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {""}
  tempopiece = \markup {""}
  musicsource = \markup {"Kereakoglow Collection, Book I, pp. 31–32"}
  scribe = "Konstantinos Nikolaou Kereakoglow (1888–1974)"
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 26, 2026"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  system-system-spacing.basic-distance = #12
  max-systems-per-page = 10
}

\book {
  \score {
    <<
      \new Staff <<
        \new Voice = "BarlinesForm" \BarlinesForm
        \new Voice = "BreaksForm" \TheBreaks
        \new Voice = "MelodyForm" <<
          \StaffOverides
          \MelodyForm
        >>
      >>
    >>
    \layout {
    }
  }
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

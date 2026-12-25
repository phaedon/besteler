\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

HaneOne = \relative c' {
  % Source page 23
  \mark \markup {"I." \HaneText}
  g'4 a | a4 \tuplet 3/2 {bfc8( a bfc)} | a8[ g16( a)] g8[ fb] | g2~ |
  g8[ c bfc d] | c8[ bfc] a16( gb a bfc) | a8[( g) fb( e)] | d2~ |
  d8 r g( a) | bfc4 d8[ c16( d)] | c8[ bfc16( c)] bfc8[ a16( bfc)] | a2~ |
  a8 r a[ bfc16( c)] | bfc8[ a16( bfc)] a8[ g16( a)] | g8[ fb] g4~ | g8[ a bfc c] |
  d16( c) bfc-. c-. d4~ | d4 bfc8( c) | d4 e | e8[ \grace g8 f] e[ d] |
  c16[( bfc) a8-.] bfc[ c] | bfc4 a8 bfc | c4 d8 e | \appoggiatura f8 e8[( d) c( bfc)] |
  \appoggiatura d8 c8. bfc16 a4~ | a4 g8 a | bfc4 c8 d( | bfc8.) a16 g4 |
  g8[ \appoggiatura f'8 e d d] | d16( e) d-. c-. c( d) c-. bfc-. | d8[ c] \appoggiatura d8 c[ bfc16 a] |
}

HaneOneFirstEnding = \relative c' {
  a'2 |
}

HaneOneSecondEnding = \relative c' {
  a'8[ a'16( g)] g f f e |
}

Teslim = \relative c' {
  \mark \markup {"Teslim"}
  f'2~ | f4. g16( f) | e4. f16( e) | d8[ c16( d)] c8[ bfc] |
  bfc16( c) bfc-. a-. a4 | a8[ \grace g'8 f] e[ d16( e)] | bfc8[ c] \grace g'8 f16 e d e | d2 |
  \grace f8 e4 c | \partial 4 c4 | d4 \grace f8 e8. d16 | c4 \appoggiatura g'8 f16( e) d-. e-. |
  d8 c4 bfc8 | bfc8[ a] \grace c8 bfc[ g] | a8[ g] e'16 d c d | c2 |
  g'2 | g8 a4 g8 | f16( g) f( e) d4 | e8 f4 e8 |
  e16 f e d c4 | d8[ e16( f)] e8[ d16( e)] | d8[ c16( d)] c8[ bfc] | \grace g'8 f16( e) d-. e-. d8[ c] |
  bfc4 a~ | a4 g8 a | bfc4 a8 bfc | bfc8[ \appoggiatura g'8 f e d] |
  d16 e d c c d c d | bfc8[ a] c[ bfc16( a)] |
}

TeslimFirstEnding = \relative c' {
  a'8[ a'16( g)] g f f e |
}

TeslimSecondEnding = \relative c' {
  a'2 | g4 d' |
}

HaneTwo = \relative c' {
  \mark \markup {"II." \HaneText}
  fb'4 d | fb16( efb) d-. efb-. d4 | c4 bfc | a8 g4. |
  c8 bfc4. | d4.( c8) | bfc4 a | r4 fb'8 g |
  g4 g16 a g fb | fb16( g) fb( efb) efb( fb) efb( d) | d16( f!) d( c) c( d) c( bfc) | r8 g'4 fb8 |
  fb8[ efb] \appoggiatura fb8 efb[ d] | d4. fb16( g) | a2~ | a16 g g fb g4 |
  g16 f! f e f4 | f16( e) e( d) e4 | e16( d) d( c) d4 | r8 c4 bfc8 |
  a8 g4 r8 | f'16( e) d( e) d8[ c] | bfc4 a | a4 g8 a |
  bfc4 c8 d | bfc8[ a] g4~ | g8 f'[ e d] | d16( e) d( c) c( d) c( bfc) |
  bfc8[ a] c[ bfc16( a)] |
}

HaneTwoFirstEnding = \relative c' {
  a'8[ a'16( g)] g f f e |
}

HaneTwoSecondEnding = \relative c' {
  \partial 4. a'4.-\MyRehearse #'(-2.0 . -2.0) "D.C." |
}

BarlinesForm = { }

TheBreaks = {
  % A line that starts with a grace note needs one here too
  % I. Hâne: 31 bars and two endings
  \repeat unfold 2 { s2*8 \break }
  s2*8 \break \grace s8
  s2*9 \break
  % Teslim: the tenth bar has only one beat
  s2*8 \break \grace s8
  s2 s4 s2*6 \break
  s2*8 \break
  s2*9 \pageBreak
  % II. Hâne
  \repeat unfold 3 { s2*8 \break }
}

MelodyForm = {
  \NimSofyan
  \key a \ussak
  \repeat volta 2 { \HaneOne }
  \alternative {
    { \HaneOneFirstEnding }
    { \HaneOneSecondEnding }
  }
  \repeat volta 2 { \Teslim }
  \alternative {
    { \TeslimFirstEnding }
    { \TeslimSecondEnding }
  }
  \HaneTwo
  \MyVolta \markup {\volta-number "1."}
  \HaneTwoFirstEnding \bar "||"
  \MyVoltaNext \markup {\volta-number "2."}
  \mark \markup {\musicglyph "scripts.segno"}
  \HaneTwoSecondEnding \MyVoltaOff \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = { }

MelodyFormMidi = { }

UsulFormMidi = { }

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\UssakText \PesrevText}
  titleLC = \markup {\UssakTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {"(Πιστρέφη ουσάκη)"}
  composername = \markup {\MuzikText \TanburiOsmanBey \TanburiOsmanBeyDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \HafifText}
  tempopiece = \markup {""}
  musicsource = \markup \column {
    "As transcribed by Konstantinos Nikolaou Kereakoglow"
    "Kereakoglow Collection, Book I, p. 23"
  }
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 25, 2026"}
}

\paper {
  ragged-last-bottom = ##t %t is default
  system-system-spacing.basic-distance = #14
  markup-system-spacing.padding = #2
  score-system-spacing =
  #'((basic-distance . 12)
     (minimum-distance . 6)
     (padding . 1)
     (stretchability . 12))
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
    >>
    \layout {
      ragged-right=##f
      \context { \Score \remove "Bar_number_engraver" }
      \context { \Lyrics \override LyricText.font-size = #-0.5 }
    }
  }
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

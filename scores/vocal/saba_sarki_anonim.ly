\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% The source is written a tone higher, with B as the tonic.
sectionOne = \relative c'' {
  % Source page 1
  \partial 4
  \repeat volta 2 {
    c8 dfb |
    \slashedGrace dfb8 c8[( dfb) c( bfc)] |
    c8[( dfb) e f] |
    \slashedGrace f8 e8[( dfb) c-. dfb-.] |
    c8. bfc16 \slashedGrace c8 bfc16( a) g8 |
    g8 a4 bfc8 |
    c8[( dfb) \slashedGrace dfb8 bfc8 \slashedGrace dfb8 c8] |
    a4 \slashedGrace a8 g8 fb16( g) |
    a4 c8 dfb |
    e4 f |
    g8[( a) g-. f-.] |
    e8[ \slashedGrace g8 f8 e( dfb)] |
    c4. dfb8 |
    c8.[( dfb16) c8-. bfc-.] |
    a8.[( g16) a8 bfc] |
    c8[( g) a bfc] |
    c4 r |
  }
}

sectionTwo = \relative c'' {
  \repeat volta 2 {
    c8[( dfb) \slashedGrace dfb8 c8( bfc)] |
    c8[( dfb) e-. \slashedGrace g8 f8] |
    \acciaccatura f8 e8[( dfb) c-. dfb-.] |
    c8. bfc16 \slashedGrace c8 bfc16( a) g8 |
    g8 a4 bfc8 |
    c8[( dfb) bfc-. c-.] |
    a4 \slashedGrace a8 g8 fb16( g) |
    a4 a8( bfc) |
    c8[ dfb \slashedGrace dfb8 c8 bfc] |
    a8 g4. |
    d'4 \tuplet 3/2 { c16[( bfc a)] } bfc16[ c] |
    bfc8.( d16) \slashedGrace e8 d8.( c16) |
    \slashedGrace d8 c8. bfc16 \slashedGrace c8 bfc8. a16 |
    a4 e' \bar "||"
    f4.-> r8 |
    a4 g16( f e dfb) |
    c4 g'32( a g f) e16( g) |
    f8. c16 dfb8 e16( g) |
    f4 r |
    c8[( dfb) c-. bfc-.] |
    c8[( dfb) e \slashedGrace g8 f8] |
    \slashedGrace f8 e8[( dfb) c-. dfb-.] |
    c8. bfc16 \slashedGrace c8 bfc16( a) g8 |
    g8 a4 bfc8 |
    c8[( dfb) bfc-. c-.] |
    a4 \slashedGrace a8 g8 fb16( g) |
    a4 a8( bfc) |
    c8[( dfb) \slashedGrace dfb8 c8-. bfc-.] |
    a8 g4. |
    d'4 \tuplet 3/2 { c16[( bfc a)] } bfc16[( c)] |
    bfc8.( d16) \slashedGrace e8 d8.( c16) |
    \slashedGrace d8 c8( bfc16) r \slashedGrace c8 bfc8. a16 |
    a4. r8 |
  }
}

sectionThree = \relative c'' {
  \repeat volta 2 {
    a8. bfk16 a16( bfk) g8 |
    a4 bfc |
    c8. dfb16 c16( dfb) c-. bfc-. |
    c4 g |
    c8[ dfb e f] |
    g4 f16( e f e) |
    \acciaccatura f8 \tuplet 3/2 { e8( dfb e) } \tuplet 3/2 { dfb8-.( c-. dfb-.) } |
    dfb4~ dfb32 c( bfc c bfc8) |
    c8[ dfb e g] |
    f4. e8 |
    \acciaccatura g8 f16 e f g f8 e |
    dfb8 c16 r \slashedGrace dfb8 c8. bfc16 |
    a8 bfk4 a8 |
    \tuplet 5/4 { dfb32( c dfb e dfb } c8) bfc4 |
    \slashedGrace dfb8 c8( bfc16) r \slashedGrace c8 bfc8( a16) r |
    a4 r |
  }
}

BarlinesForm = { }

TheBreaks = {
  % sectionOne
  \partial 4
  s4
  \repeat unfold 4 { s2*4 \break }
  % sectionTwo
  s2*5 \break
  s2*5 \break
  s2*4 \break
  s2*5 \break
  s2*5 \break
  s2*5 \break
  s2*4 \break
  % sectionThree
  \repeat unfold 4 { s2*4 \break }
}

MelodyForm = {
  \NimSofyan
  \key a \saba
  \sectionOne \SectionBreak
  \sectionTwo \SectionBreak
  \sectionThree
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\NimSofyanPatternOne
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\SabaText \SarkiText}
  titleLC = \markup {\SabaTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {"(Σαρκί σαπάχ)"}
  composername = \markup {\MuzikText \Anonim}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \NimSofyanText}
  tempopiece = \markup {""}
  musicsource = \markup \column {
    "As transcribed by Konstantinos Nikolaou Kereakoglow"
    "Kereakoglow Collection, Book I, p. 6"
  }
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 25, 2026"}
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
      \context { \Lyrics \override LyricText.font-size = #-0.5 }
    }
  }
  %{  \LyricsPrint%}
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

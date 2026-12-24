\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOff
measures={}

giris = \relative c'' {
  % Source page 1
  \tempo 8 = 150
  d4 d d d8 c bfk |
  g'4. g16 f f efk\trill efk d efk4. |
  c8.\trill bfk16 c8 efk d c d4 a8 |
  bfk8._\trill a16 bfk8 c d16 bfk c a g4. |
  d'4 d d c8 bfk a |
  g'4. g16 f f efk\trill efk d efk4. |
  c8.\trill bfk16 c8 efk d c d4 a8 |
  bfk8. a16 bfk8 c a[ \slashedGrace c8 bfk16 a] g4. |
  a8[ c bfk c] d4 d4. |
  efk8. d16 c8 d bfk16 c bfk a g4. |
  g8. a16 bfk8 c d c f efk d |
  d4. d16 c c bfk bfk c d4. |
}

melodyA = \relative c'' {
  r8 d4 c16 bfk c8 d efk d c |
  d8. bfk16 c8. a16 bfk8. a16 g4. |
  fb8. g16 a8 fb g a bfk a g |
  fb8. efk16 efk8.\trill d16 d8 efk16 fb g a bfk c d8 |
  d4. c16 bfk c8 d efk d c |
  d8. bfk16 c8. a16 bfk8. a16 g4. |
  fb16 efk fb g a8 g16 fb g8 a bfk[ a g] |
  % The source leaves the last three notes here, and four bars later, without flags
  fb8. efk16 efk8.\trill d16 d4 d8-. d-. d-. |
  \acciaccatura bfk'8 bfk4. a16 g fb8 a16 bfk g4 d8 |
  efk8.\trill d16 g8[ \slashedGrace bfk8 a16 g] f efk efk d d4. |
  d8 g g a bfk16 a bfk c a4 g8 |
  cb8 d efk efk16 d d8.\trill cb16 d8-. d-. d-. |
  d4. c16 bfk c8 d efk d c |
  d8. bfk16 c8. bfk16 bfk8. a16 g4. |
  fb8 g a g16 fb g8 a bfk a g |
  fb8. efk16 efk8.\trill d16 d8 efk16 fb g a bfk c d8 |
  d4. c16 bfk c8 d efk d c |
  d8. bfk16 c8. a16 bfk8. a16 g4. |
  fb16 efk fb g a8 fb g a bfk a g |
  fb8. efk16 efk8.\trill d16 d4 d8-. d-. d-. |
}

melodyB = \relative c'' {
  d4 d d d8 cb bfk |
  cb4. efk8 d8. cb16 bfk8 a g |
  a4 a a bfk8 a g |
  a16. bfk32 a16 g a16. c32 bfk16 a a g g fb g[ \slashedGrace bfk8 a32 g fb16 efk] d8 |
  d'4 d d d8 cb bfk |
  cb4. efk8 d8. cb16 bfk8[ a g] |
  a4 a a bfk8 a g |
  % Source page 2
  a16. bfk32 a16 g a16. c32 bfk16 a a g g fb g4. |
}

melodyC = \relative c'' {
  a8 c bfk c d4 d4. |
  efk8. d16 c8 d bfk32[ a bfk c bfk16 a] g4. |
  g8 a bfk c d c f efk d |
  d4 d g,16 a bfk c d4. |
  d4. c16 bfk c8 d efk\trill d c |
  d8. c16 c8. a16 bfk8. a16 g4. |
  fb16 efk fb g a8 fb g a bfk[ a g] |
  f8 efk d cb d4 g16 a bfk c d8 |
  d4. c16 bfk c8 d efk d c |
  d8. c16 c8. a16 bfk8.\trill a16 g4. |
  fb8 g a fb g a bfk[ a g] |
  fb8. efk16 efk8 d d4 d8-.[ d-. d-.] |
  bfk'4. a16 g fb8. a16 g4 d8 |
  efk8. d16 a' g g fb fb efk efk d d4. |
  d8 g16 fb g8 a bfk16 a bfk c bfk4 g8 |
  cb8 d efk8.\trill d16 d cb bfk cb d4. |
  d4. c16 bfk c8 d efk d c |
  d8-. bfk-. c-. a-. bfk-. a-. g4. |
  fb8 g a g16 fb g8 a bfk a g |
  fb8. efk16 efk8.\trill d16 d8 efk16 fb g a bfk c d8 |
  d4. c16 bfk c8 d efk efk\trill d16 c |
  d8. bfk16 c8. a16 bfk8. a16 g4. |
  fb8 g a g16 fb g8 a bfk a g |
  fb8. efk16 efk8 d d4 d8-.[ d-. d-.] |
}

melodyD = \relative c'' {
  d4 d d d8 cb bfk |
  cb4. efk8 d8. cb16 bfk8 a g |
  a4 a a bfk8[ a g] |
  a16. bfk32 a16 g a16. c32 bfk16 a a g g fb g[ \slashedGrace bfk8 a32 g fb16 efk] d8 |
  d'4 d d d8 cb bfk |
  cb4. efk8 d8. cb16 bfk8 a g |
  a4 a a bfk8 a g |
  a4 fb g8 fb g4. |
}

melodyE = \relative c'' {
  \repeat volta 2 {
    g4 a bfk8 a g4 d8 |
    g4 a bfk8 c d4. |
    d8 r f efk d c bfk a g |
    a8. c16 bfk8 a g8. fb16 g4. |
  }
}

melodyF = \relative c'' {
  \repeat volta 2 {
    f,4. efk8 d4 bfk'4. |
    c4 d8 efk c efk d4. |
    d4 f8 efk d c bfk a g |
    a8. c16 bfk8. a16 g8 fb g4. |
  }
}

melodyG = \relative c'' {
  \repeat unfold 2 { g8 d g a bfk d a4 bfk8 | }
  % The source dots the e, which would make the bar too long
  g4 efk'\trill
  % Source page 3
  efk8 d c bfk a |
  c8. bfk16 a8 g fb efk d4. |
  \repeat unfold 2 { g8 d16 d g g a a bfk bfk d8 a4 bfk8 | }
  g8[ efk'16 efk] efk8 efk efk d c bfk a |
  c8. bfk16 a8 g fb a g4. |
}

melodyH = \relative c'' {
  g8 a16 a a8 a a d a4 g8 |
  f8 g g g f efk d4. |
  c'4 bfk8. a16 g8 a f efk d |
  efk8. d16 g8. f16 f efk efk d d efk f g a8 |
  g8 a16 a a8 a a d a4 g8 |
  f8 g g g f efk d4. |
  c'4 bfk16 c bfk a g8 a f efk d |
  efk8 d g f efk d d4. |
}

melodyI = \relative c'' {
  fb,8 g4 fb8 efk d16 efk fb4. |
  a8 g16 fb g8 a fb efk d4. |
  g8[ \slashedGrace a8 g16 f] g8 bfk a g a4. |
  fb8[ \slashedGrace g8 fb16 efk] fb8 g fb efk d4. |
  fb8 g4 fb8 efk d16 efk fb4. |
  a8 g16 f g8 a f efk d4. |
  g8. fb16 g8 bfk a g a4. |
  fb8[ \slashedGrace g8 fb16 efk] fb8 g fb efk d4. |
}

melodyJ = \relative c'' {
  g8. f16 g8 a bfk c d4. |
  c8. bfk16 a8 c bfk8. a16 g4. |
  g8 d' c efk d c bfk a g |
  a16 bfk a bfk d c bfk a a g g fb g4. |
  g8 d g a bfk c d4. |
  c8. efk16 d8 c bfk a g4. |
  g8 d' c efk d c bfk a g |
  a16 bfk a bfk d c bfk a a g g fb g4. |
}

melodyK = \relative c'' {
  g8 a a a a16 d8. a4 g8 |
  f8 g g g f efk d4. |
  c'4 bfk16 c bfk a g8 a f efk d |
  efk8 d g f f16 efk efk d d efk f g a8 |
  g8 a a a a16 d8. a4 g8 |
  f8 g g g f efk d4. |
  c'4 bfk16 c bfk a g8 a f efk d |
  % The source has only one quarter rest and one eighth rest
  a'16 g g f f efk efk d r4 r r8 \bar "||"
}

% The taksim has no bars, so its line breaks are here instead of in TheBreaks
taksim = \relative c'' {
  \cadenzaOn
  \tuplet 3/2 { g'16[^\markup \italic "Taksim" f g] } a4\fermata r4 \bar ""
  \tuplet 3/2 { g8[ a bfk] } c8 \slashedGrace d8 d8 \tuplet 3/2 { bfk8[ a g] } \bar ""
  % Source page 4
  \acciaccatura a8 bfk2 \acciaccatura bfk8 a4 \acciaccatura a8 g8 r8 \bar "" \break
  g8[ f] f16[ g8] g16[ a8] a16[ g8]
  \acciaccatura g8 f4 \acciaccatura a8 g4 \acciaccatura a8 f4
  a16[ g g a] bfk8[ bfk16 a] g16[ f efk d c] d16[ efk f g] \bar "" \break
  \acciaccatura a8 bfk4 a16[ g \tuplet 3/2 { a16 f a] } g4
  \acciaccatura g8 f4 \acciaccatura f8 efk4 efk8[ d] d4 r4 \bar "" \break
  g8[ f16 efk] efk16.[ d32 c8] d8[ efk] g4 f8
  \acciaccatura f8 efk8 \acciaccatura efk8 d8 \acciaccatura d8 c8
  c8[ \tuplet 3/2 { bfk16 a bfk] } r4 \bar ""
  c16[ d efk f] d16[ efk] d16[ efk f8 f8 g16] \tuplet 3/2 { g16[ f efk] }
  \cadenzaOff
  \bar "|"
}

rit = \relative c'' {
  % The barlines are the source's: these bars have 11, 9, 9 and 7 eighths
  \MessageMU "Rit."
  \partial 8*11 d4 efk8[ f] d4 g f8[ efk] d8 |
  d8[ \tuplet 3/2 { c16 bfk c] } d8 efk f g a[ \slashedGrace bfk8 a8] g |
  g8 f g efk d efk g4 f8 |
  \partial 8*7 f16[ efk8.] d8[ \slashedGrace f8 efk16 d] d4. |
}

son = \relative c'' {
  \MessageMU "à tempo"
  g8 a16 a a8 a a16 d8. a4 g8 |
  f8 g g4 f8 efk d4. |
  c4 bfk'8. a16 g8 a f efk d |
  efk8. d16 d a' g f f efk efk d d efk f g a8 |
  g8 a16 a a8 a a16 d8. a4 g8 |
  f8 g g g f efk d4 \tuplet 3/2 { efk16 d efk } |
  c4 bfk'8. a16 g8 a f efk d |
  efk8 d g f efk d d4. |
}

BarlinesForm = { }

FourBars = { s8*9*4 \break }

TheBreaks = {
  \repeat unfold 3 { \FourBars } % giris
  \FourBars % melodyA
  s8*36 \grace { \break s8 } % before the grace note that starts the next line
  \repeat unfold 3 { \FourBars }
  \repeat unfold 2 { \FourBars } % melodyB
  \repeat unfold 6 { \FourBars } % melodyC
  \repeat unfold 2 { \FourBars } % melodyD
  \FourBars % melodyE
  \FourBars % melodyF
  \repeat unfold 2 { \FourBars } % melodyG
  \repeat unfold 2 { \FourBars } % melodyH
  \repeat unfold 2 { \FourBars } % melodyI
  \repeat unfold 2 { \FourBars } % melodyJ
  \repeat unfold 2 { \FourBars } % melodyK
  \skip \taksim \break
  s8*36 \break % rit
  \FourBars % son
}

MelodyForm = {
  \Aksak
  \key g \nihavend
  \giris
  \melodyA
  \melodyB
  \melodyC
  \melodyD
  \melodyE
  \melodyF
  % The source never closes this repeat
  \bar ":..:"
  \melodyG
  \melodyH
  \melodyI
  \melodyJ
  \melodyK
  \taksim
  \rit
  \son \bar "|."
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\aksakPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\NihavendText \UverturText}
  titleLC = \markup {\NihavendTextLC \UverturTextLC}
  formUC = \UverturText
  formLC = \UverturTextLC
  subtitleText = \markup {"(“Penbe Kız” operetinin uvertürü)"}
  composername = \markup {\MuzikText \HaydarBey \HaydarBeyDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakText}
  tempopiece = \markup {""}
  musicsource = \markup {"Notaya alan: Ruşen Kam (Cemil Bey'in icrâsından)"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 24, 2026"}
}

\paper {
  ragged-last-bottom = ##t %t is default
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

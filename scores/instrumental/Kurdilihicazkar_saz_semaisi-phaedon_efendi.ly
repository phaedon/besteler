\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneone = \relative c' {
  \mark \markup {"I." \HaneText}
  g''4 f8 g4 c16 bfk afk bfk g4 r8
  d'32 c16. c32 bfc16. bfc32 afb16. afb8. g16 afb16 g f efc f8 efc d
  bfk'4 a8   bfk16 c bfk8   a16 bfk a8  g8 fb efb
  d4 c8 g'8 d efc16 f efc f g4 r8
}

teslim = \relative c' {
  \CustomSegno "Teslim" ""
  g''16 afk g8 f efk8. d16 efk8 f g16 afk32 g f16 efk d c
  d8 bfk' afk g f16 efk d16 c bfk d c4 r8
  bfk8 c d  \tuplet 3/2 {efk d c}  \tuplet 3/2 {bfk afk g} afk8 g f
  g8 efk'16 d c8 bfk16 d c d bfk afk afk g g4 r8-\MyRehearse #'(-2.0 . -2.0) "(Fine)"
}

hanetwo = \relative c' {
  \mark \markup {"II." \HaneText}
  g''4 bfc16 c bfc afb g fb g8 afb g fb efb
  afb4. fb4 g efb r8
  d4 afb'8 g fb16 efb d16 c bfc d c8 bfc afb
  g16 afb bfc c d bfc c8. d16 efc f efc f g4 r8-\MySegno #'(-0.0 . -0.0)
}

hanethree = \relative c' {
  \mark \markup {"III." \HaneText}
  bfk''4 afk16 g g4 c16 bfk afc bfk c8 dfb efc
  f8. g16 efc dfb c8. bfk16 dfb16 c bfk a bfk4 r8
  bfk16 afc g afc g f efc8 cfc' bfk8 afc g4 f16 efc
  f4 d8 efc16 f efc8 f16 g f8 g4 r8-\MySegno #'(-0.0 . -0.0)
}

hanefour = \relative c' {
  \mark \markup {"IV." \HaneText "- Sengin Semâi"}

  \repeat volta 2 {
    bfk'4 efk d8 efk g f16 efk efk4. r8
    d8 g f16 g32 afk g16 f efk d c d bfk4 c16 d32 efk d16 c c4
    afk'8 g16 f f4 bfk8 afk16 g d'8 c16 bfk c4. r8
  }

  \alternative {
    {  c,16 d efk g f efk d c \tuplet 3/2 {bfk16 c d} \tuplet 3/2 {efk16 d c} bfk16 afk afk g g8 f g afc }
    {  bfk'8 afk g f g d efc16 f efc f g4. r8-\MyRehearse #'(-6.0 . -2.0) "D.S. al fine"}
  }

}

BarlinesForm = { }


TheBreaks = { }

MelodyForm = {
  \AksakSemai
  \key g \kurdilihicazkar
  \haneone \bar "||" \SectionBreak
  \teslim \bar "|." \SectionBreak
  \hanetwo \bar "||" \SectionBreak
  \hanethree \bar "||" \SectionBreak
  \SenginSemai
  \hanefour \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %{  \AksakSemaiPattern \break
      \SenginSemaiPattern%}
}

MelodyFormMidi = {
  \AksakSemai
  \key g \kurdilihicazkar
  \tempo 4=60
  \haneone
  \teslim
  \hanetwo
  \teslim
  \hanethree
  \teslim

  \SenginSemai
  \tempo 4=70
  \hanefour

  \AksakSemai
  \tempo 4=60
  \teslim
}

UsulFormMidi = {
  %{  \repeat unfold 24 { \AksakSemaiPatternMidi }
      \repeat unfold 16 { \SenginSemaiPatternMidi }
      \repeat unfold 4 { \AksakSemaiPatternMidi }%}
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KurdiliHicazkarText \SazSemaisiText}
  titleLC = \markup {\KurdiliHicazkarTextLC \SazSemaisiTextLC}
  formUC = \SazSemaisiText
  formLC = \SazSemaisiTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText "Phaedon Sinis"}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakSemaiText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
  copyright = \markup \center-column {
    "© 2014 Phaedon Ioannis Sinis. Free to download, print and perform with credit."
    "Recording, arranging and publishing require written permission from the composer."
  }
}

\paper {
  % The shared settings turn footers off; this one carries the copyright notice.
  oddFooterMarkup = \markup \column {
    \vspace #1
    \fill-line { \abs-fontsize #9 \fromproperty #'header:copyright }
  }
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
          \StaffOverides
          \MelodyForm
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

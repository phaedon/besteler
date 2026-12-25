\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

% The source writes the usul in 5/4, not 10/8.
AksakSemaiQuarters = { \time 5/4 }

PartOne = \relative c'' {
  % Source page 62
  a4 d8 e8.[ d16] e16[ g] fb[ g] e4 c8 |
  d4 e8 c8[ d16 e] d16[ c bfc8] c16[ bfc c d] bfc[ c] |
  a4 g8 a[ bfc] c[ d] e[ fb] d |
  e8[ fb] a g8.[ fb16] fb8.[ e16] e4. |
}

PartTwo = \relative c'' {
  \repeat volta 2 {
    e4 a8 g8[ fb16 g] e8[ d16 e] c8.[ e16] d16[ e] |
    c8.[ e16] d16[ e] c8 d d8[ c16 bfc] c16[ bfc c d] bfc[ c] |
    a4 g8 a[ bfc c d] a'16[ g f e] d8 |
    c4 bfc8 e16[ d c bfc] bfc[ a bfc g]
    \alternative {
      % The source has e4, an eighth too long
      { a16[ bfc c d] e8 | }
      { a,4. | }
    }
  }
}

PartThree = \relative c'' {
  a4 g'8 fb[ e] d8[ cb16 d] bfc4 bfc8 |
  a8[ bfc cb] d[ e fb g] a8.[ bfc16] g16[ bfc] |
  a8.[ bfc16] a16[ g] fb8.[ e16] e8.[ d16] g16[ fb e d] cb[ bfc] |
  % The source has d4 at the end, an eighth too short
  cb16[ bfc a8] a'16[ g] fb8.[ e16] e16[ fb e d] d4. |
}

PartFour = \relative c'' {
  a4 fb'8 g8.[ d16] e8[ fb] g4 fb8 |
  g4 a8 a16[ g a bfc] a[ g f e] f4. |
  fb4 e8 fb[ e fb g] a16[ g fb e] d8 |
  d4 c16[ bfc] a'[ g f e] e[ d d c] d4. |
}

PartFive = \relative c'' {
  \repeat volta 2 {
    a4 e' e8.[ d16] c8[ d] e4 \Triplet { d8[ e f] } |
    g8.[ f16] e8.[ d16] c8.[ d16] e8.[ d16] \Triplet { d8[ c bfc] } c8.[ bfc16] |
    \Triplet { a8[ g a] } \Triplet { bfc[ a bfc] } \Triplet { c[ bfc c] }
    \Triplet { d[ c d] } \Triplet { e[ f g] } \Triplet { f[ e d] } |
    c8.[ bfc16] \Triplet { f'8[ e d] } c8.[ bfc16] bfc8.[ a16]
    \alternative {
      { a4 e' | }
      { a,4 \Triplet { g8[ a bfc] } | }
    }
  }
}

PartSix = \relative c'' {
  c4. d8 e8.[ c16] d8.[ bfc16] \Triplet { c8[ bfc a] } \Triplet { g[ a bfc] } |
  c4. d8 e8.[ c16] d8.[ bfc16] c4 r |
  \Triplet { g'8[ fb efb] } \Triplet { fb[ g a] } \Triplet { g[ fb efb] }
  \Triplet { d[ efb fb] } \Triplet { g[ fb efb] } \Triplet { efb[ d c] } |
  \Triplet { g'8[ fb efb] } \Triplet { fb[ g a] } \Triplet { g[ fb efb] }
  \Triplet { d[ c bfc] } c4 \Triplet { g8[ a bfc] } |
  c4. d8 e8.[ c16] d8.[ bfc16] \Triplet { c8[ bfc a] } \Triplet { g[ a bfc] } |
  c4. d8 e8.[ c16] d8.[ bfc16] c4 \Triplet { c8[ d e] } |
  f4. e8 e8.[ d16] d8.[ c16] bfc8.[ a16] g4 |
  g8[ f' e d] c8.[ bfc16] bfc8.[ a16] a4 r |
}

BarlinesForm = { }

TheBreaks = {
  % PartOne, PartTwo
  \repeat unfold 2 { s4*10 \break }
  s4*10 \break
  s4*5 s4*3 s4. s8*0 s4*2 \break
  % PartThree, PartFour
  \repeat unfold 4 { s4*10 \break }
  % PartFive
  s4*12 \break
  s4*12 s4*2 \break
  % PartSix
  \repeat unfold 4 { s4*12 \break }
}

MelodyForm = {
  \AksakSemaiQuarters
  \key a \huseyni
  \bar ".|:"
  \PartOne
  \PartTwo \bar "||"
  \PartThree \bar "||"
  \PartFour \bar "||"
  \SenginSemai
  % The source has no sign where this repeat opens
  \once \set Score.startRepeatBarType = "||"
  \PartFive \bar "||"
  \PartSix \bar "|."
}

LyricsOne = { }

LyricsTwo = { }

LyricsThree = { }

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\HuseyniText \SazSemaisiText}
  titleLC = \markup {\HuseyniTextLC \SazSemaisiTextLC}
  formUC = \SazSemaisiText
  formLC = \SazSemaisiTextLC
  subtitleText = \markup {"(Σεμαϊ)"}
  composername = \markup {\MuzikText \KemaniTatyosEfendi \KemaniTatyosEfendiDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakSemaiText}
  tempopiece = \markup {""}
  musicsource = \markup \column {
    "As transcribed by Konstantinos Nikolaou Kereakoglow"
    "Kereakoglow Collection, Book II, p. 62"
  }
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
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

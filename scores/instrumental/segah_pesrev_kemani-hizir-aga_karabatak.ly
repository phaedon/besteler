\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% Who plays: a dashed line runs from the first to the last note of a solo.
kemence = \SpanTextUp "(kemençe)"
ud = \SpanTextUp "(ud)"
beraber = ^\markup { \italic "(Beraber)" }

haneOne = \relative c'' {
  % Source page 1
  \mark \markup {"I." \HaneText}
  g'16\beraber fb g a g8 fb fb16 efc fb g fb8 efc d efc d4 efc16 d efc fb g8 a g16 fb g a g8 fb
  fb16 efc fb g fb8 efc d4. efc8 d c bfc ab bfc4 efc16 d efc8 d8. efc16 c8. d16 bfc8. c16 a4 bfc16 c bfc8 c16 d c8 d4. efc8
  d c bfc ab bfc8. ab16 bfc8 c d16 c bfc a g4 d'8. c16 bfc8 c bfc4 c d4. efc8 d4 efc8 f efc d4 cb8 d efc fb g16 a g fb efc8 fb g fb4 a |
  \kemence a8.\startTextSpan bfc16 a g fb8 g8. a16 g fb efc8 fb g fb efc d efc fb g\stopTextSpan \ud a8.\startTextSpan bfc16 a g fb8
  g a g16 fb efc8 fb efc fb g a16 g fb efc d8 efc\stopTextSpan d8.\beraber c16 bfc8 c bfc16 c bfc8 c16 d c8
  d2 efc16 d efc fb g8 a g16 fb g a g8 fb fb16 efc fb g fb8 efc d4. efc8 d c bfc ab bfc8. g16 bfc8 c d efc fb g
  a g f efc d efc d c bfc4 c8 bfc d c16 d c8 bfc ab8. g16 d' c c bfc bfc4. r8 |
}

haneTwo = \relative c'' {
  \mark \markup {"II." \HaneText}
  fb8 g fb eb fb eb fb g fb4 g8 fb g4 a8 g a bfc c bfc a4. g8 a g fb eb
  fb4. r8 g a bfc c bfc4 ab g fb g a c8. bfc16 ab8 bfc ab bfc c c16 bfc bfc2 d
  % Source page 2
  \kemence bfc16\startTextSpan c d4 c8 d4 bfc d8 c16 d c bfc ab c bfc2\stopTextSpan \ud bfc,16\startTextSpan c d4 c8 d4 bfc d8 c16 d c bfc ab c bfc2\stopTextSpan |
  \kemence c'4.\startTextSpan c16 bfc bfc4. bfc16 ab ab4. g16 bfc ab g fb eb fb g ab bfc\stopTextSpan \ud c,4.\startTextSpan c16 bfc bfc4. bfc16 ab ab4. g8
  ab16 g fb eb fb8 d\stopTextSpan g'8.\beraber fb16 eb8 fb eb4 fb g8 a g fb a bfc c bfc a4 g8 fb
  a g f efc d4. efc8 d c bfc ab bfc8. ab16 bfc8 c d efc fb g
  a g f efc d efc d c bfc4 c8 bfc d c16 d c8 bfc ab8. g16 d' c c bfc bfc4. r8-\MySegno #'(-0.0 . -0.0) |
}

haneThree = \relative c'' {
  \mark \markup {"III." \HaneText}
  \kemence fb8\startTextSpan g fb eb fb4 g8 a fb g16 a g8 a fb2\stopTextSpan \ud bfc,8\startTextSpan c bfc ab bfc4 c8 d bfc c16 d c8 d
  bfc2\stopTextSpan \kemence a'4.\startTextSpan g8 a4 fb a8 g16 a g fb eb g fb2\stopTextSpan \ud d4.\startTextSpan c8 d4 bfc d8 c16 d c bfc ab c bfc2\stopTextSpan
  \kemence ab'8\startTextSpan bfc4 ab8 g4 fb g ab bfc2\stopTextSpan \ud ab,8\startTextSpan bfc4 ab8 g4 fb g ab bfc2\stopTextSpan |
  \kemence fb'8\startTextSpan g fb eb fb g fb eb fb g ab bfc ab16 g fb eb fb4\stopTextSpan \ud bfc,8\startTextSpan c bfc ab
  bfc c bfc ab bfc c d efc d16 c bfc ab bfc4\stopTextSpan g'8.\beraber fb16 eb8 fb eb4 fb
  % Source page 3
  g8 a g fb a bfc c bfc a4 g8 fb a g fb efc d4. efc8 d c bfc ab bfc8. g16 bfc8 c d efc fb g
  a g f efc d efc d c bfc4 c8 bfc d c16 d c8 bfc ab8. g16 d' c c bfc bfc4. r8-\MySegno #'(-0.0 . -0.0) |
}

haneFour = \relative c'' {
  \mark \markup {"IV." \HaneText}
  bfc4. ab8 bfc4 c d8. fb16 efb8 d d8. c16 bfc4 bfc bfc8 ab bfc4 fb' fb8 g fb efc
  d8. c16 bfc4 r8 bfc16 bfc bfc8 ab bfc4 a' a8 bfk a g g a g fb fb g fb efc
  d4. c8 d8. c16 bfc8 c d4. r8 r g f efc d8. c16 bfc4 r fb' fb d fb8. efb16 d8 efb fb g a bfk
  a g g fb fb8. efb16 d4 |
  d8. c16 bfc8 c bfc4 c d4. c16 bfc bfc4. r8 d fb efb d cb d efc fb d4. a'8
  a bfk a g fb4. a8 g a g fb efb4. g8 fb g fb efb d4. g8 f4 efc d8. c16 d8 efc d c bfc ab
  bfc8. g16 bfc8 c d efc fb g a g f efc d efc d c bfc4 c8. bfc16 d8 c16 d c8. bfc16 ab8. g16 d' c c bfc bfc4. r8-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
}

% A dotted barline as in \SakilBars, but without ending the measure: the \nibar in
% \SakilBars restarts the count, so that no bar check can pass. As in the source,
% an accidental still lasts only as far as the next dotted barline.
dottedLine = {
  \bar "!"
  \context Staff \applyContext
  #(lambda (context)
     (ly:context-set-property! context 'localAlterations
                               (ly:context-property context 'keyAlterations)))
}

BarlinesForm = {
  % 4 6 4 6 6 6 4 4 4 4
  \repeat unfold 8 {
    s1 \dottedLine s1. \dottedLine s1 \dottedLine s1. \dottedLine s1. \dottedLine
    s1. \dottedLine s1 \dottedLine s1 \dottedLine s1 \dottedLine s1
  }
}

% Each bar takes three lines: 4+6+4, 6+6+6 and 4+4+4+4.
SakilLines = { s4*14 \break s4*18 \break s4*16 \break }

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 8 \SakilLines
}

MelodyForm = {
  \Sakil
  \key bfc \segah
  \haneOne \bar "||" \SectionBreak
  \haneTwo \bar "||" \SectionBreak
  \haneThree \bar "||" \SectionBreak
  \haneFour \bar "|."
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\sakilPattern
}

MelodyFormMidi = {
  \Sakil
  \key bfc \segah
  \haneOne
  \haneTwo
  \haneThree
  \haneFour
}

UsulFormMidi = \repeat unfold 8 {
  %\sakilPatternMidi
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\SegahText \KarabatakText \PesrevText}
  % Karabatak names the piece, not the makam, so it stays out of titleLC.
  titleLC = \markup {\SegahTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \KemaniHizirAga \KemaniHizirAgaDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \SakilText}
  tempopiece = \markup {""}
  musicsource = \markup {"Notaya alan: Adam Good"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##t %t is default
  system-system-spacing.basic-distance = #14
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

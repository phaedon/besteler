\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneOne = \relative c' {
  % Source page 1
  \once \override Score.MetronomeMark.extra-offset = #'(2 . 0.5)
  \tempo 2 = 76
  \mark \markup {"I." \HaneText}
  fb8 r c' bfc16 dfb c4. dfb8 c8. bfc16 a4~ a8 r c bfc
  bfc a a g a8. c16 bfc8 a a g fb r fb4 g
  a8 bfc a16 bfc a8 bfc c bfc16 c bfc8 c8. dfb16 c8 dfb16 e dfb8 c c16 bfc a8 bfc8. dfb16 c4~ c c8 c |
  g4 a16 g a8 g fb g4 dfb'16 c bfc8 c dfb c dfb e c
  dfb e f e16 g f8. afk16 g8 f e16 f e dfb c4~ c8 r g'16 afk g f
  e4 f16 g f e dfb4 e16 f e dfb c4 c16 dfb e f e dfb c dfb c bfc a8 bfc8. dfb16 c4~ c c8 c |
}

% The same notes, without the endings, at 1.5, 2.1 and 2.10 of the source.
mulazime = \relative c'' {
  c8 r a'16 g a8 g4. f8 g16 f e f g4~ g8 r f g
  f4 bfk a8 bfk16 a g8 afk16 g f8 g16 f e f e dfb c4 g'8 f
  g16 f e4 f8 e dfb c dfb c4 c16 dfb e f e dfb c dfb c bfc a8 bfc8. dfb16 c4~ c c8 c |
  bfc8. dfb16 c4 g'16 f e dfb c dfb e8 dfb c dfb4 dfb8. c16 bfc8 c
  bfc4 dfb8 c c bfc bfc a a16 bfc a g fb4 c'8 dfb16 e dfb c bfc8
  bfc c16 dfb c bfc a8 a bfc16 c bfc a g8
}

toLow = \relative c'' { c16 bfc a g fb4~ fb8 r dfb'16 c bfc c }

endLow = \relative c'' { bfc16 dfb c4 bfc8 a g fb4 | }

endHigh = \relative c'' {
  c16 bfc a g fb4~ fb8 r g'16 fb eb fb eb g fb4. fb8 fb fb4 |
}

haneTwo = \relative c' {
  \mark \markup {"II." \HaneText}
  fb4 g r8 a4 bfc8 a8. g16 fb4 bfc16 c bfc a bfc8 c
  bfc8. a16 g4 c16 dfb c bfc c8 dfb c8. bfc16 a4 bfc16 c bfc a bfc c bfc c
  bfc dfb c4. c8. dfb16 e4~ e8 c4 dfb8 c dfb e4 e16 dfb c4 dfb8 c dfb c bfc |
  c8. bfc16 a4 bfc16 c bfc a bfc8 c bfc8. dfb16 c4~ c8. bfc16 a8 bfc
  c4 e8 dfb16 e dfb8 e dfb c16 dfb c8 dfb c bfc a4 a'8 g16 a
  g f e8 e16 g f8 e dfb c dfb c4 c16 dfb e f e dfb c dfb c bfc a8 bfc8. dfb16 c4~ c c8 c |
}

haneThree = \relative c'' {
  % Source page 2, stave 5
  \mark \markup {"III." \HaneText}
  d16 e d cb d8 e d4. r8 fb16 g fb e fb8 g fb4 e8 fb
  g4 a a8 g16 a g8 fb16 g fb e fb8 d4 e16 fb e8 fb16 g fb g
  fb a g4 a8 g a g a fb4 a8 bfc g4 g8 a g16 fb e8 fb g a2 |
  fb16 g fb8 g16 a g8 a4. bfc8 c4 d c d8 c
}

haneThreeEndOne = \relative c''' {
  bfc4 c8 bfc a4 bfc8 a g a bfc4 bfc8. a16 bfc8 c
  bfc c bfc a a bfc a g g a g fb fb4 a8. bfc16 a8 g16 a g8 fb16 g fb e fb8 d4 |
}

haneThreeEndTwo = \relative c''' {
  bfc4 c8 bfc a4 bfk8 a g4 afk8 g f4. afk8
  g4. afk8 f4. g8 e4. r8 dfb8. c16 bfc8 c bfc dfb c4~ c c8 c |
}

haneFour = \relative c' {
  % Source page 3
  \mark \markup {"IV." \HaneText}
  fb4. g8 a g a bfc a g fb eb r4 fb8 g
  fb4 g a4. fb8 g fb a4~ a8 r cb d
  cb8. e16 d8 cb bfb8. d16 cb8 bfb a8. cb16 bfb8 a g4. a8 g4 a8 bfb a8. g16 fb4 |
  r8 fb4 g8 a bfb a cb bfb2 fb4 g8 a
  g4 a g a8 bfb a g fb4~ fb8 r d' d
  d4 c c8 d c b bfc c bfc a a8. g16 fb4 r8 fb4 a8 g4 a |
  fb4. g8 a g a bfc a g fb eb r4 fb8 g
  fb4 g a4. fb8 g fb a4~ a8 r cb d
  cb8. e16 d8 cb bfb8. d16 cb8 bfb a8. cb16 bfb8 a g4. a8 g4 a8 bfb a8. g16 fb4 |
  r8 fb4 g8 a bfb a cb bfb2 fb4 g8 a
  g4 a g a8 bfb a g fb4 r8 fb4 g8
  a bfc a4 bfc8 c bfc c bfc c4 dfb!16 e dfb8 c c16 bfc a8 bfc4 c~ c c8 c |
}

% The last time differs slightly from the others.
mulazimeLast = \relative c'' {
  c8 r a'16 g a8 g4. f8 g16 f e f g4~ g8 r f g
  f4 bfk a8 bfk16 a g8 afk16 g f8 g16 f e f e dfb c4 g'8 f
  g16 f e4 f8 e dfb c dfb c4 c16 dfb e f e dfb c dfb c bfc a8 bfc8. dfb16 c4~ c c8 c |
  bfc8. dfb16 c4 g'16 f e dfb c dfb e8 dfb c dfb4 dfb8. c16 bfc8 c
  bfc4 dfb8 c c bfc bfc a a g fb4 c'8 dfb16 e dfb c bfc8
  bfc c16 dfb c bfc a8 a bfc16 c bfc a g8 c16 bfc a g fb4~ fb8 r g8. fb16
  fb8 eb d eb fb4~ fb8 r |
}

MulazimeMark = \mark \markup {"Mülâzime"}

% An accidental lasts only as far as the next dotted barline.
forgetAccidentals =
\context Staff \applyContext
#(lambda (context)
   (ly:context-set-property! context 'localAlterations
                             (ly:context-property context 'keyAlterations)))

dottedLine = { \bar "!" \forgetAccidentals }

% One cycle, divided as the usul is: 3+2+2+3+2+2 half notes. The source has a dotted
% barline after every two.
CycleBars = {
  s1. \dottedLine s1 \dottedLine s1 \dottedLine
  s1. \dottedLine s1 \dottedLine s1
}

BarlinesForm = {
  % I. Hâne, Mülâzime
  \repeat unfold 3 \CycleBars
  \CycleBars \forgetAccidentals s1
  % II. Hâne, Mülâzime
  \repeat unfold 4 \CycleBars \forgetAccidentals s1 \dottedLine s1
  % III. Hâne. The second ending starts inside the usul's second group.
  \repeat unfold 2 \CycleBars \forgetAccidentals
  s2 \dottedLine s1 \dottedLine s1. \dottedLine s1 \dottedLine s1
  % Mülâzime
  \repeat unfold 2 \CycleBars \forgetAccidentals s1 \dottedLine s1
  % IV. Hâne, Mülâzime
  \repeat unfold 6 \CycleBars
}

% Each bar takes two lines, the two halves of the usul: 3+2+2 half notes each.
CycleLines = { s2*7 \break s2*7 \break }

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 3 \CycleLines
  s2*7 \break s2*9 \break
  \repeat unfold 4 \CycleLines s1*2 \break
  \repeat unfold 2 \CycleLines s1*5 \break
  \repeat unfold 2 \CycleLines s1*2 \break
  \repeat unfold 6 \CycleLines
}

MelodyForm = {
  \DevriKebirFourteenTwo
  \key fb \bestenigar
  \haneOne \bar "||" \SectionBreak
  \MulazimeMark
  \mulazime \toLow
  % The source closes this repeat and the one after the III. Hâne without opening them.
  \MyVolta \markup \volta-number "1." \relative c'' { bfc8 dfb c4~ c c8 c | } \bar ":|."
  \MyVoltaNext \markup \volta-number "2." \partial 1 \endLow \MyVoltaOff \bar ".|:-||" \SectionBreak
  \repeat volta 2 {
    \haneTwo \bar "||"
    % Source page 2
    \MulazimeMark
    \mulazime
    \alternative {
      { \toLow \endLow }
      { \endHigh }
    }
  }
  \bar ".|:-||" \SectionBreak
  \repeat volta 2 {
    \haneThree
    \alternative {
      \haneThreeEndOne
      \haneThreeEndTwo
    }
  }
  \bar "||" \SectionBreak
  \MulazimeMark
  \mulazime
  \MyVolta \markup \volta-number "1." \endHigh \bar ":|."
  \MyVoltaNext \markup \volta-number "2." \partial 1*2 \toLow \endLow \MyVoltaOff \bar "||" \SectionBreak
  \haneFour \bar "||" \SectionBreak
  \MulazimeMark
  \mulazimeLast \bar "|."
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\devrikebirPattern
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\BesteNigarText \PesrevText}
  titleLC = \markup {\BesteNigarTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \DedeEfendi \DedeEfendiDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \DevriKebirText}
  tempopiece = \markup {""}
  musicsource = \markup {"Notaya alan: Necmi Pişkin"}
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

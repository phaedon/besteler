\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

haneone = \relative c'' {
  % Source page 1
  \mark \markup {"I." \HaneText}
  c4~ c16 bfk' afk g g2 f8[ g f efk] f4 g
  r4 f8 g f[ c' bfk afk] afk8 g4 f8 f8. efk16 g8. f16 afk8.[ g16 f8 g] f4 efk8 f
  g8 efk f g afk16 g afk bfk afk g f8 g8.[ f16 efk8 f] efk4 f8 g f8 efk d16 g f efk efk2 |
  bfk8 c16 d efk8 d efk8. d16 efk8 g f8[ efk d c] bfk8. afk16 g4 afk'8. g16 f8 r g8. f16 efk8 r
  f8. efk16 d8 r efk8. d16 c16 b c d c4 d d c8 d d8[ efk f g] f[ efk d c]
  c16 bfk c d bfk8 afk g f~ f16 efk' d c c4. f8 efc f g4 |
}

teslim = \relative c'' {
  \CustomSegno "Teslim" ""
  bfk'16 a g f \slashedGrace f8 efk16 d c d efc f g a bfk a g a f8 g4 g16 f f efk efk d d4
  efk16 d c8 d efk g8.[ f16 f8. efk16] efk8.[ d16 d8. c16] c efk d c \slashedGrace d8 c4 bfk8 c4 bfk8 c d efk g16 f
  efk16 d c d bfk8 c bfk afk g f r8 g'16 f efk d c8 bfk8. afk16 bfk afk afk g
}

teslimfirst = \relative c'' {
  g4. efc'16 f g f efc f g4 |
}

haneyetwo = \relative c'' {
  \MyVoltaNext \markup {"II." \HaneyeText}
  g4. d'16 efk d c bfc c d4 |
}

haneyethree = \relative c'' {
  \MyVoltaNext \markup {"III." \HaneyeText}
  g4. bfk'8 a c bfk4 |
}

haneyefour = \relative c'' {
  \MyVoltaNext \markup {"IV." \HaneyeText}
  g4. f'8 g2 | \MyVoltaOff
}

hanetwo = \relative c'' {
  % Source page 2
  \mark \markup {"II." \HaneText}
  d8.[ efk16 f8 g] f efk16 f d8 c bfk8. afk16 g4 f'8. efk16 d4
  r4 efk8 d efk[ g f efk] efk8 d4 c8 c8. bfk16 f' efk d c bfk4 c8 d f efk4 \slashedGrace f8 efk16 d
  d8. c16 c8. bfk16 afk8. g16 f4 r8 d' c16 d c bfk bfk8. afk16 g bfk afk g g4. f8 d'16 c bfk c d4 |
  g,8. f16 c'8 bfc16 c d2 d8. c16 g' f efc f g4 r f8 g4 f16 efc f8.[ efc16 bfk'8 a]
  g8[ f efk d] efk16 d efk f efk d c8 bfk8 c4 bfk8 c4 d8 efk g4 f8 efk d4 c8 d
  bfk8[ c bfk afk] g f r16 efk' d c c4. \TripletSixteen {f16 efc f} g2-\MySegno #'(-0.0 . -0.0) |
}

hanethree = \relative c'' {
  \mark \markup {"III." \HaneText}
  a'8.[ bfk16 c8 d] c bfk a g f4 d'8 c16 bfk bfk2
  bfk8[ a bfk c] bfk[ c bfk a] a8 gfb4 f8 bfk16 a gfb f efk4 d4 efk efk8[ gfb f efk]
  efk8 d4 c8 dfb8. c16 bfk4 \TripletSixteen {f'16 e f} g4 f16 e e dfb dfb c c bfk bfk a bfk4. \TripletSixteen {c'16 bfk c} d4 r |
  c4 d c8 efk d c c8 bfk4 a8 a16 g g fb g4 fb8[ g a bfk] d[ c bfk a]
  % Source page 3
  a8 g g fb fb16 efk efk d efk4 c4 d d8[ efk d c] d8 bfk' a g fb8.[ efk16 d8 d']
  c8[ bfk a g] fb efk fb16 efk efk d d4. c8 g'16 f! efc f g4-\MySegno #'(-0.0 . -0.0) |
}

hanefour = \relative c'' {
  \mark \markup {"IV." \HaneText}
  afk'16 g f efc d efc f g \slashedGrace afk8 g8 f f16 bfk afk g g2~ g
  g2~ g4 r \Triplet {bfk8 a g f efk d c d efk f g a} c8 bfk4 a16 g g2
  a4 a16 c bfk a \Triplet {g8 f efk} f8 g a8 bfk \Triplet {a8 g a} g8 f efc16 a g f f2 f4. \TripletSixteen {efc16 d efc} |
  r4 efc8 f g a bfk a g8[ f efc bfk'] a[ g f efc] f8[ efc f efc] f[ efc f g]
  a16 g f efk efk d efk d d2 c'8 d4. d16 f efk d c bfk a8 a4. g8 c16 bfc afk g f4
  efc16 f g4 f16 efc efk8. d16 d f efk d d4. c8 g'16 f efc f g4-\MySegno #'(-0.0 . -0.0) |
}

% The endings are each the last 4/4 of the teslim's bar.
lastCell = { \set Timing.measurePosition = #(ly:make-moment 28 4) }

% A dotted barline as in \MuhammesBars, but without ending the measure: the \nibar in
% \MuhammesBars restarts the count, so that no bar check can pass. As in the source,
% an accidental still lasts only as far as the next dotted barline.
dottedLine = {
  \bar "!"
  \context Staff \applyContext
  #(lambda (context)
     (ly:context-set-property! context 'localAlterations
                               (ly:context-property context 'keyAlterations)))
}

MuhammesCycle = { \repeat unfold 7 { s1 \dottedLine } s1 }

BarlinesForm = {
  \repeat unfold 3 \MuhammesCycle
  s1*3
  \repeat unfold 6 \MuhammesCycle
}

% Each bar takes three lines: 3, 3 and 2 of the usul's eight groups of 4/4.
MuhammesLines = { s1*3 \break s1*3 \break s1*2 \break }

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 3 \MuhammesLines
  % The endings that lead on to hanes II, III and IV
  s1*3 \break
  \repeat unfold 6 \MuhammesLines
}

MelodyForm = {
  \Muhammes
  \key g \kurdilihicazkar
  \haneone \bar ".|:-||" \SectionBreak
  \teslim
  \MyVolta \markup {""}
  \teslimfirst \bar ":|."
  \lastCell \haneyetwo \bar "||"
  \lastCell \haneyethree \bar "||"
  \lastCell \haneyefour \bar "||" \SectionBreak
  \hanetwo \bar "||" \SectionBreak
  \hanethree \bar "||" \SectionBreak
  \hanefour \bar "||"
}

LyricsOne={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markup { }

usulcreate = {
  %\muhammesPattern
}

MelodyFormMidi = {
  \Muhammes
  \key g \kurdilihicazkar
  \haneone
  \teslim
  \teslimfirst
  \hanetwo
  \hanethree
  \hanefour
}

UsulFormMidi = \repeat unfold 9 {
  %\muhammesPatternMidi
}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KurdiliHicazkarText \PesrevText}
  titleLC = \markup {\KurdiliHicazkarTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \markup {\MuzikText \TanburiCemilBey \TanburiCemilBeyDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \MuhammesText}
  tempopiece = \markup {""}
  musicsource = \markup {"Notaya alan: Yusuf Ömürlü (Kubbealtı Akademisi)"}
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
        \new Voice = "MelodyForm" \transpose g g <<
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

\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

HaneOne = \relative c' {
  \Hane "I." ""
  \repeat volta 2 {
    c'4. g'8 afb4. g8 f2 e f8 e f g afb g f e f g f e f4 g e f4~ f e4
    afb g8 f e dfb c bfc c4 bfc8 c dfb4 c8 dfb e4 dfb8 e f4 e8 f e g f4 f e4 e8 f g f e2
    e8 f g afb g f e dfb e4 e8 dfb c dfb e4 r c8 c c4 g' g8. f16 e8 g f8. e16 dfb8 f e8. dfb16 c8 e dfb c bfk a bfk c bfk a bfk4 c
    c c8 c c dfb e dfb e c dfb bfk c a bfk g r8 a4 g8 a bfk c d c4 bfk8 a a4 g8 f
    f4 g4~ g c8 bfk a4. g8 f8. e16 d8 e
  }
  \alternative {
    {
      f4. g8 a4 bfc c dfb e8 f g4 |
    }
    {
      f,2 e4 g8 e f4. g8 a g a4 |
    }
  }
}

HaneTwo = \relative c' {
  \Hane "II." ""
  \repeat volta 2 {
    g'4 a4~ a c4 c16 bfk c d c8 bfk a8. g16 f4 c'8 e dfb c c bfk a4 bfk8 c bfk a bfk4 c8 dfb bfk4 c4~ c dfb4
    e dfb8 e f4 e8 f g2 g8 afb bfc afb g4 f8 e dfb4 c r c8 c c4 g' f2 e
    f8. e16 f8 g afb g f e e4 e8 dfb c dfb e4 r e8 e e4 g g8 f g f f e f e e dfb e dfb c4 afb'8 g g4 f8 e e dfb c4
    c c8 c c dfb e dfb e c dfb bfk c a bfk g r8 a4 g8 a bfk c d c4 bfk8 a a4 g8 f
    f4 g4~ g c8 bfk a4. g8 f8. e16 d8 e
  }
  \alternative {
    {
      f2 e4 g8 e f4. g8 a g a4 |
    }
    {
      f2 e4 g8 e f4. g'8 f g a4 |
    }
  }
}

HaneThree = \relative c' {
  \Hane "III." ""
  \repeat volta 2 {
    g''4 a4~ a c8 bfk a4 a8 g a bfk c bfk c8. bfk16 a8 bfk a4 g a8. g16 f8 g a g a4 f g4~ g a4
    g8. f16 e8 f g2 f8 g a bfk a4 g a8 g f e d e f4 f g4~ g f8 e d4. e8 f4 g8 a
    g8. f16 e8 f e f g e f4. c8 d e f4 e f4~ f f8 e e4 e8 d d4 d8 c c4 c8 bfk bfk4 bfk8 a a4 a8 g f g a4
    r f8 f f4 g a4. g8 a8 bfk c bfk c8. bfk16 a8 bfk a4 g f4. g8 a g a4
    r g8 g g4 f8 e d4. e8 f4 g
  }
  \alternative {
    {
      f2 e4 g8 e f4. g'8 f g a4 |
    }
    {
      f,2 e8 f g e f4. dfb'?8 c bfk c4 |
    }
  }
}

HaneFour = \relative c' {
  \Hane "IV." ""
  \repeat volta 2 {
    bfk'4 c4~ c dfb4 dfb c8 dfb c4 bfk8 c bfk4 a8 bfk a4 gb a4. bfk8 c bfk c4 bfk c4~ c dfb4
    e dfb8 e f4 e8 f g2. f8 e g8. f16 e8 f e4 f8 g fb4 g4~ g c4 bfc c8 bfc afb4 bfc8 afb
    g4 afb8 g f4 g8 f e afb g f e dfb c4 bfc c4~ c bfc'8 afb g4 g8 f e4 e8 dfb c4 dfb8 c c8. bfk16 a8 bfk c4. bfk8 a bfk c4
    c c8 c c dfb e dfb e c dfb bfk c a bfk g r8 a4 g8 a bfk c d c4 bfk8 a a4 g8 f
    f4 g4~ g c8 bfk a4. g8 f8. e16 d8 e
  }
  \alternative {
    {
      f2 e8 f g e f4. dfb'?8 c bfk c4 |
    }
    {
      f,2 e8 f g e f2. r4-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
    }
  }
}

BarlinesForm = {
  % The second ending repeats the last part of the usul.
  \repeat unfold 4 { \dottedBars 2 4,6,4,6,6,6,4,4,4,4 s2*4 }
}

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 4 { s2*10 \break s2*10 \break s2*12 \break s2*8 \break s2*12 \break }
}

MelodyForm = {
  \AgirSakil
  \key f \sevkefza
  \bar ".|:"
  \HaneOne \bar ".|:-||"
  \HaneTwo \bar ".|:-||"
  \HaneThree \bar ".|:-||"
  \HaneFour \bar "|."
}

% The usul, once under the first cycle.
% Kantemir's pattern, in notes four times as long.
UsulKantemir = { \shiftDurations #-2 #0 \SakilKantemir }

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\SevkefzaText \PesrevText}
  titleLC = \markup {\SevkefzaTextLC \PesrevTextLC}
  formUC = \PesrevText
  formLC = \PesrevTextLC
  subtitleText = \markup {""}
  composername = \TanburiNumanAga
  composerdate = \TanburiNumanAgaDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AgirSakilText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##f %t is default
  max-systems-per-page = 8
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
      \new DrumStaff { \kudumstaff \UsulKantemir }
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%

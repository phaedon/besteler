\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

HaneOne = \relative c' {
  \Hane "I." ""
  d'4 c16 bfc a8. g16 bfc c bfc c d4 r8 |
  a4 g8 bfc16 c bfc8 c16 d c8 d4 r8 |
  e16 f e f d8 e16 g f e e d d c d4 e8 |
  c4 g'8 f4 e d4 e16 d |
  c8 bfc d16 c e d c bfc c a bfc g a bfc c d e g |
}

Teslim = \relative c' {
  \CustomSegno "Teslim" ""
  \repeat volta 2 {
    f'4 e8 f8. e16 f8 g16 a g f e4 |
    e4 d8 e8. d16 e8 f16 g f e d4 |
  }
  \alternative {
    {
      f16 e d8 c16 bfc a8. g16 bfc c bfc c d4 e16 g |
    }
    {
      f16 e d8 c16 bfc a8. g16 bfc c bfc c d4 e8 |
    }
  }
  c4 g'8 f4 e d4 e16 d |
  c8 bfc d16 c e d c bfc c a bfc g a4 r8-\MyRehearse #'(-2.0 . -2.0) "(Fine)" |
}

HaneTwo = \relative c' {
  \Hane "II." ""
  d'4 e16 fb d4 e16 fb e fb g4 fb16 e |
  d4 a'8 a16 bfk a g a g fb e d4 c'16 bfc |
  a4 g8 g16 a g f f g f e e f e d c bfc |
  c4 g'8 f4 e d8. f16 e d |
  c8 bfc d16 c e d c bfc c a bfc g a bfc c d e g-\MySegno #'(-0.0 . -0.0) |
}

HaneThree = \relative c' {
  \Hane "III." ""
  a''4 g8 a4 bfc8 c a4 g8 |
  fb4 e16 fb g8 fb16 e a8 g16 fb a g fb e d8 |
  d4 c16 bfc c4 a'16 g f e d4 e8 |
  c4 g'8 f4 e d8. f16 e d |
  c8 bfc d16 c e d c bfc c a bfc g a bfc c d e g-\MySegno #'(-0.0 . -0.0) |
}

HaneFour = \relative c' {
  \Hane "IV." \SenginSemaiText
  \repeat volta 2 {
    g'4 c8 bfc c4 d8 e f2 |
    e8 f g a g f e db e2 |
    c4 g' g8 fb efb a g fb efb d |
  }
  \alternative {
    {
      c8. e16 d8 c bfc c d bfc c4 r4 |
    }
    {
      c8. e16 d8 c bfc a bfc g a4 r4-\MyRehearse #'(-6.0 . -2.0) "D.S. al fine" |
    }
  }
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = {
  \AksakSemai
  \key a \beyati
  \HaneOne \bar ".|:-||" \break
  \Teslim \bar "|." \break
  \HaneTwo \bar "||" \break
  \HaneThree \bar ".|:-||" \break
  \SenginSemai
  \HaneFour \bar "||"
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\BeyatiText \SazSemaisiText}
  titleLC = \markup {\BeyatiTextLC \SazSemaisiTextLC}
  formUC = \SazSemaisiText
  formLC = \SazSemaisiTextLC
  subtitleText = \markup {""}
  composername = \KanuniOmerEfendi
  composerdate = \KanuniOmerEfendiDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \AksakSemaiText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {""}
}

\paper {
  ragged-last-bottom = ##t %t is default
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
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%

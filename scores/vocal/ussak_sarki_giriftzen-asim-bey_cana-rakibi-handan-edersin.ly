\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

MelodyOne = \relative c' {
  \repeat volta 2 {
    d'4.~ d4 c8( bfc a4 bfc8) |
    c4 d8( bfc a) a4~ a4 r8 |
    r4 c8( d4) d( d4. |
    g,4 a8 bfc4 c d4.) |
    e8( f) g( e d) d4~ d4. |
  }
  \alternative {
    {
      \SpanTextUp "(SAZ)" e8\startTextSpan g8 f e d c bfc a4.\stopTextSpan |
    }
    {
      \SpanTextUp "(SAZ)" e'8\startTextSpan g f e d e c d4 r8\stopTextSpan |
    }
  }
}

MelodyTwo = \relative c' {
  \CustomSegno "" ""
  \repeat volta 2 {
    d'8( c d e4) c8( bfc a4 bfc8) |
    c4 d8( bfc a) a4~ a r8 |
    r4 g8( a4) a4( a4. |
    g4 a8 bfc4 d c bfc8) |
  }
  \alternative {
    {
      d4 c4( d8) c( bfc16 ab bfc4) r8 |
      \SpanTextUp "(SAZ)" a8\startTextSpan bfc d c d d16 c bfc16 ab bfc4 r8\stopTextSpan |
    }
    {
      d4 c8( bfc a) a4~ a \MyCoda r8-\MyRehearse #'(-2.0 . -3.0) "(Fine)" |
      \SpanTextUp "(SAZ)" a4\startTextSpan f'8 e d c d e4 r8\stopTextSpan |
    }
  }
}

MelodyThree = \relative c' {
  d'4.( e4) e( e d8) |
  d4 e( d8) c( bfc c4) r8 |
  g4.( c4) c8( bfc c4.) |
  e8( f) g( e d) d4( d4) r8 |
  \SpanTextUp "(SAZ)" g4.\startTextSpan g4 fb8 a g4 r8\stopTextSpan |
  g4.( g4) g8( fb efb d efb) |
  fb4 g8( efb d) d4( d4.) |
  g,4( a8 bfc4) c( d4.) |
  e8( f) g( e d) d( c d4) r8 |
  \SpanTextUp "(SAZ)" e8\startTextSpan g f e d e c d4 r8\stopTextSpan-\MySegno #'(-0.0 . -0.0) |
}

Aranagme = \relative c' {
  \MyCoda \SpanTextUp "(SAZ)" a'4\startTextSpan f'8 e d c bfc a4 r8\stopTextSpan |
  \repeat volta 2 {
    \SpanTextUp "Aranağme" d4\startTextSpan d8 d4 d8 e c4 bfc8 |
    a8 bfc c8 c bfc c d bfc8 a g |
  }
  \alternative {
    {
      fb g a bfc c d e f e d |
      a' g f e d e c d4. |
    }
    {
      fb,8 g a bfc c d e c bfc a |
      a bfc d c bfc bfc a a4.\stopTextSpan |
    }
  }
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = {
  \Curcuna
  \key a \ussak
  \MelodyOne
  \MelodyTwo \bar "||"
  \MelodyThree \bar "||"
  \Aranagme \bar "|."
}

LyricsOne = {
  \new Lyrics \lyricsto "MelodyForm" {
    Câ -- nâ ra -- kî -- bi han -- dân e -- der -- sin \MySkip #16
    Ben bî nev -- â -- yı gir -- yân e -- der -- sin \MySkip #10
    e -- der -- sin \MySkip #7
    Bî -- gâ -- ne -- ler -- le un -- siy -- yet et -- me \MySkip #5
    Bî -- gâ -- ne -- ler -- le un -- siy -- yet et -- me \MySkip #5
  }
}

LyricsTwo = {
  \new Lyrics \lyricsto "MelodyForm" {
    \MySkip #26
    Ba -- na ci -- ha -- nı zin -- dân e -- der -- sin \MySkip #10
    e -- der -- sin
  }
}

LyricsPrint = \markup {
  \vspace #1.5
  \column {
    \fill-line {
      \column {
        \line {Cânâ rakîbi handân edersin}
        \line {Ben bî nevâyı giryân edersin}
        \line {Bîgânelerle unsiyyet etme}
        \line {Bana cihanı zindân edersin}
      }
    }
  }
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\UssakText \SarkiText}
  titleLC = \markup {\UssakTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Câna rakibi handan edersin)}
  composername = \GiriftzenAsimBey
  composerdate = \GiriftzenAsimBeyDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \CurcunaText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"July 3, 2010"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  system-system-spacing.basic-distance = #17
  max-systems-per-page = 6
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
        \LyricsOne \LyricsTwo
      >>
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%

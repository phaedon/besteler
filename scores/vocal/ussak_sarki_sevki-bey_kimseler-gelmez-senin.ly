\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

MelodyOne = \relative c' {
  r2 r8 g'4 a8 a2 c8( bfc16 a bfc4 c |
  d8. c16 bfc8 a g) d'4 f8 e( d c bfc) c( bfc16 a a4 bfc16 a bfc c |
  a4) \SpanTextUp "(SAZ)" g16\startTextSpan a bfc c d8\stopTextSpan c4 d8 d2 d8( e16 d c4~ c |
  c4 bfc16 ab bfc8) r d( cb b cb d e16 f) e( d) d4 r8 \SpanTextUp "(SAZ)" e16\startTextSpan f e d d c |
}

MelodyTwo = \relative c' {
  \CustomSegno "" ""
  d'8. g16 f e d e d8\stopTextSpan d4 f8 e( d c bfc) c( d e fb g fb |
  a g4 d8~) d8 e( d) c bfc( c d16 e d16 c) c8( d c bfc c d |
  d8 e16 d c8 bfc) r8 c4 d8 d( e16 d c8 bfc) c( bfc16 a a2) |
  r8 a4( c8~ c bfc16 a bfc8 d d16 c8 bfc16 c16 bfc) bfc( a) a4. \SpanTextUp "(SAZ)" e'16\startTextSpan f e d d c |
  d8. e16 d e fb g a8\stopTextSpan a( g) f e( d c bfc) c( d e fb g fb |
  a g4 d8~) d e( d) c bfc( c d16 e d16 c) c8( d c bfc c d |
  d e16 d c8 bfc) r c4 d8 d( e16 d c8 bfc) c( bfc16 a a2) |
  r8 a4( c8 c bfc16 a bfc8 d d16 c8 bfc16 c bfc) bfc( \MyCoda a) a4. \SpanTextUp "(SAZ)" fb'16\startTextSpan g a g fb g |
}

MelodyThree = \relative c' {
  a''16 g fb e d e fb g a8\stopTextSpan g4 a8 a2 g8( a bfc c bfc a |
  g fb efb d c) d( efb) g g16( fb8 efb16 fb efb efb d) d4.( bfc8 c bfc16 a |
  a2) r8 c4 d8 d2 d8( e16 d c4~ c |
  c8. bfc16 bfc ab bfc8) r8 d( cb b cb d e) e16( d) d4. \SpanTextUp "(SAZ)" e16\startTextSpan f e d d c16\stopTextSpan-\MyRehearse #'(-6.0 . -2.0) "D.S. al coda" |
}

Aranagme = \relative c' {
  \MyCoda \SpanTextUp "(SAZ)" a'8.\startTextSpan f'16-\MyRehearse #'(-2.0 . -3.0) "(Fine)" e d c bfc a4\stopTextSpan |
  \repeat volta 2 {
    \SpanTextUp "Aranağme" r8\startTextSpan f'4 f16 e e8. d16 d8. c16 c8. bfc16 bfc8. a16 a8. bfc16 c8 d e f |
    e f e f a g f e e8. d16 c8 e d4 g,16 a bfc c d4 |
    g8. fb16 g8 bfk a g f e d8. c16 d8 e d8. c16 bfc8. a16 g4 |
    \TupletString \tuplet 3/2 {a8 bfc c d e fb} g8 a16 g f16 e d8
  }
  \alternative {
    {
      c8. bfc16 bfc c bfc a a8. bfc16 c8 d e g |
    }
    {
      c,8. bfc16 bfc c bfc a a2 r4\stopTextSpan |
    }
  }
}

BarlinesForm = {
  \repeat unfold 16 { \dottedBars 4 4,5 }
  % One short bar leads into the aranağme.
  \omit Staff.TimeSignature
  \time 3/4 s4*3
  \AgirAksak
  \repeat unfold 4 { \dottedBars 4 4,5 }
}

TheBreaks = {
  \autoLineBreaksOff
  \repeat unfold 16 { s4*9 \break }
  s4*3 s4*9 \break
  \repeat unfold 2 { s4*9 \break }
}

MelodyForm = {
  \AgirAksak
  \key a \ussak
  \MelodyOne \bar "||" \break
  \MelodyTwo \bar "||" \break
  \MelodyThree \bar "||" \break
  \Aranagme \bar "|."
}

LyricsOne = {
  \new Lyrics \lyricsto "MelodyForm" {
    Kim -- se -- ler gel -- mez se -- nin fer \MySkip #5 yâ -- dı â -- teş
    bâ -- rı -- na \MySkip #13
    Yan -- dın ey bî -- çâ -- re dil yan -- dın me -- lâ -- met nâ -- rı -- na
    \MySkip #13
    Yan -- dın ey bî -- çâ -- re dil yan -- dın me -- lâ -- met nâ -- rı -- na
    \MySkip #15
    Yes -- i sev -- dâ ren -- gi çök -- müş gül gi -- bi ruh -- sâ -- rı -- na \MySkip #6
    na
  }
}

LyricsPrint = \markup {
  \fill-line {
    \column {
      \line {Kimseler gelmez senin feryâd-ı âteş-bârına}
      \line {Yandın ey bî-çâre dil yandın melâmet nârına}
      \line {Yes-i sevdâ rengi çökmüş gül gibi ruhsârına}
      \line {Yandın ey bî-çâre dil yandın melâmet nârına}
    }
  }
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\UssakText \SarkiText}
  titleLC = \markup {\UssakTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Kimseler gelmez senin feryâd-ı âteş-bârına)}
  composername = \SevkiBey
  composerdate = \SevkiBeyDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {\concat {\SozText \AhmetRasim} \AhmetRasimDATE}
  usulname = \markup {\UsuluText \AgirAksakText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"July 3, 2010"}
}

\paper {
  ragged-last-bottom = ##t %t is default
  system-system-spacing.basic-distance = #13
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
        \LyricsOne
      >>
    >>
    \layout {
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/16) }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%

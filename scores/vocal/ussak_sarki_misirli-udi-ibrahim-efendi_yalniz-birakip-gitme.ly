\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%

LickOne = \relative c' {
  d'4( c8 bfc a |
  bfc c d16 [e32 d] c bfc a g a8) |
  bfc8 c d16( e c bfc a g) |
}

MelodyOne = \relative c' {
  \repeat volta 2 {
    a'4 e'( e16 d) |
    \Triplet {d16 [(c d)]} \Triplet {e( e d)} d4 r8 |
    c16.( bfc32 a8 bfc c d) |
    a32 [(bfc c d)] c( bfc bfc a) a4. |
    \LickOne
  }
  \alternative {
    {
      d4 \SpanTextUp "(SAZ)" a32\startTextSpan [bfc c d] c bfc bfc a a8\stopTextSpan |
    }
    {
      d4 \SpanTextUp "(SAZ)" a32\startTextSpan [bfc c d] e f g e f8\stopTextSpan |
    }
  }
}

MelodyTwo = \relative c' {
  \CustomSegno "" ""
  \repeat volta 2 {
    f'8.( e16) f( e f e f e) |
    f( e) f( g) a32( g f e d8) r |
    e8.( d16 e4 d16 c) |
    d( e) e( d) d( e32 d c8 bfc32 a bfc16) |
    d8( c d c bfc |
    c16 d c bfc32 a a4.) |
    bfc8 c d (\Triplet {f16 [e d]} \Triplet {c bfc a)} |
  }
  \alternative {
    {
      a4 \SpanTextUp "(SAZ)" a32\startTextSpan [bfc c d] e f g e f8\stopTextSpan |
    }
    {
      a,4 \SpanTextUp "(SAZ)" \Triplet {d16_\MyRehearse #'(-2.0 . -3.0) "(Fine)"\startTextSpan [cb bfb]} \Triplet {a bfb cb} d8\stopTextSpan |
    }
  }
}

MelodyThree = \relative c' {
  \repeat volta 2 {
    d'4 d8( cb bfb) |
    cb d e4( a8) |
    g16( f e d cb bfb a bfb cb d) |
    \Triplet {cb16 [(bfb d)]} cb16( bfb) a4 r8 |
    \LickOne
  }
  \alternative {
    {
      d4 \SpanTextUp "(SAZ)" \Triplet {d16\startTextSpan [cb bfb]} \Triplet {a bfb cb} d8\stopTextSpan |
    }
    {
      d4 \SpanTextUp "(SAZ)" a32\startTextSpan [bfc c d] e f g e f8-\MySegno #'(-0.0 . -0.0)\stopTextSpan |
    }
  }
}

BarlinesForm = { }

TheBreaks = { }

MelodyForm = {
  \TurkAksagi
  \key a \ussak
  \MelodyOne
  \MelodyTwo \bar "||"
  \MelodyThree \bar "||"
}

LyricsOne = {
  \new Lyrics \lyricsto "MelodyForm" {
    Yal -- nız bı -- ra -- kıp git -- me bu ak -- şam yi -- ne er -- ken \MySkip #9 ken \MySkip #9
    Ök -- süz sa -- nı -- rım ken -- di -- mi ben sen -- siz iç -- er -- ken \MySkip #9 ken \MySkip #7
    En neş -- e -- li dem -- ler bu ge -- ce saz -- la geç -- er -- ken \MySkip #7 ken
  }
}

LyricsPrint = \markup {
  \vspace #1
  \fill-line {
    \column {
      \line {Yalnız bırakıp gitme bu akşam yine erken}
      \line {Öksüz sanırım kendimi ben sensiz içerken}
      \line {En neş'eli demler bu gece sazla geçerken}
      \line {Öksüz sanırım kendimi ben sensiz içerken}
    }
  }
}

%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\UssakText \SarkiText}
  titleLC = \markup {\UssakTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Yalnız bırakıp gitme bu akşam yine erken)}
  composername = \MisirliUdiIbrahimEfendi
  composerdate = \MisirliUdiIbrahimEfendiDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {\concat {\SozText \AhmetRefikAltinay} \AhmetRefikAltinayDATE}
  usulname = \markup {\UsuluText \TurkAksagiText}
  tempopiece = \markup {""}
  musicsource = \markup {""}
  scribe = "Adam Good"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"August 28, 2015"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  system-system-spacing.basic-distance = #16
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
      \context { \Score \override SpacingSpanner.base-shortest-duration = #(ly:make-moment 1/32) }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%

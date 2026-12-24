\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% Between \Saz and \Soz the instruments play alone, so the notes take no words.
% \Saz goes after the note that carries the last syllable.
% When a passage runs on to the next line, "(SAZ)" isn't repeated there.
% The source slurs only its grace notes: \melisma and \melismaEnd hold a syllable without one.
Saz = {
  \melisma
  \SpanTextUp "(SAZ)"
  \once \override TextSpanner.bound-details.left-broken.text = ##f
}
Soz = \melismaEnd

buGece = \relative c'' {
  % Source page 1
  \tempo 4 = 132
  \repeat volta 2 {
    % The voice rests while the instruments play the A.
    << { \voiceOne r4 \oneVoice } \new Voice { \voiceTwo a4 } >>
    d8[ d] a4 \Saz a8-.[\startTextSpan a-. a-.]\stopTextSpan |
    \Soz bfc8[ \melisma c] \melismaEnd d[ d] d[ \melisma e] \melismaEnd d[ \melisma c] bfc |
    a8. g16 \melismaEnd c8[ d] d4 \Saz g8.\startTextSpan fb16 efb d |
    d4\stopTextSpan \Soz g8[ g16 \melisma fb] \melismaEnd
    efb8[ \melisma \acciaccatura fb8 efb16 d] d4 efb16 d |
    d4 \melismaEnd c8[ d] d4
  }
  \alternative {
    { \Saz c8.\startTextSpan bfc16 bfc a\stopTextSpan | }
    { \Saz d16\startTextSpan efb fb g fb a | }
  }
}

felekden = \relative c'' {
  \CustomSegno "" ""
  \repeat volta 2 {
    g'4\stopTextSpan \Soz fb8[ g] g[ \melisma fb] efb[ d] c |
    \melismaEnd d4 efb8[ \acciaccatura fb8 efb16 \melisma d] \melismaEnd
    d16[ \melisma c c bfc] \melismaEnd c8. \Saz g'16\startTextSpan fb g |
    a4\stopTextSpan \Soz g8[ a] a4 \melisma c16[ bfk a g] f[ efc] |
    efb8.[ d16] \melismaEnd g8[ g16 \melisma efc] \melismaEnd
    efc8.[ \melisma d16] d8[ \acciaccatura fb8 efb16 d] c[ bfc] |
  }
  \alternative {
    { c8.[ bfc16] \melismaEnd d8[ d] a4 \Saz d16\startTextSpan efb fb g fb a\stopTextSpan | }
    {
      \Soz \melisma c,8.[ bfc16] \melismaEnd d8[ d] a4 \Saz g'4\startTextSpan f16 a |
      \bar "||"
    }
  }
}

denize = \relative c'' {
  g'4\stopTextSpan \Soz f8[ g] g[ \melisma f] \melismaEnd g16[ \melisma f efc d] efc8 |
  \melismaEnd f8[ \melisma g] \melismaEnd a[ \melisma f] \melismaEnd
  \tuplet 3/2 { g16[ \melisma f efc } efc d] \melismaEnd d8. \Saz g16\startTextSpan fb g |
  a4\stopTextSpan \Soz g8[ a] a4 \Saz a16.[\startTextSpan bfk32 a16 bfk] a[ g] |
  g16.[ fb32 g8]\stopTextSpan \Soz fb8[ g] g4 \Saz g16.[\startTextSpan afk32 g16 afk] g[ fb] |
  f16.[ efc32 f8]\stopTextSpan \Soz g8[ g] d4
  \Saz d16[\startTextSpan efb fb g] fb[ a]\stopTextSpan-\MySegno #'(-0.0 . -0.0) |
  \bar "|."
}

BarlinesForm = {
  % buGece
  \repeat unfold 5 { \AksakBars }
  s8*3
  % felekden
  \repeat unfold 6 { \AksakBars }
  % denize
  \repeat unfold 5 { \AksakBars }
}

TheBreaks = {
  % buGece
  \repeat unfold 2 { s8*9*2 \break }
  s8*9 \noBreak s8*3 \break
  % felekden
  \repeat unfold 3 { s8*9*2 \break }
  % denize
  s8*9*2 \break
  s8*9*3 \break
}

MelodyForm = {
  \Aksak
  \key a \karcigar
  \buGece \SectionBreak
  \felekden \SectionBreak
  \denize
}

LyricsOne={
  \new Lyrics \lyricsto "MelodyForm" {
    % buGece
    Bu ge -- ce çam -- lar -- da kal -- sak __ ne o -- lur
    ne o -- lur __ ne o -- lur
    % felekden
    Fe -- lek -- den __ bir ge -- ce çal -- sak ne o -- lur __
    ne o -- lur __ ne o -- lur
    ne o -- lur
    % denize
    De -- ni -- ze meh -- tâ -- ba dal -- sak ne o -- lur
    ne o -- lur ne o -- lur
  }
}

LyricsTwo={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsThree={\new Lyrics \lyricsto "MelodyForm" { _ }}

LyricsPrint = \markuplist {
  \vspace #1
  \line {
    \pad-to-box #'(0 . 58) #'(0 . 0)
    \column {
      "Bu gece çamlarda kalsak ne olur"
      "Felekden bir gece çalsak ne olur"
      "Denize, mehtâba dalsak ne olur"
      "Felekden bir gece çalsak ne olur"
      \vspace #1
    }
  }
}

usulcreate = {
  %\AksakPatternOne
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KarcigarText \SarkiText}
  titleLC = \markup {\KarcigarTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {(Bu gece çamlarda kalsak ne olur)}
  composername = \markup {\MuzikText \ArtakiCandan \ArtakiCandanDATE}
  poetname = \markup {\concat {\SozText \AvramNaumEfendi} \AvramNaumEfendiDATE}
  usulname = \markup {\UsuluText \AksakText}
  tempopiece = \markup {""}
  musicsource = \markup {"TRT Müzik Dairesi Yayınları, TSM Repertuar No: 2495"}
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 24, 2026"}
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
      \context {
        \Lyrics
        \override LyricText.font-size = #-0.5
        \override LyricSpace.minimum-distance = #0.9
        \override LyricHyphen.minimum-distance = #0.6
      }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

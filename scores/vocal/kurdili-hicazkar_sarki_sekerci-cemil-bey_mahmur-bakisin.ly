\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

% A row of dots from one note to the next, as in the source
dottedLine = {
  \once \override Glissando.style = #'dotted-line
  \once \override Glissando.thickness = #3
  \once \override Glissando.minimum-length = #7.5
  \once \override Glissando.bound-details.left.padding = #2.5
  \once \override Glissando.springs-and-rods = #ly:spanner::set-spacing-rods
}

mahmurBakisin = \relative c'' {
  % Source page 1
  g'4 a8[ bfk] a[ g] fb[ efb] |
  fb16[ g a bfk] a[ g g a] g8[ fb16 g] g4 |
  g4 bfk8[ a] g[ fb] efb[ d] |
  bfb'8[ d,] g16 a[ db16 a] fb[ efb a g] fb[ efb \slashedGrace fb8 efb16 d] |
  % The source has a bracket over this bar, without a number. There is no closing
  % repeat sign after it.
  \MyVolta ""
  d4 c8[ g'16 f] e[ f g8] g4 |
  \MyVoltaOff
  \bar ".|:-||"
}

vallahiGuzel = \relative c'' {
  \CustomSegno "" ""
  \repeat volta 2 {
    g'8[ f efk d] efk[ f] g8.[ f16] |
    f8[ efk d c] bfk16[ c d8] d4 |
    % A row of dots goes up from the last note of this bar to the next bar
    d8[ efk f d] c[ c16 bfk] afk8[ g16 \dottedLine f\glissando] |
    efk'8.[ d16] c8[ bfk c bfk] afk[ afk16 g] |
  }
  \alternative {
    { g4 e'16[ f g f] e[ f g8] g4 | }
    { g,4 d'16[ efk d c] b[ c d8] d4 | }
  }
  \bar "||"
}

birKere = \relative c'' {
  c4 d8 d4 ~ d c8 |
  % The last note has no dot in the source, which leaves the bar an eighth short
  g'4 f16[ efk] efk32[ d efk f] efk16[ d] d4. |
  \slashedGrace d8 g4 bfk8[ a] g[ fb efb d] |
  efk8[ d] g[ f] efk[ a16 g] f[ efk \slashedGrace f8 efk16 d] |
  % One bracket without a number covers both of these bars
  \MyVolta ""
  d4 c8[ e16 f] e[ f g8] g4 \bar "||" |
  g,4-\MySegno #'(0 . 0) c16[ bfk afk g] f[ afk g8] g4 |
  \MyVoltaOff
  \bar ".|:-||"
}

meyan = \relative c'' {
  \repeat volta 2 {
    g'8[ f e] d8.[ e16] f8 r r |
    f8[ efk d] c8.[ d16] efk8 r r |
    efk8[ d c b] c[ d e f] |
    % The sixth of the beamed notes, D, has only one beam in the source
    g4 f16[ efk] efk32[ d efk f efk16 d] d[ c] d[ efk f a] |
    g8[ f e] d8.[ e16] f8 r r |
    f8[ efk d] c8.[ d16] efk8 r r |
    efk8[ d c bfk] c[ d efk f] |
    d16[ efk d c] \slashedGrace d8 c16[ bfk bfk afk] afk[ g g8] \dottedLine g\noBeam\glissando a'\noBeam |
  }
}

BarlinesForm = { }

TheBreaks = {
  % mahmurBakisin
  s1*3 \break
  s1*2 \break
  % vallahiGuzel
  s1*4 \break
  s1*2 \break
  % birKere
  s1*3 \break
  s1*3 \break
  % meyan
  \repeat unfold 2 { s1*4 \break }
}

MelodyForm = {
  \Sofyan
  \key g \kurdilihicazkar
  \mahmurBakisin \SectionBreak
  \vallahiGuzel \SectionBreak
  \birKere \SectionBreak
  \meyan
}

LyricsPrint = \markuplist {
  \vspace #1
  \fill-line {
    \column {
      "Mahmur bakışı âşıka bin lutfa bedeldir"
      "Vallâhi güzel gözleri billâhi güzeldir"
      "Bir kere nigâh etmesi aksâ-yı emeldir"
    }
  }
}

usulcreate = {
  %\SofyanPattern
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\KurdiliHicazkarText \SarkiText}
  titleLC = \markup {\KurdiliHicazkarTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {"(Mahmur bakışın âşıka bin lutfa bedeldir – Μαχμούρ Πακισή)"}
  composername = \SekerciCemilBey
  composerdate = \SekerciCemilBeyDATE
  composerfield = \markup {\MuzikText \composername \composerdate}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \SofyanText}
  tempopiece = \markup {""}
  musicsource = \markup {"Kereakoglow Collection, Book II, p. 54"}
  scribe = "Konstantinos Nikolaou Kereakoglow (1888–1974)"
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 26, 2026"}
}

\paper {
  ragged-last-bottom = ##f %t is default
  %system-system-spacing.padding = #1 % default
  %system-system-spacing.basic-distance = #12 % default
  system-system-spacing.basic-distance = #14
  markup-system-spacing.padding = #3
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
      >>
      %\new DrumStaff << \kudumstaff \UsulForm >>
    >>
    \layout {
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

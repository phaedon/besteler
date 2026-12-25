\version "2.26.0"

\include "lib/makam-includes.ily"

%%%%%%%%%%%%%%%%%%%% Score %%%%%%%%%%%%%%%%%%%%

usulbreak=\breakUsulOff
SectionBreak=\breakSectionOn
measures={}

benBuyiVefa = \relative c'' {
  % Source page 1
  \repeat volta 2 {
    g4 d' a8 |
    c16[ bfk bfk a] g4. |
    d'16[ efb d cb] d[ efb fb g a fb] |
    fb16[ efk efk d] d4. |
    d8[ c16 b] c8[ d efk] |
    fb16[ g a bfk] a[ g fb efk d8] |
    a'8[ g16 fb] a[ g fb efk] \acciaccatura fb8 efk16[ d] |
    % The source has a bracket over this bar, without a number
    \MyVolta ""
    d4 g,16[ a bfk c] d8 |
    \MyVoltaOff
  }
}

% The source has no opening repeat sign here or in the next section, only the
% closing one after the first ending
aldimBoyumun = \relative c'' {
  \CustomSegno "" ""
  d8.[ c16] c[ d c d] c[ bfk] |
  f'8[ g] g16[ f efk d] c8 |
  c8[ bfk16 a] d4 c16[ d] |
  c16[ bfk a g] a4. |
  bfk8.[ a16] g8[ a bfk] |
  c8[ d16 efk] d[ c bfk a] g8 |
  a16[ c bfk a] \acciaccatura bfk8 a16[ bfk a g] \slashedGrace a8 g16[ fb] |
  \MyVolta "1."
  g16[ a bfk c] d4. \bar ":|." |
  \MyVoltaNext "2."
  g,4 c16[ d efk f] g8 |
  \MyVoltaOff
  \bar "||"
}

azariHezar = \relative c'' {
  fb8.[ a16] g4. |
  a8[ bfk] bfk16[ a] g[ fb] efk8 |
  fb8[ efk16 d] \slashedGrace efk8 d16[ bfk' a g] g[ fb] |
  fb16[ efk efk d] d4. |
  efk16[ d c b] c8[ d efk] |
  f16[ g] a[ bfk] a[ g f efk] d8 |
  a'8[ g16 f] a[ g f efk] \slashedGrace f8 efk16[ d] |
  \MyVolta "1."
  d4 g,16[ a bfk c] d8 \bar ":|." |
  \MyVoltaNext "2."
  g,4-\MySegno #'(0 . 0) ~ g4. |
  \MyVoltaOff
  \bar ".|:-||"
}

aranagme = \relative c'' {
  \repeat volta 2 {
    bfk4 f a16[ bfk] |
    c16[ bfk a c] bfk4. |
    bfk16[ a bfk c d efk f g f efk] |
    d16[ c bfk c] d4. |
    d8[ bfk'] bfk16[ a g f] efk[ d] |
    \TripletSixteen { efk16[ d efk] } \TripletSixteen { f[ efk f] } c4. |
    \TripletSixteen { f16[ e f] } \TripletSixteen { a[ g f] } e[ d] c[ bfk] a[ g] |
    bfk16[ a g fb] g4. |
  }
}

BarlinesForm = {
  % benBuyiVefa
  \repeat unfold 8 { s8*5 }
  % aldimBoyumun
  \repeat unfold 9 { s8*5 }
  % azariHezar
  \repeat unfold 9 { s8*5 }
  % aranagme
  \repeat unfold 8 { s8*5 }
}

TheBreaks = {
  % benBuyiVefa
  \repeat unfold 2 { s8*5*4 \break }
  % aldimBoyumun
  s8*5*4 \break
  s8*5*5 \break
  % azariHezar
  s8*5*4 \break
  s8*5*5 \break
  % aranagme
  \repeat unfold 2 { s8*5*4 \break }
}

MelodyForm = {
  \TurkAksagi
  \key g \nihavend
  \benBuyiVefa \SectionBreak
  \aldimBoyumun \SectionBreak
  \azariHezar \SectionBreak
  \aranagme
}

LyricsPrint = \markuplist {
  \vspace #1
  \fill-line {
    \column {
      "Ben bûy-i vefâ bekler iken sûy-i çemenden"
      "Aldım boyumun ölçüsünü serv-i semenden"
      "Âzâr-ı hezâr etse de vazgeçse de benden"
      "Geçmez yine sevdâ gönül o gonca-dehândan"
    }
  }
}

usulcreate = {
  %\TurkAksagiPatternOne
}

MelodyFormMidi = {}

UsulFormMidi = {}

%%%%%%%%%%%%%%%%%%%% HEADER %%%%%%%%%%%%%%%%%%%%

\header {
  titleUC = \markup {\NihavendText \SarkiText}
  titleLC = \markup {\NihavendTextLC \SarkiTextLC}
  formUC = \SarkiText
  formLC = \SarkiTextLC
  subtitleText = \markup {"(Ben bûy-i vefâ bekler iken sûy-i çemenden – Σαρκή Ναβέντ)"}
  composername = \markup {\MuzikText \HaciArifBey \HaciArifBeyDATE}
  poetname = \markup {""}
  usulname = \markup {\UsuluText \TurkAksagiText}
  tempopiece = \markup {""}
  musicsource = \markup \column {
    "As transcribed by Konstantinos Nikolaou Kereakoglow"
    "Kereakoglow Collection, Book II, p. 54"
  }
  collection = "Kereakoglow Collection"
  dedication = \markup {""}
  subsubtitle = \markup {""}
  datecreated = \markup {"December 25, 2026"}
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
      ragged-right=##f
      \context { \Score \remove "Bar_number_engraver" }
    }
  }
  \LyricsPrint
}

%%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%

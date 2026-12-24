%% The usuls, shortest first: time signatures, beams, dotted barlines and drum patterns.
%%
%% By Adam Good, 2012.
%%
%% For an usul such as Düyek there can be:
%%
%%   \Duyek          its time signature and beams
%%   \DuyekBars      the barlines of one cycle, dotted between its parts
%%   \DuyekPattern   its basic pattern on the kudüm, for a \kudumstaff
%%   \DuyekVelvele   a pattern with ornaments
%%
%% A number at the end of a name (Eight, Four, Two...) is for the same usul in other note
%% values. The website's usul page reads the patterns from this file; see site/usuls.py.

\version "2.26.0"

%%%%%%%%%% Syllables

% A syllable under or over a stroke, moved sideways a little to line up with it.
syllable =
#(define-scheme-function (align text) (number? string?)
   #{ \markup \fontsize #-2 \halign #align \center-align $text #})

DUM = \syllable -0.4 "Düm"
DU = \syllable -0.4 "Dü"
ME = \syllable -0.4 "Me"
TEK = \syllable -0.2 "Tek"
TE = \syllable -0.4 "Te"
KE = \syllable -0.4 "Ke"
KA = \syllable -0.4 "Kâ"
TA = \syllable -0.4 "Ta"
HEK = \syllable -0.4 "Hek"

%%%%%%%%%% Nim Sofyân: 2

NimSofyan = { \time 2/4 }

NimSofyanPattern = \drummode {
  kdl4^\DUM kdh_\TEK
}

%%%%%%%%%% Semâi: 3

Semai = { \time 3/4 \quarterBeams }

SemaiPattern = \drummode {
  kdl4^\DUM kdh_\TEK kdh_\TEK
}

%%%%%%%%%% Sofyân: 4

Sofyan = { \numericTimeSignature \time 4/4 \quarterBeams }

SofyanPattern = \drummode {
  kdl2^\DUM kdh4_\TE kdh_\KE
}

SofyanVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
}

%%%%%%%%%% Türk Aksağı: 2+3

TurkAksagi = { \time 5/8 \set Timing.beatStructure = 2,2,1 }
TurkAksagiBars = \usulBars 8 2,3

TurkAksagiPattern = \drummode {
  kdl4^\DUM
  kdh4_\TEK kdh8_\TEK
}

TurkAksagiVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE
  kdh8_\TEK kdh_\KA kdh16_\TE kdh_\KE
}

%%%%%%%%%% Yürük Semâî: 3+3

YurukSemai = { \time 6/8 \set Timing.beatStructure = 3,3 \beamGroups 1/16 4,2,4,2 }

YurukSemaiPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl8^\DUM kdh4_\TEK
}

YurukSemaiVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdh8_\TEK kdh_\KA
}

%%%%%%%%%% Sengin Semâî: 3+3

SenginSemai = { \time 6/4 \quarterBeams }
SenginSemaiEight = { \time 6/8 \set Timing.beatStructure = 2,1,1,2 \beamGroups 1/16 2,2,2,2,2,2 }

SenginSemaiPattern = \drummode {
  kdl4^\DUM kdh_\TEK kdh_\TEK
  kdl4^\DUM kdh2_\TEK
}

%%%%%%%%%% Devr-i Hindî: 3+4

DevriHindi = { \time 7/8 \set Timing.beatStructure = 2,1,2,2 }
% For short usuls: no line break at the dotted barline.
DevriHindiBars = { s4. \bar "!" \noBreak s2 }

DevriHindiPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl4^\DUM
  kdh4_\TEK
}

DevriHindiVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME
  kdh8_\TEK kdh_\KA
}

DevriHindiVelveleTwo = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DUM
  kdh8_\TEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Devr-i Tûran: 4+3

DevriTuran = { \time 7/8 \set Timing.beatStructure = 2,2,2,1 }

DevriTuranPattern = \drummode {
  kdl4^\DUM
  kdh4_\TEK
  kdh4._\TEK
}

DevriTuranVelvele = \drummode {
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE
  kdh8_\TE kdh_\KE kdh16_\TE kdh_\KE
}

%%%%%%%%%% Düyek: 4+4

Duyek = { \time 8/8 \set Timing.beatStructure = 2,2,2,2 }
DuyekBars = \usulBars 8 4,4

DuyekPattern = \drummode {
  kdl8^\DUM kdh4_\TEK kdh8_\TEK
  kdl4^\DUM kdh_\TEK
}

DuyekVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE kdh8_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DUM kdh_\HEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Ağır Düyek: 4+4

AgirDuyek = { \time 8/4 \quarterBeams }
AgirDuyekBars = \usulBars 4 4,4

AgirDuyekVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
}

%%%%%%%%%% Müsemmen: 3+2+3

Musemmen = { \time 8/8 \set Timing.beatStructure = 3,2,3 }

MusemmenPattern = \drummode {
  kdl4.^\DUM
  kdh4_\TEK
  kdh4._\TEK
}

MusemmenVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdh8_\TEK kdh_\KA
  kdh8_\TEK kdh_\KA kdh16_\TE kdh_\KE
}

%%%%%%%%%% Aksak: 4+5

Aksak = { \time 9/8 \set Timing.beatStructure = 2,2,2,2,1 }
% For short usuls: no line break at the dotted barline.
AksakBars = { s2 \bar "!" \noBreak s8*5 }

AksakPattern = \drummode {
  kdl4^\DUM
  kdl8^\TE kdh_\KE
  kdl4^\DUM
  kdh4_\TEK kdh8_\TEK
}

AksakVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE
  kdh8_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DUM
  kdh4_\TEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Ağır Aksak: 4+5

AgirAksak = { \time 9/4 \quarterBeams }
AgirAksakBars = \usulBars 4 4,5

AgirAksakPattern = \drummode {
  kdl2^\DUM
  kdl4^\TE kdh_\KA
  kdl2^\DUM
  kdh2_\TEK kdh4_\TEK
}

AgirAksakVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM
  kdh2_\TEK kdh8_\TE kdh_\KE
}

%%%%%%%%%% Çifte Sofyan: 4+5

CifteSofyanPattern = \drummode {
  kdl4^\DUM
  kdh4_\TEK
  kdl4^\DUM
  kdh4._\TEK
}

CifteSofyanVelvele = \drummode {
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh16_\TE kdh_\KE
}

%%%%%%%%%% Evfer: 4+5

Evfer = { \time 9/8 \set Timing.beatStructure = 2,2,2,3 \beamGroups 1/16 4,4,4,4,2 }

EvferPattern = \drummode {
  kdl4^\DUM
  kdl8^\TE kdh_\KE
  kdl4^\DUM
  kdh8_\TEK kdh4_\TEK
}

EvferVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE
  kdh8_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DUM
  kdh8_\TEK kdh4_\TEK
}

%%%%%%%%%% Raks Aksağı: 5+4

RaksAksagi = { \time 9/8 \set Timing.beatStructure = 2,3,2,2 }

RaksAksagiPattern = \drummode {
  kdl4^\DUM
  kdh4._\TEK
  kdl4^\DUM
  kdh4_\TEK
}

RaksAksagiVelvele = \drummode {
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh16_\TE kdh_\KE
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE
}

%%%%%%%%%% Tamzara

Tamzara = { \time 9/8 \set Timing.beatStructure = 2,2,2,1,2 \beamGroups 1/16 4,4,4,4,2 }

%%%%%%%%%% Karşılama

Karsilama = { \time 9/8 \set Timing.beatStructure = 2,2,2,2,1 }

%%%%%%%%%% Oynak

Oynak = { \time 9/8 \set Timing.beatStructure = 2,1,2,2,2 }

%%%%%%%%%% Zeybek

Zeybek = { \time 9/8 \set Timing.beatStructure = 2,2,2,2,1 }
AgirZeybek = { \time 9/4 \quarterBeams }

%%%%%%%%%% Aksak Semâi: 5+5

AksakSemai = { \time 10/8 \set Timing.beatStructure = 2,1,2,2,2,1 }

AksakSemaiPattern = \drummode {
  kdl4^\DUM kdl8^\TE
  kdh4_\KA
  kdl4^\DUM
  kdh4_\TEK kdh8_\TEK
}

AksakSemaiVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE kdh8_\TEK
  kdh8_\KA kdh16_\TE kdh_\KE
  kdl16^\DU kdh_\ME kdl8^\DUM
  <kdl kdh>4_\HEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Curcuna: 5+5

Curcuna = { \time 10/8 \set Timing.beatStructure = 2,1,2,2,2,1 }
CurcunaSixteen = { \time 10/16 \set Timing.beatStructure = 3,2,2,3 }

CurcunaPattern = \drummode {
  kdl4^\DUM kdl8^\TE
  kdh4_\KA
  kdl4^\DUM
  kdh4_\TEK kdh8_\TEK
}

%%%%%%%%%% Lenk Fahte: 6+4

LenkFahte = { \time 10/4 \quarterBeams }
LenkFahteBars = \usulBars 4 6,4
LenkFahteEight = { \time 10/8 }
LenkFahteEightBars = \usulBars 8 6,4

%%%%%%%%%% Çenber Ağır: 4+4+4

CenberAgir = { \time 12/4 \quarterBeams }
CenberAgirBars = \usulBars 4 4,4,4

%%%%%%%%%% Âyîn Devr-i Revânı: 3+4+3+4

AyinDevriRevani = { \time 14/8 \set Timing.beatStructure = 2,1,2,2,2,1,2,2 }
AyinDevriRevaniBars = \usulBars 8 3,4,3,4

AyinDevriRevaniPattern = \drummode {
  kdl4.^\DUM
  kdl4^\DUM kdh_\TEK
  kdl4.^\DUM
  kdh4_\TEK kdh_\TEK
}

AyinDevriRevaniVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdh_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DU kdh_\ME
  kdh8_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Nim Berefşân: 3+5+4+4

NimBerefsan = { \time 16/8 \set Timing.beatStructure = 2,2 }
NimBerefsanBars = \usulBars 8 3,5,4,4
NimBerefsanFour = { \time 16/4 \quarterBeams }
NimBerefsanFourBars = \usulBars 4 3,5,4,4

%%%%%%%%%% Çifte Düyek: 4+4+4+4

CifteDuyek = { \time 16/4 \quarterBeams }
CifteDuyekBars = \usulBars 4 4,4,4,4

CifteDuyekPattern = \drummode {
  kdl2^\DUM kdh1_\TEK kdh2_\TEK
  kdl2^\DUM kdl^\DUM
  kdh2_\TEK kdl4^\TE kdh_\KE
}

CifteDuyekVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh8_\TE kdh_\KE
  kdl4^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
}

%%%%%%%%%% Fahte: 4+6+6+4

Fahte = { \time 20/4 \quarterBeams }
FahteBars = \usulBars 4 4,6,6,4
AgirFahte = { \time 20/2 \quarterBeams }
AgirFahteBars = \usulBars 2 4,6,6,4

FahtePattern = \drummode {
  kdl2^\DUM kdl4^\DUM kdl^\DUM
  kdh2_\TEK kdh_\TEK kdh_\TEK
  kdl2^\DUM kdh_\TA <kdl kdh>_\HEK
  kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
}

FahteVelvele = \drummode {
  kdl4^\DUM kdl8^\DU kdh_\ME kdl4^\DUM kdl^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdh4_\TE kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

FahteVelveleTwo = \drummode {
  kdl4^\DUM kdl^\DUM kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh_\TE kdh_\KE kdh_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Çenber: 4+4+6+6+4

Cenber = { \time 24/4 \quarterBeams }
CenberBars = \usulBars 4 4,4,6,6,4
AgirCenber = { \time 24/2 \quarterBeams }
AgirCenberBars = \usulBars 2 4,4,6,6,4

CenberPattern = \drummode {
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl2^\DUM kdl4^\DUM kdl^\DUM
  kdh2_\TEK kdh_\TEK kdh_\TEK
  kdl2^\DUM kdh_\TA <kdl kdh>_\HEK
  kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
}

CenberVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdl8^\DU kdh_\ME kdl4^\DUM kdl^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

CenberVelveleTwo = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdl^\DUM kdh8_\TE kdh_\KE kdh_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdl^\DU kdh_\ME kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Nim Sakîl: 4+6+6+4+4

NimSakil = { \time 24/4 \quarterBeams }
NimSakilBars = \usulBars 4 4,6,6,4,4

%%%%%%%%%% Devr-i Revân: 5+4+4+5+4+4

BesteDevriRevan = { \time 26/4 \quarterBeams }
BesteDevriRevanBars = \usulBars 4 5,4,4,5,4,4

%%%%%%%%%% Evsat: 5+4+4+5+4+4

Evsat = { \time 26/8 \set Timing.beatStructure = 2,2,1 }
EvsatBars = \usulBars 8 5,4,4,5,4,4

%%%%%%%%%% Devr-i Kebîr: 6+4+4+6+4+4

DevriKebir = { \time 28/4 \quarterBeams }
DevriKebirBars = \usulBars 4 6,4,4,6,4,4
DevriKebirFourteen = { \time 14/4 \quarterBeams }
DevriKebirFourteenBars = \usulBars 4 7,7
DevriKebirFourteenTwo = { \time 14/2 \quarterBeams }

DevriKebirPattern = \drummode {
  kdl2^\DUM kdl^\DUM kdh_\TEK
  kdl1^\DUM
  kdh1_\TEK
  kdh1_\TEK kdl2^\DUM
  kdh1_\TEK
  kdl4^\TE kdh_\KA kdl^\TE kdh_\KA
}

DevriKebirPatternTwo = \drummode {
  kdl2^\DUM kdl^\DUM kdh_\TEK
  kdl4^\DUM kdh_\TEK kdl8^\TE kdh_\KE kdl4^\DUM
  kdh2_\TEK kdh_\TEK
  kdh2_\TEK kdl^\DUM kdl^\DUM
  kdh2_\TA <kdl kdh>_\HEK
  kdl4^\TE kdh_\KA kdl^\TE kdh_\KA
}

DevriKebirVelvele = \drummode {
  kdl4^\DUM kdl^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdl4^\DUM kdh_\TEK
  kdh8_\TE kdh_\KE kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdl8^\DU kdh_\ME kdl4^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdl8^\DU kdh_\ME kdl4^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

DevriKebirVelveleTwo = \drummode {
  kdl4^\DUM kdh_\TEK kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdl4^\DUM
  <kdl kdh>2_\HEK <kdl kdh>_\HEK
  <kdl kdh>4_\HEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE kdl^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

DevriKebirVelveleThree = \drummode {
  kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdl4^\DUM
  <kdl kdh>2_\TEK <kdl kdh>_\TEK
  <kdl kdh>4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE kdl^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Muzaaf Devr-i Kebîr: two Devr-i Kebîrs

MuzaafDevriKebir = { \time 28/4 \quarterBeams }
MuzaafDevriKebirBars = \usulBars 4 4,4,4,4,4,4,4

MuzaafDevriKebirVelvele = {
  \DevriKebirVelvele
  \drummode {
    <kdl kdh>4_\HEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh8_\TE kdh_\KE kdh4_\TEK
    kdh4_\KA kdh8_\TE kdh_\KE kdl4^\DU kdh_\ME
    kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh4_\TEK kdh_\KA
    kdh4_\TEK kdh_\KA kdl^\DU kdh_\ME kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
    kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
    kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  }
}

%%%%%%%%%% Remel: 4+6+4+6+4+4

Remel = { \time 28/2 \quarterBeams }
RemelBars = \usulBars 2 4,6,4,6,4,4
RemelFour = { \time 28/4 \quarterBeams }
RemelFourBars = \usulBars 4 4,6,4,6,4,4

%%%%%%%%%% Hafîf: 4, eight times

Hafif = { \time 32/4 \quarterBeams }
HafifBars = \usulBars 4 4,4,4,4,4,4,4,4
HafifEight = { \time 32/8 \set Timing.beatStructure = 2,2,2,2,2,2,2,2 }
HafifEightBars = \usulBars 8 16,16

HafifPattern = \drummode {
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdl^\DUM kdh_\TEK
  kdl4^\DUM kdh_\TEK kdl^\DUM kdl^\DUM
  kdh2_\TEK kdl4^\TE kdh_\KE
}

HafifPatternTwo = \drummode {
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdl^\DUM kdh_\TEK kdl8^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdl8^\TE kdh_\KE kdl4^\DUM
  kdh4_\TA <kdl kdh>_\HEK kdl8^\TE kdh_\KE kdl^\TE kdh_\KE
}

HafifVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh4_\TEK kdh_\KA
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DU kdh_\ME kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE <kdl kdh>4_\HEK kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Muhammes: 4, eight times

Muhammes = { \time 32/4 \quarterBeams }
MuhammesBars = \usulBars 4 4,4,4,4,4,4,4,4
MuhammesSixteenFour = { \time 16/4 \quarterBeams }
MuhammesSixteenFourBars = \usulBars 4 4,4,4,4
MuhammesSixteenTwo = { \time 16/2 \quarterBeams }
MuhammesSixteenTwoBars = \usulBars 2 4,4,4,4

MuhammesPattern = \drummode {
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl2^\DUM kdh_\TEK
  kdl2^\DUM kdl^\DUM
  kdh2_\TEK kdl4^\TE kdh_\KE
  kdl2^\DUM kdh_\TEK
  kdl4^\TE kdh_\KE kdl2^\DUM
  kdh2_\TA <kdl kdh>_\HEK
  kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
}

MuhammesVelvele = \drummode {
  kdl4^\DUM kdl^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdl4^\DU kdh_\ME kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  <kdl kdh>2_\HEK <kdl kdh>_\HEK
  <kdl kdh>4_\HEK kdh8_\TEK kdh_\KE kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh_\TE kdh_\KE kdh_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Berefşân: 6+6+4+4+4+4+4

Berefsan = { \time 32/4 \quarterBeams }
BerefsanBars = \usulBars 4 6,6,4,4,4,4,4

BerefsanPattern = \drummode {
  kdl1^\DUM kdh2_\TEK
  kdl1^\DUM kdh2_\TEK
  kdl1^\DUM
  kdl2^\DUM kdh_\TEK
  kdl2^\DUM kdl^\TEK
  kdh2_\TA <kdl kdh>_\HEK
  kdl4^\TEK kdh_\KA kdl^\TEK kdh_\KA
}

BerefsanVelvele = \drummode {
  kdl4^\DUM kdl^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdl^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Sakîl: 4+6+4+6+6+6+4+4+4+4

Sakil = { \time 48/4 \quarterBeams }
SakilBars = \usulBars 4 4,6,4,6,6,6,4,4,4,4
AgirSakil = { \time 48/2 \quarterBeams }
AgirSakilBars = \usulBars 2 4,6,4,6,6,6,4,4,4,4

SakilPattern = \drummode {
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl8^\DUM kdh_\TEK kdl16^\TE kdh_\KE kdl8^\DUM kdh2_\TEK kdh_\TEK
  kdl2^\DUM kdl^\DUM kdh_\TEK
  kdl2^\DUM kdh_\TEK kdh_\TEK
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdl^\DUM kdh_\TEK kdl8^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdl8^\TE kdh_\KE kdl4^\DUM
  kdh4_\TA kdh_\HEK kdl8^\TE kdh_\KE kdl^\TE kdh_\KE
}

AgirSakilPattern = \drummode {
  kdl1^\DUM kdl2^\TE kdh_\KE
  kdl1^\DUM kdl2^\TE kdh_\KE kdl^\TE kdh_\KE
  kdl1^\DUM kdl2^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdl8^\TE kdh_\KE kdl4^\DUM kdh1_\TEK kdh_\TEK
  kdl1^\DUM kdl^\DUM kdh_\TEK
  kdl1^\DUM kdh_\TEK kdh_\TEK
  kdl1^\DUM kdl2^\TE kdh_\KE
  kdl2^\DUM kdl^\DUM kdh_\TEK kdl4^\TE kdh_\KE
  kdl2^\DUM kdh_\TEK kdl4^\TE kdh_\KE kdl2^\DUM
  kdh2_\TA kdh_\HEK kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
}

%%%%%%%%%% Hâvi: 4+4+6+6, then 4 eleven times

Havi = { \time 64/4 \quarterBeams }
HaviBars = \usulBars 4 4,4,6,6,4,4,4,4,4,4,4,4,4,4,4

HaviPattern = \drummode {
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
  kdl2^\DUM kdh_\TEK
  kdl2^\DUM kdl^\DUM
  kdl4^\TE kdh_\KE kdl^\TE kdh_\KE
  kdl2^\DUM kdl4^\TE kdh_\KE
  kdl4^\DUM kdl^\DUM kdh2_\TEK
  kdl4^\TE kdh_\KE kdl2^\DUM
  kdh2_\TEK kdl4^\TE kdh_\KE
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl4^\DUM kdh_\TEK kdh2_\TEK
  kdl4^\DUM kdh_\TEK kdl^\DUM kdl^\DUM
  kdh2_\TEK kdl4^\TE kdh_\KE
}

%%%%%%%%%% Darb-ı Fetîh

DarbiFetih = { \time 88/4 \quarterBeams }
DarbiFetihBars = \usulBars 4 4,6,4,4,4,4,6,6,4,4,6,4,4,4,4,4,4,4,4,4

%%%%%%%%%% Darbeyn: two Remels and a Muhammes

Darbeyn = { \time 28/2 \quarterBeams }
DarbeynBars = {
  \time 28/2 \quarterBeams
  \RemelBars \RemelBars
  \time 32/4 \quarterBeams
  \MuhammesBars
}

%%%%%%%%%% Zencîr: Çifte Düyek, Fahte, Çenber, Devr-i Kebîr, Berefşân

Zencir = { \time 120/4 \quarterBeams }

ZencirVelvele = {
  \CifteDuyekVelvele
  \FahteVelvele
  \CenberVelvele
  \DevriKebirVelvele
  \BerefsanVelvele
}

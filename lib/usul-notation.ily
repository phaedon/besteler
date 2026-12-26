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
%%   \HafifKantemir  the pattern in Kantemir's treatise, in shorter note values
%%
%% A number at the end of a name (Eight, Four, Two...) is for the same usul in other note
%% values. The website's usul page reads the patterns from this file; see site/usuls.py.

\version "2.26.0"

%%%%%%%%%% Syllables

% A syllable under or over a stroke. In the shorter usuls, the vowels show how many beats
% the stroke lasts: düm, düüm, düüüm.
syllable =
#(define-scheme-function (text) (string?)
   #{ \markup \fontsize #-2 \halign #-0.5 $text #})

DUM = \syllable "düm"
DUUM = \syllable "düüm"
DUUUM = \syllable "düüüm"
DUUUUM = \syllable "düüüüm"
DU = \syllable "dü"
DUU = \syllable "düü"
ME = \syllable "me"
MEE = \syllable "mee"
TEK = \syllable "tek"
TEEK = \syllable "teek"
TEEEK = \syllable "teeek"
TE = \syllable "te"
TEE = \syllable "tee"
KE = \syllable "ke"
KEE = \syllable "kee"
KA = \syllable "kâ"
KAA = \syllable "kââ"
TA = \syllable "ta"
TAA = \syllable "taa"
HEK = \syllable "hek"
HEEK = \syllable "heek"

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

SemaiKantemir = \drummode {
  kdl8 kdh kdh kdl kdh4
}

%%%%%%%%%% Sofyân: 4

Sofyan = { \numericTimeSignature \time 4/4 \quarterBeams }

SofyanPattern = \drummode {
  kdl2^\DUUM kdh4_\TE kdh_\KE
}

SofyanVelvele = \drummode {
  kdl4^\DUUM kdh8_\TE kdh_\KE kdh4_\TEEK kdh_\KAA
}

%%%%%%%%%% Türk Aksağı: 2+3

TurkAksagi = { \time 5/8 \set Timing.beatStructure = 2,2,1 }
TurkAksagiBars = \usulBars 8 2,3

TurkAksagiPattern = \drummode {
  kdl4^\DUUM
  kdh4_\TEEK kdh8_\TEK
}

TurkAksagiVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE
  kdh8_\TEK kdh_\KA kdh16_\TE kdh_\KE
}

%%%%%%%%%% Yürük Semâî: 3+3

YurukSemai = { \time 6/8 \set Timing.beatStructure = 2,1,2,1 \beamGroups 1/16 4,2,2,4 }

YurukSemaiPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl8^\DUM kdh4_\TEEK
}

YurukSemaiVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdh8_\TEK kdh_\KA
}

%%%%%%%%%% Sengin Semâî: 3+3

SenginSemai = { \time 6/4 \quarterBeams }
SenginSemaiEight = { \time 6/8 \set Timing.beatStructure = 2,1,1,2 }

SenginSemaiPattern = \drummode {
  kdl4^\DUM kdh_\TEK kdh_\TEK
  kdl4^\DUM kdh2_\TEEK
}

%%%%%%%%%% Devr-i Hindî: 3+4

DevriHindi = { \time 7/8 \set Timing.beatStructure = 2,1,2,2 }
% For short usuls: no line break at the dotted barline.
DevriHindiBars = { s4. \bar "!" \noBreak s2 }

DevriHindiPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl4^\DUUM
  kdh4_\TEEK
}

DevriHindiVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl8^\DU kdh_\ME
  kdh8_\TEK kdh_\TEK
}

DevriHindiVelveleTwo = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl16^\DU kdh_\ME kdl8^\DUM
  kdh8_\TEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Devr-i Tûran: 4+3

DevriTuran = { \time 7/8 \set Timing.beatStructure = 2,2,2,1 }
DevriTuranSixteen = { \time 7/16 \set Timing.beatStructure = 4,3 }

DevriTuranPattern = \drummode {
  kdl4^\DUUM
  kdh4_\TEEK
  kdh4._\TEEEK
}

DevriTuranVelvele = \drummode {
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE
  kdh8_\TE kdh_\KE kdh16_\TE kdh_\KE
}

%%%%%%%%%% Düyek: 4+4

Duyek = { \time 8/8 \set Timing.beatStructure = 1,2,1,2,2 \beamGroups 1/16 4,4,4,4 }
DuyekBars = \usulBars 8 4,4

DuyekPattern = \drummode {
  kdl8^\DUM kdh4_\TEEK kdh8_\TEK
  kdl4^\DUUM kdh_\TEEK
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

AgirDuyekPattern = \drummode {
  kdl4^\DUM kdh2_\TEEK kdh4_\TEK
  kdl2^\DUUM kdh_\TEEK
}

%%%%%%%%%% Müsemmen: 3+2+3

Musemmen = { \time 8/8 \set Timing.beatStructure = 2,1,2,3 }

MusemmenPattern = \drummode {
  kdl4.^\DUUUM
  kdh4_\TEEK
  kdh4._\TEEEK
}

MusemmenVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdh8_\TEK kdh_\KA
  kdh8_\TEK kdh_\KA kdh16_\TE kdh_\KE
}

%%%%%%%%%% Aksak: 4+5

Aksak = { \time 9/8 \set Timing.beatStructure = 2,2,2,2,1 }
AksakSixteen = { \time 9/16 \set Timing.beatStructure = 2,2,2,3 }
% For short usuls: no line break at the dotted barline.
AksakBars = { s2 \bar "!" \noBreak s8*5 }

AksakPattern = \drummode {
  kdl4^\DUUM
  kdl8^\TE kdh_\KE
  kdl4^\DUUM
  kdh4_\TEEK kdh8_\TEK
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
  kdl2^\DUUM
  kdl4^\TE kdh_\KE
  kdl2^\DUUM
  kdh2_\TEEK kdh4_\TEK
}

AgirAksakVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl4^\DUM
  kdh2_\TEK kdh8_\TE kdh_\KE
}

AgirAksakPatternTwo = \drummode {
  kdl2^\DUUM kdh_\TEEK
  kdl2^\DUUM
  kdh2_\TEEK kdh4_\TEK
}

%%%%%%%%%% Çifte Sofyan: 4+5

CifteSofyanPattern = \drummode {
  kdl4^\DUUM
  kdh4_\TEEK
  kdl4^\DUUM
  kdh4._\TEEEK
}

CifteSofyanVelvele = \drummode {
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE
  kdl8^\DU kdh_\ME
  kdh8_\TE kdh_\KE kdh16_\TE kdh_\KE
}

%%%%%%%%%% Evfer: 4+5

Evfer = { \time 9/8 \set Timing.beatStructure = 2,2,2,1,2 }

EvferPattern = \drummode {
  kdl4^\DUUM
  kdl8^\TE kdh_\KE
  kdl4^\DUUM
  kdh8_\TEK kdh4_\TEEK
}

EvferVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE
  kdh8_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DUM
  kdh8_\TEK kdh4_\TEEK
}

%%%%%%%%%% Raks Aksağı: 5+4

RaksAksagi = { \time 9/8 \set Timing.beatStructure = 2,3,2,2 }

RaksAksagiPattern = \drummode {
  kdl4^\DUUM
  kdh4._\TEEEK
  kdl4^\DUUM
  kdh4_\TEEK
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

Karsilama = { \time 9/8 \set Timing.beatStructure = 2,2,2,1,2 }

%%%%%%%%%% Oynak

Oynak = { \time 9/8 \set Timing.beatStructure = 2,1,2,2,2 }

%%%%%%%%%% Zeybek

Zeybek = { \time 9/8 \set Timing.beatStructure = 2,2,2,2,1 }
AgirZeybek = { \time 9/4 \quarterBeams }

%%%%%%%%%% Aksak Semâi: 5+5

AksakSemai = { \time 10/8 \set Timing.beatStructure = 2,1,2,2,2,1 }

AksakSemaiPattern = \drummode {
  kdl4^\DUUM kdl8^\TE
  kdh4_\KAA
  kdl4^\DUUM
  kdh4_\TEEK kdh8_\TEK
}

AksakSemaiVelvele = \drummode {
  kdl8^\DUM kdh16_\TE kdh_\KE kdh8_\TEK
  kdh8_\KA kdh16_\TE kdh_\KE
  kdl16^\DU kdh_\ME kdl8^\DUM
  <kdl kdh>4_\HEEK kdh16_\TE kdh_\KE
}

%%%%%%%%%% Curcuna: 5+5

Curcuna = { \time 10/8 \set Timing.beatStructure = 2,1,2,2,2,1 }
CurcunaSixteen = { \time 10/16 \set Timing.beatStructure = 3,2,2,3 }

CurcunaPattern = \drummode {
  kdl4^\DUUM kdl8^\TE
  kdh4_\KAA
  kdl4^\DUUM
  kdh4_\TEEK kdh8_\TEK
}

%%%%%%%%%% Ağır Aksak Semâî: 5+5

AgirAksakSemai = { \time 10/4 \quarterBeams }
AgirAksakSemaiBars = \usulBars 4 5,5

AgirAksakSemaiPattern = \drummode {
  kdl2^\DUUM kdl4^\TE
  kdh2_\KAA
  kdl2^\DUUM
  kdh2_\TEEK kdh4_\TEK
}

%%%%%%%%%% Çeng-i Harbi: 2+2+3+3

CengiHarbi = { \time 10/8 \set Timing.beatStructure = 1,1,1,1,1,1,1,1,1,1 }
CengiHarbiBars = \usulBars 8 2,2,3,3

CengiHarbiPattern = \drummode {
  kdl8^\DUM kdh_\TEK
  kdl8^\DUM kdh_\TEK
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl8^\DUM kdh_\TEK kdh_\TEK
}

%%%%%%%%%% Nim Fahte: 6+4

NimFahte = { \time 10/8 \set Timing.beatStructure = 2,2,2,2,2 }
NimFahteBars = \usulBars 8 6,4

%%%%%%%%%% Lenk Fahte: 6+4

LenkFahte = { \time 10/4 \quarterBeams }
LenkFahteBars = \usulBars 4 6,4
LenkFahteEight = { \time 10/8 \set Timing.beatStructure = 2,2,2,2,2 }
LenkFahteEightBars = \usulBars 8 6,4

LenkFahtePattern = \drummode {
  kdl2^\DUUM kdh2._\TEEEK kdl4^\DUM
  kdh2_\TEEK kdl4^\TE kdh_\KE
}

%%%%%%%%%% Tek Vuruş: 5+6

TekVurus = { \time 11/8 \set Timing.beatStructure = 2,2,1,2,2,2 }
TekVurusBars = \usulBars 8 5,6

TekVurusPattern = \drummode {
  kdl4^\DUUM kdh_\TEEK kdh8_\TEK
  kdl4^\DUUM kdh_\TEEK kdh_\TEEK
}

%%%%%%%%%% Firenkçîn: 3+3+2+2+2

Firenkcin = { \time 12/8 \set Timing.beatStructure = 1,2,1,2,1,1,1,1,1,1 }
FirenkcinBars = \usulBars 8 3,3,2,2,2
FirenkcinFour = { \time 12/4 \quarterBeams }
FirenkcinFourBars = \usulBars 4 3,3,2,2,2

FirenkcinPattern = \drummode {
  kdl8^\DUM kdl4^\DUUM
  kdl8^\DUM kdl4^\DUUM
  kdl8^\TE kdh_\KE
  kdl8^\TE kdh_\KE
  kdl8^\TE kdh_\KE
}

FirenkcinFourPattern = \drummode {
  kdl4^\DUM kdl2^\DUUM
  kdl4^\DUM kdl2^\DUUM
  kdl4^\TE kdh_\KE
  kdl4^\TE kdh_\KE
  kdl4^\TE kdh_\KE
}

%%%%%%%%%% İkiz Aksak: 7+5

IkizAksak = { \time 12/8 \set Timing.beatStructure = 1,1,1,2,2,2,2,1 }
IkizAksakBars = \usulBars 8 7,5

IkizAksakPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK kdl4^\DUUM kdh_\TEEK
  kdl4^\DUUM kdh_\TEEK kdh8_\TEK
}

%%%%%%%%%% Nim Çenber: 4+6+2

NimCenber = { \time 12/8 \set Timing.beatStructure = 2,1,1,2,2,2,1,1 }
NimCenberBars = \usulBars 8 4,6,2
NimCenberFour = { \time 12/4 \quarterBeams }
NimCenberFourBars = \usulBars 4 4,6,2

NimCenberPattern = \drummode {
  kdl4^\DUUM kdl8^\TE kdh_\KE
  kdl4^\DUUM kdl^\TAA <kdl kdh>_\HEEK
  kdl8^\TE kdh_\KE
}

NimCenberFourPattern = \drummode {
  kdl2^\DUUM kdl4^\TE kdh_\KE
  kdl2^\DUUM kdl^\TAA <kdl kdh>_\HEEK
  kdl4^\TE kdh_\KE
}

%%%%%%%%%% Bileşik Sofyân: 6+6

BilesikSofyan = { \time 12/8 \set Timing.beatStructure = 3,3,3,3 }
BilesikSofyanBars = \usulBars 8 6,6

%%%%%%%%%% Çenber Ağır: 4+4+4

CenberAgir = { \time 12/4 \quarterBeams }
CenberAgirBars = \usulBars 4 4,4,4

%%%%%%%%%% Nim Evsat: 5+4+4

NimEvsat = { \time 13/8 \set Timing.beatStructure = 1,1,1,2,4,4 }
NimEvsatBars = \usulBars 8 5,4,4

NimEvsatPattern = \drummode {
  kdl8^\TE kdh_\KE kdl^\TE kdh4_\KAA
  kdl2^\DUUUUM
  kdl2^\DUUUUM
}

%%%%%%%%%% Şarkı Devr-i Revânı: 3+4+4+2

SarkiDevriRevani = { \time 13/8 \set Timing.beatStructure = 1,1,1,2,2,2,2,1,1 }
SarkiDevriRevaniBars = \usulBars 8 3,4,4,2
SarkiDevriRevaniFour = { \time 13/4 \quarterBeams }
SarkiDevriRevaniFourBars = \usulBars 4 3,4,4,2

SarkiDevriRevaniPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl4^\DUUM kdh_\TEEK
  kdl4^\DUUM kdh_\TEEK
  kdl8^\TE kdh_\KE
}

SarkiDevriRevaniFourPattern = \drummode {
  kdl4^\DUM kdh_\TEK kdh_\TEK
  kdl2^\DUUM kdh_\TEEK
  kdl2^\DUUM kdh_\TEEK
  kdl4^\TE kdh_\KE
}

%%%%%%%%%% Bektaşî Devr-i Revânı: 4+5+4

BektasiDevriRevani = { \time 13/8 \set Timing.beatStructure = 2,1,1,2,2,1,2,1,1 }
BektasiDevriRevaniBars = \usulBars 8 4,5,4

BektasiDevriRevaniPattern = \drummode {
  kdl4^\DUUM kdh8_\TE kdh_\KE
  kdl4^\DUUM kdh_\TEEK kdh8_\TEK
  kdl4^\DUUM kdh8_\TE kdh_\KE
}

%%%%%%%%%% Âyîn Devr-i Revânı: 3+4+3+4

AyinDevriRevani = { \time 14/8 \set Timing.beatStructure = 2,1,2,2,2,1,2,2 }
AyinDevriRevaniSixteen = { \time 14/16 \set Timing.beatStructure = 3,4,3,4 }
AyinDevriRevaniBars = \usulBars 8 3,4,3,4

AyinDevriRevaniPattern = \drummode {
  kdl4.^\DUUUM
  kdl4^\DUUM kdh_\TEEK
  kdl4.^\DUUUM
  kdh4_\TEEK kdh_\TEEK
}

AyinDevriRevaniVelvele = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdh_\TEK kdh_\KA
  kdl16^\DU kdh_\ME kdl8^\DU kdh_\ME
  kdh8_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Devr-i Revân: 7+7

DevriRevan = { \time 14/8 \set Timing.beatStructure = 2,1,2,2,1,2,2,2 }
DevriRevanBars = \usulBars 8 7,7

DevriRevanKantemir = \drummode {
  kdl8. kdl8 kdh
  kdl8. kdh8 kdh
}

%%%%%%%%%% Raksân: 3+5+4+3

Raksan = { \time 15/8 \set Timing.beatStructure = 1,1,1,2,1,2,2,2,1,2 }
RaksanBars = \usulBars 8 3,5,4,3

RaksanPattern = \drummode {
  kdl8^\DUM kdh_\TEK kdh_\TEK
  kdl4^\DUUM kdh8_\TE kdh4_\KAA
  kdl4^\DUUM kdh_\TEEK
  kdl8^\TE kdh4_\KAA
}

%%%%%%%%%% Nim Berefşân: 3+5+4+4

NimBerefsan = { \time 16/8 \set Timing.beatStructure = 2,1,2,1,2,2,2,2,2 }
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

CifteDuyekPatternTimucin = \drummode {
  kdl2^\DUM kdh1_\TEK kdh2_\TEK
  kdl4^\DUM kdl^\DUM kdh1_\TEK kdl4^\TE kdh_\KE
}

CifteDuyekVelveleTimucin = \drummode {
  kdl4 kdl kdh8 kdh kdh kdh kdh4 kdh kdh kdh
  kdl8 kdh kdl kdh kdh kdh kdh kdh kdh4 kdh kdh kdh
}

%%%%%%%%%% Fer: 4+4+4+4

Fer = { \time 16/4 \quarterBeams }
FerBars = \usulBars 4 4,4,4,4

FerPattern = \drummode {
  kdl2 kdl4 kdh
  kdl2 kdh
  kdl4 kdh kdl8 kdh kdl4
  kdh2 kdl8 kdh kdl kdh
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

FahteKantemir = \drummode {
  kdl4 kdh kdh8 kdl kdh4 kdh16 kdh kdh kdh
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
  kdl2^\DUM kdh_\TEK <kdl kdh>_\HEK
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

CenberVelveleThree = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdl^\DUM kdl8^\TE kdh_\KE kdl^\TE kdh_\KE
  kdh8_\TE kdh_\KE kdh_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh_\TE kdh_\KE kdh_\TE kdh_\KE kdl^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

CenberKantemir = \drummode {
  kdl8 kdl16 kdh kdl8 kdl kdh4 kdh8 kdl kdh4 kdh16 kdh kdh kdh
}

AgirCenberVelvele = \drummode {
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdl^\DUM kdl^\DUM <kdl kdh>_\HEK kdh8_\TE kdh_\KE
  kdl4^\DUU kdh_\MEE kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  <kdl kdh>2_\HEEK <kdl kdh>_\HEEK <kdl kdh>4_\HEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdl4^\DUM kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh8_\TE kdh_\KE
  kdl4^\DUU kdh_\MEE kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  <kdl kdh>2_\HEEK <kdl kdh>_\HEEK <kdl kdh>4_\HEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
}

%%%%%%%%%% Nim Sakîl: 4+6+6+4+4

NimSakil = { \time 24/4 \quarterBeams }
NimSakilBars = \usulBars 4 4,6,6,4,4

NimSakilPattern = \drummode {
  kdl2 kdl4 kdh
  kdl2 kdl4 kdh kdl kdh
  kdl2 kdl4 kdh kdl8 kdh kdl4
  kdh1
  kdl4 kdh kdl kdh
}

NimSakilKantemir = \drummode {
  kdl4 kdh8 kdh
  kdl4 kdh8 kdh kdh kdh
  kdl4 kdh8 kdh kdl4
  kdh2
  kdh8 kdh kdh kdh
}

%%%%%%%%%% Devr-i Revân: 5+4+4+5+4+4

BesteDevriRevan = { \time 26/4 \quarterBeams }
BesteDevriRevanBars = \usulBars 4 5,4,4,5,4,4

BesteDevriRevanPattern = \drummode {
  kdl1 ~ kdl4
  kdl1
  kdh1
  kdl1 ~ kdl4
  kdl1
  kdh1
}

%%%%%%%%%% Evsat: 5+4+4+5+4+4

Evsat = { \time 26/8 \set Timing.beatStructure = 2,2,1 }
EvsatBars = \usulBars 8 5,4,4,5,4,4

EvsatPattern = \drummode {
  kdl8 kdh kdl kdh4
  kdl4 kdh
  kdl4 kdl
  kdh4 kdl8 kdh4
  kdl2
  kdl2
}

EvsatKantemir = \drummode {
  kdh16 kdh kdh kdh8
  kdl8 kdh
  kdl8 kdl
  kdh16 kdh kdh kdh8
  kdl4
  kdl4
}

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

% One cycle over 14 whole notes, twice as long as in 28/4.
DevriKebirFourteenOne = { \time 14/1 \quarterBeams }
DevriKebirFourteenOneBars = \usulBars 1 3,2,2,3,2,2

DevriKebirKantemir = \drummode {
  kdl8 kdl kdh
  kdl4
  kdh4
  kdh8 kdl kdl
  kdh4
  kdh16 kdh kdh kdh
}

DevriKebirKantemirTwo = \drummode {
  kdl4 kdl kdh
  kdl2
  kdh4 kdl
  kdl4 kdh2
  kdh4 kdh
  kdh4 kdh
}

DevriKebirKantemirFeldman = \drummode {
  kdl8 kdl kdh
  kdl4
  kdh8 kdl
  kdl8 kdh4
  kdh8 kdh
  kdh8 kdh
}

DevriKebirVelveleFaisal = \drummode {
  kdl4 kdh kdl kdl8 kdl kdh4 r
  kdl4 kdh kdh kdl8 kdl
  <kdl kdh>4 r <kdl kdh> r
  <kdl kdh>4 r kdh kdh kdl r
  kdh4 kdh kdl r
  kdh4 r kdh kdh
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

MuzaafDevriKebirVelveleTwo = \drummode {
  kdl4^\DUM kdl^\DUM kdh_\TEK kdh8_\TE kdh_\KE kdl4^\DUM kdh_\TEK
  kdh8_\TE kdh_\KE kdl4^\DUM kdh_\TEK kdh8_\TE kdh_\KE
  kdh4_\TEK kdh_\KA kdh8_\TE kdh_\KE kdl4^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh8_\TE kdh_\KE kdl4^\DUM
  kdh4_\TEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  <kdl kdh>4_\HEK kdh8_\TE kdh_\KE kdh4_\TEK kdh_\KA kdh8_\TE kdh_\KE kdh4_\TEK
  kdh4_\KA kdh8_\TE kdh_\KE kdl4^\DU kdh_\ME
  kdl8^\DU kdh_\ME kdl^\DU kdh_\ME kdh4_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdl^\DU kdh_\ME kdl8^\DU kdh_\ME kdl^\DU kdh_\ME
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
  kdh4_\TEK kdh_\KA kdh_\TEK kdh_\KA
}

%%%%%%%%%% Remel: 4+6+4+6+4+4

Remel = { \time 28/2 \quarterBeams }
RemelBars = \usulBars 2 4,6,4,6,4,4
RemelFour = { \time 28/4 \quarterBeams }
RemelFourBars = \usulBars 4 4,6,4,6,4,4

RemelPattern = \drummode {
  kdl2 kdl4 kdh
  kdl2 kdl4 kdh kdl kdh
  kdl2 kdl4 kdh
  kdl2 kdl kdh
  kdl4 kdh kdl kdl
  kdh2 kdl4 kdh
}

RemelPatternTwo = \drummode {
  kdl2 kdl4 kdh
  kdl2 kdl4 kdh kdl kdh
  kdl2 kdl4 kdh
  kdl8 kdh kdl4 kdh2 kdh
  kdl4 kdh kdl kdl
  kdh2 kdl8 kdh kdl kdh
}

RemelKantemir = \drummode {
  kdl4 kdh8 kdh
  kdl4 kdh8 kdh kdh kdh
  kdl4 kdh8 kdh
  kdl4 kdh kdh
  kdl8 kdh kdl kdl
  kdh4 kdh16 kdh kdh kdh
}

%%%%%%%%%% Hafîf: 4, eight times

Hafif = { \time 32/4 \quarterBeams }
HafifBars = \usulBars 4 4,4,4,4,4,4,4,4
HafifTwo = { \time 16/2 \quarterBeams }
HafifTwoBars = \usulBars 2 2,2,2,2,2,2,2,2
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

HafifVelveleTwo = \drummode {
  kdl4 kdh8 kdh kdh4 kdh
  kdl8 kdh kdh kdh kdh4 kdh
  kdl4 kdl kdh kdh8 kdh
  kdl8 kdh kdh kdh kdh4 kdh
  kdl4 kdl kdh kdh8 kdh
  kdl8 kdh kdl kdh kdh kdh kdh kdh
  kdl8 kdh kdh kdh kdh4 kdh
  kdh4 kdh kdh kdh
}

HafifKantemir = \drummode {
  kdl8^\DUM kdh_\TEK kdh4_\TEEK
  kdl8^\DUM kdh_\TEK kdh4_\TEEK
  kdl4^\DUUM kdh8_\TE kdh_\KE
  kdl8^\DUM kdh_\TEK kdh4_\TEEK
  kdl4^\DUUM kdh8_\TE kdh_\KE
  kdl8^\DUM kdl^\DUM kdh_\TEK kdh16_\TE kdh_\KE
  kdl8^\DUM kdh_\TEK kdh16_\TE kdh_\KE kdl8^\DUM
  kdh4_\TEEK kdh16_\TE kdh_\KE kdh_\TE kdh_\KE
}

HafifPatternThree = \drummode {
  kdl4 kdh kdh2
  kdl4 kdh kdh2
  kdl2 kdl4 kdh
  kdl4 kdh kdh2
  kdl2 kdl4 kdh
  kdl4 kdl kdh kdl8 kdh
  kdl4 kdh kdl8 kdh kdl4
  kdh2 kdl8 kdh kdl kdh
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

MuhammesVelveleTwo = \drummode {
  kdl4 kdh8 kdh kdh4 kdh
  kdl4 kdl8 kdl kdh4 kdh8 kdh
  kdl4 kdh8 kdh kdl4 kdl8 kdl
  kdh4 kdh8 kdh kdh4 kdh
  kdl4 kdh8 kdh kdh4 kdh
  kdh4 kdh kdl kdl8 kdl
  kdh4 kdh8 kdh kdh4 kdh
  kdh4 kdh kdh kdh
}

MuhammesKantemir = \drummode {
  kdl8 kdh16 kdh
  kdl8 kdh
  kdl8 kdl
  kdh8 kdh16 kdh
  kdl8 kdh
  kdh16 kdh kdl8
  kdh4
  kdh16 kdh kdh kdh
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

BerefsanEight = { \time 32/8 \set Timing.beatStructure = 2,2,2,2,2,2,2,2,2,2,2,2,2,2,2,2 }
BerefsanEightBars = \usulBars 8 6,6,4,4,4,4,4

BerefsanPatternTwo = \drummode {
  kdl2^\DUM kdh4_\TEK
  kdl2^\DUM kdh4_\TEK
  kdl2^\DUM
  kdl4^\DUM kdh_\TEK
  kdl4^\DUM kdl^\DUM
  kdh2_\TEK
  kdl4^\TE kdh_\KE
}

BerefsanKantemir = \drummode {
  kdl4^\DUUM kdh8_\TEK
  kdl4^\DUUM kdh8_\TEK
  kdl4^\DUUM
  kdl8^\DUM kdh_\TEK
  kdl8^\DUM kdl^\DUM
  kdh4_\TEEK
  kdh16_\TE kdh_\KE kdh_\TE kdh_\KE
}

BerefsanVelveleTimucin = \drummode {
  kdl2 kdl kdh
  kdh8 kdh kdh kdh kdh4 kdh kdh kdh
  kdl4 kdh kdl8 kdh kdl kdh
  kdh8 kdh kdh kdh
  kdh4 kdh kdh kdh
  <kdl kdh>2 <kdl kdh>4 kdh8 kdh
  kdh4 kdh kdh kdh kdh kdh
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

SakilKantemir = \drummode {
  kdl4 kdh8 kdh
  kdl4 kdh8 kdh kdh kdh
  kdl4 kdh8 kdh
  kdl4 kdh kdh
  kdl4 kdl kdh
  kdl4 kdh kdh
  kdl4 kdh8 kdh
  kdl8 kdl kdh kdh16 kdh
  kdl8 kdh kdh16 kdh kdl8
  kdh4 kdh16 kdh kdh kdh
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

ZencirVelveleTwo = {
  \CifteDuyekVelveleTimucin
  \FahteVelveleTwo
  \CenberVelveleTwo
  \DevriKebirVelveleThree
  \BerefsanVelveleTimucin
}

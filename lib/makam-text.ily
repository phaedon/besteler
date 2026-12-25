%% Words with their Turkish letters, for titles and headings. The names of makams, forms,
%% usuls, composers and poets are in names.toml.
%%
%% By Adam Good, 2007.
%%
%% The website reads this file too, so keep each definition on one line; see
%% site/make_index.py.

\version "2.26.0"

%%%%%%%%%% Labels in the heading

MuzikText = "Müzik:"
BesteCompText = "Beste:"
GufteText = "Güfte:"
SozText = "Söz: "
UsuluText = "Usûlü:"
UsulText = "usûlü"
ForFasilText = "(for fasıl)"
NafizText = "Nafiz"

%%%%%%%%%% Sections

HaneText = "Hâne"
HaneyeText = "Hâneye"

%%%%%%%%%% Tetrachords and pentachords

DortlusuText = "Dörtlüsü"
BeslisiText = "Beşlisi"

RastDortlusu = \markup { \RastTextLC \DortlusuText }
RastBeslisi = \markup { \RastTextLC \BeslisiText }
BuselikDortlusu = \markup { \BuselikTextLC \DortlusuText }
BuselikBeslisi = \markup { \BuselikTextLC \BeslisiText }
UssakDortlusu = \markup { \UssakTextLC \DortlusuText }
HuseyniBeslisi = \markup { \HuseyniTextLC \BeslisiText }

%%%%%%%%%% Prefixes of note names

KabaText = "Kaba"
DikText = "Dik"
NimText = "Nîm"
TizText = "Tîz"
KabaNimText = "Kaba nîm"
KabaDikText = "Kaba dik"
TizNimText = "Tîz nîm"
TizDikText = "Tîz dik"

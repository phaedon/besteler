\version "2.26.0"

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% MAKAM MUSIC-PAPER-SETTINGS BEGIN
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

date = #(strftime "%d.%m.%Y" (localtime (current-time)))

#(define (create-page-number-stencil layout props arg)
   (if (eq? (ly:output-def-lookup layout 'print-page-number) #t)
       (interpret-markup layout props arg)
       empty-stencil))

#(define (skip-two-page-numbers layout props arg)
   (if (or (> (chain-assoc-get 'page:page-number props -1)
              (+ (ly:output-def-lookup layout 'first-page-number) 1))
           (eq? (ly:output-def-lookup layout 'print-first-page-number) #t))
       (create-page-number-stencil layout props arg)
       empty-stencil))

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%% Paper Defs
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

\layout {
  \context {
    \Score
    % Small bar numbers at the start of each line. They take up no room, so that they
    % never move the music or add a page. A number in brackets means that the line goes on
    % with a bar from the line before, as in long usuls.
    barNumberVisibility = #first-bar-number-invisible
    \override BarNumber.font-size = #-3
    \override BarNumber.outside-staff-priority = ##f
    \override BarNumber.Y-extent = #empty-interval
    \override BarNumber.vertical-skylines = ##f
  }
}

\paper {
  property-defaults.fonts.serif = "Times"
  property-defaults.fonts.sans = "Times"
  property-defaults.fonts.typewriter = "Times"


%%%%% MARGINS...IMPORTANT FOR MY BOOK, TURN ON FOR letter BOOK!!!
  %% Bazel also makes A4 versions, by defining paperSize before the score.
  #(set-paper-size (if (defined? 'paperSize) paperSize "letter"))
  

  oddFooterMarkup=##f
  oddHeaderMarkup=##f

  %% First system indent
  noindent = 0\mm
  smallindent = 5\mm
  largeindent = 20\mm
  indent = \noindent

  print-page-number = ##f % default is ##f

  bookTitleMarkup =\markup {
    \column {
      \fill-line {
        \fontsize #6.5
        \fromproperty #'header:titleUC
      }
      \fill-line {
        \fontsize #0.5
        \fromproperty #'header:subtitleText
      }
      \fill-line {
        \column {
          \left-align {
            \fontsize #-1.0
            \fromproperty #'header:usulname
          }
          \left-align {
            \fontsize #-1.0
            \fromproperty #'header:tempopiece
            \fromproperty #'header:musicsource
          }
        }
        \column {
          \right-align {
            \fontsize #-1.0
            \fromproperty #'header:composername
          }
          \right-align {
            \fontsize #-1.0
            \fromproperty #'header:poetname \hspace #0
          }
        }
      }
    }
  }

  oddHeaderMarkup = \markup
  \fill-line
  {
    \line {
      \unless \on-first-page \fromproperty #'header:titleLC
      \unless \on-first-page "- p"
      \unless \on-first-page \fromproperty #'page:page-number-string
      \on-the-fly #skip-two-page-numbers \fromproperty #'page:page-number-string
    }
  }

  evenHeaderMarkup = \markup
  \fill-line
  {
    \line {
      \on-the-fly #skip-two-page-numbers \fromproperty #'page:page-number-string
      \unless \on-first-page \fromproperty #'header:titleLC "- p" \fromproperty #'page:page-number-string
    }
  }
}

\header {
  tagline = ""
  copyright = ""
}

%%%%%%%%%%%%%%%%%%%% END %%%%%%%%%%%%%%%%%%%%%%%%%%%%%
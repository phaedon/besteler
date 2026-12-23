% Loaded before each score when making its first-line image for the website.
% Leaves out blocks of text such as the full lyrics, which LilyPond would
% otherwise put under the first line.
#(define (toplevel-text-handler . _) #f)
#(define (book-text-handler . _) #f)
#(define (bookpart-text-handler . _) #f)

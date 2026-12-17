#lang racket

; GigFinder

(struct user (username password type) #:mutable) ; one account
(struct concert (id band date time venue cost status) #:mutable) ; one concert

(define users '()) ; every account goes here
(define concerts '()) ; every concert goes here
(define favourites '()) ; what fans saved
(define number 1) ; number for the next concert (starting at zero looks inconvenient) 


; ---- accounts ----

; account type is "band" or "fan"
(define register
  (λ (username password type) ; the inputs from struct
    (define taken #f) ; assumes the name is available when creating an account
    (for ((u users)) ; looks at every account using a for loop
      (when (equal? (user-username u) username) ; is this account's username the same as the one entered?
        (set! taken #t))) ; if it is, then the name is taken
    (if taken ; was the name taken?
        (displayln "Username taken") ; yes, so say so
        (begin ; no, so do both of the next two lines
          (set! users (cons (user username password type) users)) ; add the new account to the front of the list
          (displayln "Account registered"))))) ; then say it worked

; checks if the username, password and type match an account
(define login
  (λ (username password type) ; the inputs from struct
    (define found #f) ; assume that the user has not been found yet
    (for ((u users)) ; looks at every account using a for loop
      (when (and (equal? (user-username u) username) ; when the username matches
                 (equal? (user-password u) password) ; and when the password matches
                 (equal? (user-type u) type)) ; and when the account type; band or fan matches
        (set! found #t))) ; then it has been found
    found)) ; then returns either true or false

; tells the user if their login worked
(define signin
  (λ (username password type) ; the same inputs as login
    (displayln (if (login username password type) ; checks if the login details match an account
                   "Login successful" ; if yes, then it says it worked
                   "Login failed")))) ; if no, then it says it failed

; ---- bands ----

; band adds a concert listing
(define add
  (λ (band password date time venue cost) ; the inputs from struct
    (if (login band password "band") ; only a band account can do so, not a fan
        (begin ; login is fine, so do all three lines
          (set! concerts (cons (concert number band date time venue cost "Available") concerts)) ; adds the concert to the list
          (displayln (string-append "Concert added with ID " (number->string number))) ; tells the band the ID it was given
          (set! number (+ number 1))) ; the next concert added gets a new ID of plus 1
        (displayln "Login failed, concert not added")))) ; wrong details or not a band

; can this band change this listing?
(define owns?
  (λ (c band password id) ; the inputs from struct
    (and (login band password "band") ; checks if the user is logged in as a band
         (equal? (concert-id c) id) ; checks using ID if its the concert the band wants to change
         (equal? (concert-band c) band)))) ; checks if that concert listing is indeed theirs

; if indeed theirs, the the band can change the details
(define edit
  (λ (band password id date time venue cost) ; the inputs from struct
    (define done #f) ; assume nothing has been changed yet
    (for ((c concerts)) ; go through the concerts using a for loop
      (when (owns? c band password id) ; finds the one they want from their listings
        (set-concert-date! c date) ; applies a new date
        (set-concert-time! c time) ; applies a new time
        (set-concert-venue! c venue) ; applies a new venue
        (set-concert-cost! c cost) ; applies a new price
        (set! done #t))) ; remember that a change was made
    (displayln (if done "Concert updated" "Could not edit, check your login and ID")))) ; tells the band what happened

; band can cancel a concert
(define cancel
  (λ (band password id) ; the inputs from struct
    (define done #f) ; assume nothing has been cancelled yet
    (for ((c concerts)) ; go through the concerts using a for loop
      (when (owns? c band password id) ; the app finds the one they want to cancel
        (set-concert-status! c "Cancelled") ; mark it cancelled
        (set! done #t))) ; remember that it worked
    (displayln (if done "Concert cancelled" "Could not cancel, check your login and ID")))) ; tells the band what happened

; band can say a concert is fully booked
(define full
  (λ (band password id) ; the inputs from struct
    (define done #f) ; assume nothing has been changed yet
    (for ((c concerts)) ; go through the concerts using a for loop
      (when (owns? c band password id) ; the app finds the one they want to mark as F.B.
        (set-concert-status! c "Fully Booked") ; mark it fully booked
        (set! done #t))) ; remember that it worked
    (displayln (if done "Concert marked as fully booked" "Could not update, check your login and ID")))) ; tells the band what happened

; ---- searching ----

; prints the concert listing we are searching for
(define show
  (λ (c) ; parameter to be used in for loop to find the concerts
    (printf "ID: ~a\n" (concert-id c)) ; the id number
    (printf "Band: ~a\n" (concert-band c)) ; band name
    (printf "Date: ~a\n" (concert-date c)) ; date
    (printf "Time: ~a\n" (concert-time c)) ; time
    (printf "Venue: ~a\n" (concert-venue c)) ; venue
    (printf "Cost: ~a\n" (concert-cost c)) ; price of ticket
    (printf "Status: ~a\n\n" (concert-status c)))) ; status then a gap to look nice

; find a concert listing using band name
(define bands
  (λ (band) ; the input from struct
    (for ((c concerts)) ; check each concert using a for loop
      (when (equal? (concert-band c) band) ; band names match
        (show c))))) ; print the listing

; find a concert listing using the date
(define dates
  (λ (date) ; the input from struct
    (for ((c concerts)) ; check each concert using a for loop
      (when (equal? (concert-date c) date) ; dates match
        (show c))))) ; print the listing

; find a concert listing using the venue's name
(define venues
  (λ (venue) ; the input from struct
    (for ((c concerts)) ; check each concert using a for loop
      (when (equal? (concert-venue c) venue) ; venue names match
        (show c))))) ; print the listing

; ---- fans ----

; fan can save a concert listing to their list of favourites
(define save
  (λ (fan password id) ; the inputs from struct
    (cond ; checks each problem in order, the first true one wins
      ((not (login fan password "fan")) (displayln "Login failed, only fans can save concerts")) ; wrong details or not a fan
      ((or (< id 1) (>= id number)) (displayln "No concert with that ID")) ; the ID doesnt exist
      ((member (list fan id) favourites) (displayln "You already saved that concert")) ; its in the list already
      (else ; nothing was wrong, so do these
       (set! favourites (cons (list fan id) favourites)) ; save the listing to their favourites to front of list
       (displayln "Concert saved to your favourites"))))) ; tell the fan it worked

; fan can look at their list of favourites
(define mylist
  (λ (fan password) ; the inputs from struct
    (define count 0) ; how many saved concerts have been shown so far
    (if (login fan password "fan") ; the user must be a fan, otherwise it won't work
        (begin ; login is fine, so do the next two parts
          (for ((c concerts)) ; check each concert using a for loop
            (when (member (list fan (concert-id c)) favourites) ; if the concert is saved
              (show c) ; then it is shown/printed
              (set! count (+ count 1)))) ; add 1 to the count
          (when (= count 0) (displayln "You have no saved concerts"))) ; nothing to show
        (displayln "Login failed, only fans can view favourites")))) ; if wrong details or not a fan

; fan can remove a concert lisiting from their list of favourites
(define delete
  (λ (fan password id) ; the inputs from struct
    (cond ; checks each problem in order, the first true one wins
      ((not (login fan password "fan")) (displayln "Login failed, only fans can remove concerts")) ; wrong details or not a fan
      ((not (member (list fan id) favourites)) (displayln "That concert is not in your favourites")) ; nothing to remove
      (else ; nothing was wrong, so do these
       (set! favourites (remove (list fan id) favourites)) ; take desired listing off the list
       (displayln "Concert removed from your favourites"))))) ; tell the fan it worked

; ---- gui ----

(require racket/gui) ; tools for windows and buttons, etc.
(define window (new frame% (label "GigFinder") (width 450))) ; the main window

; makes an iput field or a typing box and gives back a function that reads it
(define box
  (λ (text) ; the label (changeable)
    (define b (new text-field% (parent window) (label text))) ; the typing box itself
    (λ () (send b get-value)))) ; reads whats typed

; all the input fields
(define name (box "Username")) ; the username of the user
(define pass (box "Password")) ; the password of the user
(define type (new choice% (parent window) (label "Type") (choices '("band" "fan")))) ; type of user account
(define id (box "Concert ID")) ; the ID of the concert listing
(define band (box "Band")) ; name of the band for searching
(define date (box "Date")) ; date of the concert, also for searching 
(define time (box "Time")) ; time of the concert
(define venue (box "Venue")) ; venue of the concert, also for searching
(define cost (box "Cost")) ; cost of the concert tickets
(define num (λ () (or (string->number (id)) 0))) ; changes concert ID from string to number

; panels - rows of buttons + results screen
(define row1 (new horizontal-panel% (parent window))) ; band buttons
(define row2 (new horizontal-panel% (parent window))) ; search buttons
(define row3 (new horizontal-panel% (parent window))) ; fan buttons
(define output (new text-field% (parent window) (label "") (style '(multiple)) (min-height 200))) ; results

; makes a button that is functionable
(define button
  (λ (row text action) ; which row it goes in, which text it shows, what action it does
    (new button% (parent row) (label text) ; puts that button in that row and labels it
         (callback (λ (b e) (send output set-value (with-output-to-string action))))) ; when button is clicked
    ; b is the button clicked and e is the click event 
    (void))) ; stops the button being printed

; all the buttons
(button row1 "Login" (λ () (signin (name) (pass) (send type get-string-selection)))) ; checks login
(button row1 "Register" (λ () (register (name) (pass) (send type get-string-selection)))) ; creates new account
(button row1 "Add" (λ () (add (name) (pass) (date) (time) (venue) (cost)))) ; adds a new concert listing to list
(button row1 "Edit" (λ () (edit (name) (pass) (num) (date) (time) (venue) (cost)))) ; change details of concert
(button row1 "Cancel" (λ () (cancel (name) (pass) (num)))) ; mark as cancelled
(button row1 "Full" (λ () (full (name) (pass) (num)))) ; mark as fully booked
(button row2 "Find band" (λ () (bands (band)))) ; search by band
(button row2 "Find date" (λ () (dates (date)))) ; search by date
(button row2 "Find venue" (λ () (venues (venue)))) ; search by venue
(button row3 "Save" (λ () (save (name) (pass) (num)))) ; saves concert listing to favourites
(button row3 "Favourites" (λ () (mylist (name) (pass)))) ; see saved concert listings
(button row3 "Remove" (λ () (delete (name) (pass) (num)))) ; take away a concert listing from list

(send window show #t) ; opens the window
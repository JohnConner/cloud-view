(in-package :ast-graph)

;;; What set phrases mean. A phrase that is spoken becomes a command of control.lisp and its
;;; argument. Anything else means nothing, so talking to someone else does no harm. Because no
;;; word has to come first, a phrase is always all that was said, and a single everyday word
;;; doesn't start a run, or stop one by the way.

(defparameter *small-numbers*
  '("zero" "one" "two" "three" "four" "five" "six" "seven" "eight" "nine" "ten" "eleven" "twelve"
    "thirteen" "fourteen" "fifteen" "sixteen" "seventeen" "eighteen" "nineteen"))

(defparameter *tens* '("twenty" "thirty" "forty" "fifty" "sixty" "seventy" "eighty" "ninety"))

(defun word-value (word)
  "The number that WORD is, or NIL."
  (or (position word *small-numbers* :test #'string=)
      (let ((ten (position word *tens* :test #'string=))) (and ten (* 10 (+ 2 ten))))
      (and (<= 1 (length word) 4) (every #'digit-char-p word) (parse-integer word))))

(defun spoken-number (text)
  "The number that TEXT is, in digits or in words like: a hundred and eighty. Or NIL."
  (let ((words (remove "and" (uiop:split-string (substitute #\Space #\- text)) :test #'string=))
        (total 0) (last nil))
    (dolist (word words (and last total))
      (let ((value (word-value word)))
        (cond ((and (string= word "a") (null last)) (setf last :a))
              ((and (string= word "hundred") (or (null last) (eq :a last) (< 0 total 10)))
               (setf total (* 100 (max 1 total)) last 100))
              ((null value) (return nil))
              ;; Twenty five is one number, but five twenty is not.
              ((or (null last) (and (integerp last) (< value last) (member last '(100 20 30 40 50 60 70 80 90))
                                    (not (and (< last 100) (> value 9)))))
               (incf total value)
               (setf last value))
              (t (return nil)))))))

(defparameter *vague-numbers*
  '("minus" "negative" "half" "quarter" "point" "thousand" "million" "few" "couple" "several" "many")
  "What makes something a number that SPOKEN-NUMBER doesn't know.")

(defun spoken-times (text)
  "How often TEXT says, like: three times, twice, 3 x. That is an argument like 3 times. If it is a
number, but no whole one, it is kept as it was said, so that the command can refuse it. NIL if TEXT
has no number, because then it may be a name: compile times."
  (or (ppcre:register-groups-bind (word) ("^(once|ones|twice)(?: more| again)?$" text)
        (if (string= word "twice") "2 times" "1 times"))
      (ppcre:register-groups-bind (said unit) ("^(.*?\\d|.+(?= ))(?: more)? ?(times?|[x×])$" text)
        (let* ((said (ppcre:regex-replace "^(?:by|for) (?=.)" (ppcre:regex-replace " more$" said "")
                                          ""))
               ;; 1,000 without its comma
               (digits (if (ppcre:scan "^\\d{1,3}(?: \\d{3})+$" said) (remove #\Space said) said))
               (words (uiop:split-string (substitute #\Space #\- said))))
          (flet ((number-p (word)
                   (or (word-value word) (string= "hundred" word)
                       (ppcre:scan "^\\d[\\d./]*$" word)
                       (member word *vague-numbers* :test #'string=))))
            (cond ((ppcre:scan "^\\d+$" digits) (format nil "~D times" (parse-integer digits)))
                  ;; Two and four are easily written as other words. To x is no number, though.
                  ((and (string= "times" unit) (member said '("to" "too") :test #'string=)) "2 times")
                  ((and (string= "times" unit) (string= "for" said)) "4 times")
                  ((ppcre:scan "^(?:a |one )?thousand$" said) "1000 times")
                  ((and (some #'number-p words)
                        (every (lambda (word)
                                 (or (number-p word) (member word '("" "a" "and" "of") :test #'string=)))
                               words))
                   (format nil "~A times" (or (spoken-number said) said)))))))))

(defun plain-words (text)
  "TEXT as the recognizer wrote it, in small letters, without punctuation and politeness."
  (let* ((text (string-downcase text))
         ;; What it writes for sounds: (wind blowing), [BLANK_AUDIO]
         (text (ppcre:regex-replace-all "\\([^)]*\\)|\\[[^\\]]*\\]" text " "))
         (text (ppcre:regex-replace-all "[°]" text " degrees "))
         (text (ppcre:regex-replace-all "%" text " percent "))
         (text (substitute #\Space #\— text))
         ;; A dot inside a name stays: main.lisp
         (text (ppcre:regex-replace-all "[,;:!?\"“”]|\\.(?=\\s|$)" text " "))
         (text (ppcre:regex-replace-all "(^|\\s)'|'(?=\\s|$)" text " "))
         (text (squeeze text)))
    (loop for shorter = (ppcre:regex-replace
                         "^(?:please|okay|ok|hey|now|and|can you|could you|cloud ?view) | (?:please|now|for me|thanks|thank you)$"
                         text "")
          until (string= shorter text) do (setf text shorter))
    text))

(defun with-older-words (text)
  "TEXT with zoom in for magnify, which means the same, as *PHRASES* has it. What Parakeet writes
sometimes has no space after it: MagnifyRecords.list"
  (ppcre:regex-replace "^magnify(?!ing)(?: in(?= on ))? ?(?=(.?))" text
                       (lambda (match next)
                         (declare (ignore match))
                         (if (string= "" next) "zoom in" "zoom in "))
                       :simple-calls t))

(defparameter *movement-verbs*
  "(?:(pan|pair|move|scroll)(?: the view)?|(rotate|turn|spin)(?: it)?|(polar) (?:rotate|rotation|turn|spin))"
  "Panning, turning, and turning up or down. Pair up three times is how pan may be written.")

(defun plain-movement (text)
  "TEXT, from PLAIN-WORDS, with only those dashes left that make a number smaller than zero. One with
a space after it is a pause that was written down. One right after a word, like rotate-90, stays, and
then it is no command: that could mean either, and to turn the wrong way is worse."
  (let ((text (plain-minus text)))
    (loop for (dash plain) in '(("−" "-") ("(?:^|\\s)[-–]+(?=\\s|$)" " ")
                                ;; 90-degree
                                ("(?<=\\d)-(?=[a-z])" " "))
          do (setf text (ppcre:regex-replace-all dash text plain)))
    (squeeze text)))

(defun spoken-amount (text)
  "The number that TEXT is, below zero with minus or negative before it. Or NIL."
  (multiple-value-bind (number below)
      (ppcre:regex-replace "^(?:(?:minus|negative) -?|-)(?=\\w)" text "")
    (let ((number (spoken-number number))) (and number (if below (- number) number)))))

(defun spoken-movement (verb rest)
  "The command and the argument for moving the view, like: rotate, left 90 3 times. VERB is a word
like pan, turn or polar. REST is what was said after it: a side, how far and how often, in any order
that makes sense. NIL if there is anything else in it."
  (let ((rest (plain-movement rest)) (side nil) (number nil) (times nil)
        (polar (string= "polar" verb)) (pan (member verb '("pan" "pair" "move" "scroll") :test #'string=)))
    (flet ((take (expression)
             (multiple-value-bind (match groups)
                 (ppcre:scan-to-strings (format nil "(?:^| )(?:~A)(?= |$)" expression) rest)
               (when match
                 (setf rest (squeeze (ppcre:regex-replace (format nil "(?:^| )(?:~A)(?= |$)" expression)
                                                          rest " ")))
                 (if (plusp (length groups)) (aref groups 0) t)))))
      (when (and (not pan) (take "polar")) (setf polar t))
      (setf side (take (format nil "(?:to (?:the )?)?(right|left|up|down~A)"
                               (if pan "" "|(?:counter|anti)?[- ]?clockwise"))))
      (when (and side (search "clock" side))
        (setf side (if (string= "clockwise" side) side "counterclockwise")))
      ;; 90 degrees, and perhaps 3 times after that. Or one of them, which the unit tells apart.
      (multiple-value-bind (match groups)
          (ppcre:scan-to-strings (format nil "^(?:by )?(.+?) ~A(?: (.+))?$"
                                         (if pan "percent" "degrees?"))
                                 rest)
        (cond (match (setf number (spoken-amount (aref groups 0))
                           times (and (aref groups 1) (spoken-times (aref groups 1))))
                     (when (or (null number) (and (aref groups 1) (null times)))
                       (return-from spoken-movement nil)))
              ((string= "" rest))
              ((setf times (spoken-times rest)))
              ((setf number (spoken-amount (ppcre:regex-replace "^by " rest ""))))
              (t (return-from spoken-movement nil))))
      ;; Pair up, alone, is said to others too, and so is turn it.
      (when (if pan
                (and side (or number times (string/= "pair" verb)))
                (and (or side number times polar (string= "rotate" verb))
                     (or (not polar) (member side '(nil "up" "down") :test #'equal))))
        (values (if pan "pan" "rotate")
                (format nil "~A~@[ ~D~]~@[ ~A~]" (or side (if polar "up" "right")) number times))))))

(defparameter *article* "(?:(?:the|a|an|my) )?")

(defparameter *phrases*
  (let ((name "(?:(?:the|a|an) )?(?!the$)(.+)")
        ;; A small word before a name is easily left out, or not heard. Alone it is no name then,
        ;; because the rest is still missing: zoom in on
        (bare-name (format nil "(?:(?:the|a|an) )?(?!(?:(?:~A)(?: |$))+$)(.+)"
                           "on|onto|to|into|at|in|of|for|the|a|an"))
        (more (format nil " (?:(?:a|some|even|just|much|way) )*(?:~A)"
                      "more|bit|little|little more|bit more|further|farther|closer|again"))
        (to-name "(?:on|onto|to|into|at)")
        (times "(once.*|ones|twice.*|.+ ?(?:times?|[x×]))"))
    (flet ((phrase (&rest parts) (format nil "^(?:~{~A~})$" parts)))
      (list
       ;; (EXPRESSION COMMAND ARGUMENT): an argument is text, or what to do with the groups.
       (list (phrase *movement-verbs* "( .+)?") "" :movement)
       ;; Before the names. Zoom into times is how zoom in two times may be written.
       (list (phrase "zoom(?: back)? in ?" times) "zoom-in" :times)
       (list (phrase "zoom(?: back)? out " times) "zoom-out" :times)
       (list (phrase "zoom back " times) "zoom-out" :times)
       (list (phrase "zoom " times) "zoom" :times)
       (list (phrase "zoom(?: back)? out(?:" more ")?|smaller|zoom back") "zoom-out" "")
       (list (phrase "zoom(?:" more ")?") "zoom" "")
       (list (phrase "zoom(?: back)? in(?:" more ")?|larger|bigger|closer") "zoom-in" "")
       (list (phrase "zoom(?: in)?(?: " to-name ")? (?:this|it|that|the selection)")
             "zoom-on" "")
       (list (phrase "zoom(?: in)? " to-name " " name) "zoom-on" :name)
       ;; Neither what went wrong with zooming out nor a number is a name.
       (list (phrase "zoom(?> in(?= )|) (?!(?:out|back|by|\\d+)(?: |$))" bare-name)
             "zoom-on" :name)
       (list (phrase "(?:edit|open)(?: this| it| that|(?: this)? in emacs)") "edit" "")
       (list (phrase "edit " name) "edit" :name)
       (list (phrase "open (?:up )?" *article* "((?:file|function|macro|class|method|variable|parameter) .+)")
             "edit" :name)
       (list (phrase "open (?:up )?(?:the |a |another |my )?(?:project|package|system|library)") "open" "")
       (list (phrase "open (?:up )?" *article* "(?:project|package|system|library) (.+)") "open"
             :name)
       ;; Only a file ends like this, so it needs no word for what it is.
       (list (phrase "open (?:up )?" *article* "(.+(?:\\.| dot )(?:lisp|list))") "edit" :name)
       (list (phrase "(?:(?:get|give|show) me |get |run |make )?" *article*
                     "(?:(?:memory|cpu|c p u)(?: and (?:memory|cpu|c p u))? )?(?:profile|profiling)")
             "profile" "")
       (list (phrase "(?:(?:get|give|show) me |get |run |make )?" *article*
                     "(?:(?:memory|cpu|c p u)(?: and (?:memory|cpu|c p u))? )?profile "
                     "(?:(?:on|of|for) )?" bare-name)
             "profile" :name)
       (list (phrase "(?:run |start )" *article* "tests?|(?:run |start )?" *article*
                     "test (?:packages?|suite)")
             "test" "")
       (list (phrase "(?:run |show )?" *article* "(?:test )?coverage") "coverage" "")
       (list (phrase "(?:stop|end)(?: the)?(?: profile| profiling| run)?") "stop" "")
       (list (phrase "(?:switch to |show )?" *article* "(?:memory|cpu|c p u|cpu time)(?: use)?") "memory" "")
       (list (phrase "(?:show|hide) unused(?: code)?") "hide-unused" "")
       (list (phrase "(?:go |back |go back )?(?:to )?" *article* "top(?: level)?") "top" "")
       (list (phrase "(?:select|find|go to|where is|where's) " name) "select" :name)
       (list (phrase "(?:enter|go into|go in|look inside|look into)(?: this| it| that)?") "enter" "")
       (list (phrase "(?:enter|go into|go in to|look inside|look into|look in to) " name) "enter"
             :name)
       (list (phrase "(?:go|look) in " bare-name) "enter" :name)
       (list (phrase "(?:go |back |go back )?out") "out" "")
       (list (phrase "(?:go )?back") "back" "")
       (list (phrase "(?:go )?forward") "forward" "")
       (list (phrase "(?:refresh|reload)(?: " *article* "project)?|read it again") "refresh" "")
       (list (phrase "(?:fit|center|recenter|reset)(?: " *article* "(?:view|window|picture|it|to window))?")
             "fit" "")
       ;; After fitting, because to center the view is that.
       (list (phrase "(?:focus|center)(?: in)?(?: " to-name ")? (?:this|it|that|the selection)|focus")
             "focus" "")
       (list (phrase "(?:focus|center)(?: in)? " to-name " " name) "focus" :name)
       (list (phrase "(?:focus|center)(?> in(?= )|) " bare-name) "focus" :name)
       (list (phrase "(less|more) detail") "level" :name)
       (list (phrase "(?:show )?" *article* "(package|file|definition|form)s? level") "level" :plural)
       (list (phrase "(?:show )?(files|definitions|forms)") "level" :name)
       (list (phrase "show (?:me )?" *article* "(packages|classes|conditions|impact|everything)") "show"
             :name)
       (list (phrase "(?:show|hide)(?: me)? " *article* "(?:code|source(?: code)?)") "code" "")
       (list (phrase "(?:thanks|thank you)(?: (?:very much|so much|a lot|again|claude|claud|cloud|clod))*")
             "close" "")
       (list (phrase "close(?: (?:it|this|that|" *article* "(?:answer|box|popup)))?") "close" ""))))
  "What can be said, in the order to try it.")

(defparameter *command-words*
  '("view command" "Claude" "over" "cancel" "stop listening" "pan left" "pan right" "pan up"
    "pan down" "pan right three times" "pan left twice" "pan right once" "pan left once" "move to the"
    "scroll the view" "rotate" "rotate ninety degrees" "rotate minus ninety degrees"
    "rotate negative ninety degrees" "rotate to the left" "rotate polar" "rotate polar ninety degrees"
    "rotate polar up" "rotate polar down" "polar rotate" "rotate clockwise" "rotate counterclockwise"
    "rotate anti clockwise" "turn it" "spin" "degrees" "percent" "magnify" "magnify on" "magnify this"
    "magnify once" "magnify twice" "magnify three times" "zoom" "zoom in" "zoom in on"
    "zoom out" "zoom back out" "zoom onto" "zoom into" "larger" "smaller" "bigger" "closer"
    "zoom in a little more" "zoom in some more" "zoom in even closer" "zoom in just a bit"
    "zoom out much further" "zoom way out farther" "zoom in again"
    "zoom in once" "zoom in twice" "zoom in three times" "zoom out four times" "zoom in one more time"
    "focus" "focus on" "focus in on" "focus on this" "center on" "the selection"
    "edit" "edit file" "edit that in Emacs" "open up" "open project"
    "open another project"
    "open system" "open library" "get me a" "give me" "show me" "make" "memory and CPU profile"
    "profile" "profiling" "run the tests" "start the test suite" "test packages" "test coverage"
    "stop" "end the run" "switch to CPU time" "memory use" "show unused code" "hide unused code"
    "select" "find" "go to" "where is" "enter" "go into" "look inside" "look into" "go back" "go out"
    "go forward" "top level" "refresh" "reload" "read it again" "fit" "center" "recenter"
    "reset the window" "fit the picture" "less detail" "more detail" "package level" "file level"
    "definition level" "form level" "files" "definitions" "forms" "packages" "classes" "conditions"
    "impact" "everything" "show the source" "function" "macro" "class" "method" "variable"
    "parameter" "lisp" "thanks" "thank you very much" "thanks a lot" "thank you so much" "close it"
    "close the answer" "close the box" "close the popup")
  "What Parakeet should expect to hear besides names. It has each word of *PHRASES*.")

(defparameter *phrase-scanners*
  (loop for (expression . rest) in *phrases* collect (cons (ppcre:create-scanner expression) rest)))

(defun understand (text)
  "What to do for the spoken TEXT: a name of a command and an argument, or NIL."
  (let ((text (with-older-words (plain-words text))))
    (loop for (expression command argument) in *phrase-scanners*
          do (multiple-value-bind (match groups) (ppcre:scan-to-strings expression text)
               (when match
                 (when (eq :movement argument)
                   (setf (values command argument)
                         (spoken-movement (find-if #'identity groups)
                                          (or (aref groups 3) ""))))
                 (let ((argument
                         (case argument
                           (:name (aref groups 0))
                           (:times (spoken-times (aref groups 0)))
                           (:plural (format nil "~As" (aref groups 0)))
                           (t argument))))
                   (when argument (return (values command argument)))))))))

(defun begins-like-command-p (text)
  "True if TEXT, which is no command, was probably meant to be one, and not for someone else."
  (let ((words (ppcre:split "[ –-]+" (plain-words text))))
    (and (<= (length words) 8)
         (member (first words)
                 '("pan" "move" "scroll" "rotate" "turn" "spin" "polar" "magnify" "zoom" "focus"
                   "center" "edit" "open"
                   "profile" "select" "find" "enter" "go" "look" "show" "hide" "run" "switch")
                 :test #'string=)
         t)))

(defun everyday-words-p (text)
  "True if TEXT looks for something with words that are also said to others: go to bed."
  (ppcre:scan "^(?:go to|go in|look in|look into|find|where is|where's) " (plain-words text)))

(defun closing-words (text)
  "How TEXT asks to close what explains something: :THANKS, :CLOSE, or NIL if it doesn't."
  (when (equal "close" (understand text))
    (if (uiop:string-prefix-p "thank" (plain-words text)) :thanks :close)))

(defun lone-stop-p (text)
  (ppcre:scan "^(?:stop|end)(?: the)?$" (plain-words text)))

(defun lone-refresh-p (text)
  (ppcre:scan "^(?:refresh|reload)$" (plain-words text)))

(defparameter *words-that-follow*
  ;; Thanks can follow anything, and changes nothing. Hardly anyone goes on with twice after a side
  ;; and an angle, so waiting for that would only make them slower.
  (set-difference (remove-duplicates (append (loop for words in *command-words*
                                                   append (uiop:split-string words))
                                             *small-numbers* *tens* '("20"))
                                     :test #'string-equal)
                  '("thanks" "once" "twice") :test #'string=))

(defun may-go-on-p (text)
  "True if the command TEXT may be the beginning of another one. A single word always may, because
others say it too. After how many times to do it there is nothing left to say."
  (let ((text (plain-words text)))
    (multiple-value-bind (command argument) (understand text)
      (cond ((not (find #\Space text)) t)
            ((and (member command '("zoom" "zoom-in" "zoom-out" "pan" "rotate") :test #'equal)
                  (uiop:string-suffix-p argument " times"))
             nil)
            (t (some (lambda (word) (understand (format nil "~A ~A" text word)))
                     *words-that-follow*))))))

(defun understand-choice (text count)
  "The number from 1 to COUNT that TEXT is, or :NONE, or NIL if it is something else."
  (let* ((text (plain-words text))
         (number (spoken-number (ppcre:regex-replace "^(?:number|the|take|option) " text ""))))
    (cond ((and number (<= 1 number count)) number)
          ;; Short words are easily written as others.
          ((and (>= count 2) (member text '("to" "too" "number to") :test #'string=)) 2)
          ((and (>= count 4) (member text '("for" "number for") :test #'string=)) 4)
          ((member text '("none" "cancel" "never mind" "nevermind" "no" "stop") :test #'string=)
           :none))))

;;; Names that were not heard quite right

(defun edit-distance (a b)
  (let ((row (loop for j from 0 to (length b) collect j)))
    (loop for char across a
          for i from 1
          do (setf row (loop with left = i
                             for (above-left above) on row
                             for other in (coerce b 'list)
                             collect left into new
                             do (setf left (min (1+ left) (1+ above)
                                                (+ above-left (if (char= char other) 0 1))))
                             finally (return (append new (list left))))))
    (first (last row))))

(defun name-distance (said name)
  "How far SAID is from NAME, both as SPOKEN-FORM has them: from 0 to 0.4, or NIL if it is further."
  (let ((longest (max (length said) (length name))))
    ;; Most names are too long or too short, and need no closer look.
    (when (and (plusp (length name)) (<= (abs (- (length said) (length name))) (* 0.4 longest)))
      (let ((distance (/ (edit-distance said name) longest))) (and (<= distance 0.4) distance)))))

(defun closest (things distance limit)
  "Up to LIMIT of the list THINGS, by what the function DISTANCE says of them, unless that is NIL."
  (loop for (nil . thing) in (stable-sort (loop for thing in things
                                                for far = (funcall distance thing)
                                                when far collect (cons far thing))
                                          #'< :key #'car)
        repeat limit
        collect thing))

(defun similar-names (visit text &optional (limit 5))
  "The nodes whose names sound most like TEXT, the closest first."
  (multiple-value-bind (kind name) (split-kind (squeeze text))
    (let ((said (spoken-form name)))
      (closest (coerce (graph-nodes (visit-graph visit)) 'list)
               (lambda (node)
                 (and (null (node-owner node)) (or (null kind) (funcall kind node))
                      (name-distance said (spoken-form (node-label node)))))
               limit))))

(defun similar-projects (projects text &optional (limit 9))
  "Those of PROJECTS whose names sound most like TEXT, or have it in them, the closest first."
  (let ((said (spoken-form text)))
    (closest projects
             (lambda (project)
               (let ((distances (remove nil (mapcar (lambda (name) (name-distance said name))
                                                    (cons (found-said project)
                                                          (found-said-directories project))))))
                 (cond (distances (reduce #'min distances))
                       ((and (> (length said) 2) (search said (found-said project))) 0.4))))
             limit)))

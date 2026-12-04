;; Changes the working directory, as a program may.
(display "started in ")
(display (basename (getcwd)))
(newline)
(chdir "/")

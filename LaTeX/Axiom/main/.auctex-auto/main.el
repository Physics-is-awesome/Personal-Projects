;; -*- lexical-binding: t; -*-

(TeX-add-style-hook
 "main"
 (lambda ()
   (TeX-add-to-alist 'LaTeX-provided-class-options
                     '(("book" "12pt")))
   (TeX-add-to-alist 'LaTeX-provided-package-options
                     '(("fontenc" "T3" "\\@defaultenc") ("href" "") ("markdown" "") ("amsfonts" "") ("siunitx" "") ("amsmath" "") ("epigraph" "") ("amssymb" "") ("setspace" "") ("tipa" "") ("tgbonum" "") ("dirtree" "") ("hyperref" "hidelinks" "") ("textcomp" "") ("amsthm" "") ("longtable" "") ("stmaryrd" "") ("booktabs" "") ("tikz-cd" "") ("float" "") ("mathtools" "") ("bm" "") ("tabularx" "") ("tabularray" "") ("tikz" "") ("array" "") ("xy" "") ("fancyhdr" "") ("listings" "") ("xcolor" "") ("tcolorbox" "") ("graphicx" "pdftex" "") ("physics" "") ("titlesec" "") ("geometry" "width=4.375in" "height=7.0in" "top=1.0in" "papersize={5.5in,8.5in}" "width=5.0in" "papersize={7.0in,8.5in}") ("preamble" "") ("my_math" "")))
   (add-to-list 'LaTeX-verbatim-environments-local "lstlisting")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "lstinline")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "href")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "hyperimage")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "hyperbaseurl")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "nolinkurl")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "url")
   (add-to-list 'LaTeX-verbatim-macros-with-braces-local "path")
   (add-to-list 'LaTeX-verbatim-macros-with-delims-local "lstinline")
   (add-to-list 'LaTeX-verbatim-macros-with-delims-local "path")
   (TeX-run-style-hooks
    "latex2e"
    "Intro"
    "../text/part_1/part_1_intro"
    "../text/part_1/logic"
    "../text/part_1/mathematics"
    "../text/part_1/metaphysics"
    "../text/part_1/Epistemology"
    "../text/part_1/science"
    "../text/part_1/phil_phys"
    "../text/part_1/physics"
    "../text/part_1/math"
    "../text/part_1/computations"
    "../text/part_1/theology"
    "../text/part_1/ethics"
    "../text/part_1/social"
    "../text/part_1/personal"
    "../text/part_2/intro"
    "../text/part_2/textbook"
    "../text/part_2/video"
    "../text/part_2/Calculus_of_variations"
    "../text/part_2/quantum_field_theory"
    "../text/part_2/num_ham_prob"
    "../text/part_2/General_Relativity_Wald"
    "../text/part_2/kerr"
    "../text/part_2/Assumptions_of_physics"
    "../text/part_2/Gem_Num_Int"
    "../text/part_2/str_pre_algo"
    "../text/part_2/mech_sym"
    "../text/part_2/relativistic_boltzmann"
    "../text/part_2/kinetic_theory_3"
    "../text/part_2/num_gr"
    "../text/part_2/lie_diff"
    "../text/part_2/top_hydro"
    "../text/part_2/chaos_and_nonlinear"
    "../text/part_2/papers"
    "../text/part_2/colloquia"
    "../text/part_2/coding"
    "../text/part_2/Bible"
    "../text/part_2/books"
    "../text/part_2/random_read"
    "../text/part_3/intro"
    "../text/part_3/prev_work"
    "../text/part_3/Omega-X"
    "../text/part_3/Axiom"
    "../text/part_3/Linux"
    "../text/part_3/emacs"
    "../text/part_3/manim"
    "../text/part_3/website"
    "../text/part_3/Category_metriplectic"
    "../text/part_3/GW_mem"
    "../text/part_3/YouTube"
    "../text/part_3/boltz_stokes"
    "../text/part_3/Youtube_2"
    "../text/part_3/GRMDH"
    "../text/part_3/ALE_DG_MHD"
    "../text/part_3/metriplectic_numerics_overview"
    "../text/part_3/DG_CCSN"
    "../text/part_3/Planck_Earth"
    "../text/part_3/warpdrive_c"
    "../text/part_3/symplectic_Einstein"
    "../text/part_3/Youtube_Projects"
    "../text/part_3/Eudaimonia"
    "../text/part_3/NEP"
    "../text/part_3/story"
    "../text/part_3/random"
    "../text/part_4/intro"
    "../text/part_4/development"
    "../text/part_4/Metaphysics"
    "../text/part_4/Epistemology"
    "../text/part_4/ethics"
    "../text/part_4/personal_phil"
    "../text/part_5/personal_analysis"
    "../text/part_4/self-authorship"
    "../text/part_4/Philotimic"
    "../text/part_3/Hamiltonian"
    "../text/part_4/dialog"
    "../text/part_4/clarification"
    "../text/part_4/random"
    "../text/part_5/intro"
    "../text/part_5/plans"
    "../text/part_5/schedule"
    "../text/part_5/journal_intro"
    "../text/part_5/daily-notes"
    "book"
    "bk12"
    "geometry"
    "preamble"
    "my_math"))
 :latex)


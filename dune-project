(lang dune 3.7)

(name project3110)

(generate_opam_files true)

(source
 (github yourusername/3110project))

(authors "Arya Datla" "Nadia Choophungart" "Sana Khan" "Shannon Lin" "Soham Goswami")

(maintainers "Arya Datla <avd42@cornell.edu>")

(license MIT)

(package
 (name project3110)
 (synopsis "CS 3110 Project")
 (description "A longer description of your CS 3110 project")
 (depends
  ocaml
  dune
  tsdl
  tsdl-image
  tsdl-ttf
  (bisect_ppx (and (>= 2.8.0) :with-test))))

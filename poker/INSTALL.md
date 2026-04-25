INSTALLATION
1. Install OPAM: 
    https://opam.ocaml.org/doc/Install.html

2. Initialize OPAM: 
    opam init
   
    eval $(opam env)

4. Install packages:
    opam install dune ounit2

5. Clone this GitHub repository. 
    git clone https://github.coecis.cornell.edu/jg2578/3110finalproject-.git

6. Navigate to the project directory: 
    cd 3110finalproject-/poker

7. Build the project:
    dune build

8. Run the demo:
    dune exec bin/main.exe

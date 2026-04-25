INSTALLATION
1. Install OPAM: 
    https://opam.ocaml.org/doc/Install.html

2. Initialize OPAM: 
    opam init
    eval $(opam env)

3. Install packages:
    opam install dune ounit2

4. Clone this GitHub repository. 
    git clone https://github.coecis.cornell.edu/jg2578/3110finalproject-.git

5. Navigate to the project directory: 
    cd 3110finalproject-/poker

6. Build the project:
    dune build

7. Run the demo:
    dune exec bin/main.exe
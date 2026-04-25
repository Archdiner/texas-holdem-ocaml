```
INSTALLATION
1. Install OPAM: 
    https://opam.ocaml.org/doc/Install.html

2. Initialize OPAM:
   For Linux, Mac, WSL2, run:
   opam init --bare -a -y

   If OPAM is out of date, run:
   opam update

   For WSL1, run:
   opam init --bare -a -y --disable-sandboxing

3. Create an OPAM switch:
    opam switch create poker ocaml-base-compiler.5.3.0
    eval $(opam env)

4. Install OPAM packages:
    opam install -y dune ounit2

5. Clone this GitHub repository. 
    git clone https://github.coecis.cornell.edu/jg2578/3110finalproject-.git

6. Navigate to the project directory: 
    cd 3110finalproject-/poker

7. Build the project:
    dune build

8. Run the demo:
    dune exec bin/main.exe
```

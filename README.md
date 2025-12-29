# Sidewalk
This is Sidewalk, a transpiler wrapper around Fortran. This is my first ever programming language and is a work in progress. I chose to write the transpiler from scratch as a learning opportunity and I'm happy with the results so far. I'm open to any feedback. 
# How to Run
Sidewalk needs gfortran or another fortran compiler to work. For example if you run debian then:
```bash
sudo apt-get install gfortran
```
Clone the repository
```bash
git clone https://github.com/orthogonaltohumanity/Sidewalk.git
```
Then you need to compile the transpiler:
```bash
cd Sidewalk
gfortran sidewalk.f90 -o sidewalk
```
Then transpile the sidewalk code
```bash
sidewalk my_sidewalk_code.wlk
```
Compile the transpiled code
```bash
gfortran main.f90 -o my_sidewalk_program
```
And finally run the sidewalk program
```bash
./my_sidewalk_program
```
I've included a bash script in the repo that works through this process automatically. Its currently set up to transpile and run turing_proof.wlk, which is an implementation of elementary cellular automata, thus proving Turing Completeness
#Example Program
Note! In Sidewalk the user can specify the starting index for arrays! In this program the starting index for arrays is -1. 
```
_func_

_index_ -1 %Set index to -1 for example 

_func_ %Functions go here

greeting sends integer[1] to string[1] st x mapsto s{ %example function
let options be string[3]

  ;x[-1]  %Semicolins are prints

  options[-1]="Hello World"
  options[0]="How's it goin?"
  options[1]="Whats up!?"

  x[-1]>-2 =>{ %example of an if statement
      x[-1]<2 => {
	      s=options[x[-1]]
    }
  }
}

_init_

let x be integer[1]
let word be string[1]
x=-1
word = ""
map x to word with greeting %function call
;word
_uninit_

_init_

_uninit_
```

all: main

# Исполняемый файл
main: variables.o functions.o currents.o main.o electron_continuity.o ion_continuity.o Iterations.o Poisson.o Show_params.o
	gfortran variables.o functions.o currents.o main.o electron_continuity.o ion_continuity.o Iterations.o Poisson.o Show_params.o -o main.exe

# Объектные файлы
variables.o: variables.f90
	gfortran -Wall -c variables.f90

functions.o: functions.f90 variables.o
	gfortran -Wall -c functions.f90

currents.o: currents.f90 variables.o functions.o
	gfortran -Wall -c currents.f90

electron_continuity.o: electron_continuity.f90 variables.o functions.o
	gfortran -Wall -c electron_continuity.f90

ion_continuity.o: ion_continuity.f90 variables.o functions.o
	gfortran -Wall -c ion_continuity.f90

Iterations.o: Iterations.f90 variables.o
	gfortran -Wall -c Iterations.f90

Poisson.o: Poisson.f90 variables.o 
	gfortran -Wall -c Poisson.f90

Show_params.o: Show_params.f90 variables.o functions.o
	gfortran -Wall -c Show_params.f90

main.o: main.f90 Show_params.o Iterations.o variables.o functions.o currents.o
	gfortran -Wall -c main.f90

clean:
	rm -f *.o *.exe


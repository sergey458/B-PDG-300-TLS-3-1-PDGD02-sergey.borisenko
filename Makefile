##
## EPITECH PROJECT, 2021
## Makefile
## File description:
## Makefile
##

SRC 	=	DoOp.hs

EXEC	=	doop

PROG	= 	$(SRC:.h=.o)

%.o: %.hs
	ghc -o $@ $^

all:
	ghc $(PROG) -o $(EXEC)

clean:
	rm -f *~
	rm -f *#
	rm -f *.o
	rm -f *.hi

fclean: clean
	rm -f $(EXEC)

re: fclean all

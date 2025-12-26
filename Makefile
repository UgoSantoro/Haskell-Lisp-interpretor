##
## EPITECH PROJECT, 2019
## Makefile
## File description:
## Makefile of the project
##

SRC			=	./app/Main.hs				\
				./src/Hal.hs			\
				./src/Parser.hs			\
				./src/Data.hs			\
				./src/Lib.hs			\
				./src/Lispfunc.hs			\

NAME		=	hal

all			:	$(NAME)

$(NAME)		: $(SRC)
			stack build --copy-bins --local-bin-path .
			@mv $(NAME)-exe $(NAME)

clean		:
			stack clean
			rm .stack-work hal.cabal -rf

fclean		:	clean
			rm -f $(NAME)

re			:	fclean clean all

.PHONY		:	re fclean clean all

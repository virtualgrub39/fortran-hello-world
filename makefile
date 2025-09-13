all: ttt

F_FLAGS = -std=f2003

ttt: ttt.f03
	gfortran -o $@ $^ $(F_FLAGS)

clean:
	rm -rf ttt *.mod

.PHONY: clean

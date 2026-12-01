LCC = $(GBDK_HOME)bin/lcc 

PROJECTNAME = day01

BINS = $(PROJECTNAME).gb
CSOURCES := $(wildcard *.c)

all: $(BINS)

$(BINS): $(CSOURCES) input.txt
	$(LCC) $(LCCFLAGS) -o $@ $(CSOURCES)

clean:
	rm -f *.gb

run: $(PROJECTNAME).gb
	Mesen $<


DYLAN	?= $${HOME}/dylan

.PHONY: build install test dist clean distclean

build:
	deft update
	deft build asgn8-app

install: build
	mkdir -p $(DYLAN)/bin
	mkdir -p $(DYLAN)/install/asgn8/bin
	mkdir -p $(DYLAN)/install/asgn8/lib
	cp _build/bin/asgn8-app $(DYLAN)/install/asgn8/bin/asgn8
	cp -r _build/lib/lib* $(DYLAN)/install/asgn8/lib/
	ln -s -f $$(realpath $(DYLAN)/install/asgn8/bin/asgn8) $(DYLAN)/bin/asgn8

test:
	deft update
	deft test

dist: distclean install

clean:
	rm -rf _packages
	rm -rf registry
	rm -rf _build
	rm -rf _test
	rm -rf *~

distclean: clean
	rm -rf $(DYLAN)/install/asgn8
	rm -f $(DYLAN)/bin/asgn8

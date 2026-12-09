
DYLAN	?= $${HOME}/dylan

.PHONY: build install test dist clean distclean

build:
	deft update
	deft build drmg-app

install: build
	mkdir -p $(DYLAN)/bin
	mkdir -p $(DYLAN)/install/drmg/bin
	mkdir -p $(DYLAN)/install/drmg/lib
	cp _build/bin/drmg-app $(DYLAN)/install/drmg/bin/drmg
	cp -r _build/lib/lib* $(DYLAN)/install/drmg/lib/
	ln -s -f $$(realpath $(DYLAN)/install/drmg/bin/drmg) $(DYLAN)/bin/drmg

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
	rm -rf $(DYLAN)/install/drmg
	rm -f $(DYLAN)/bin/drmg

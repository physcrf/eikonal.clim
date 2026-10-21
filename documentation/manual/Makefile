SOURCES=clim.texi user-manual.texi reference-manual.texi developer-manual.texi extensions.texi chap-debugger.texi chap-inspector.texi chap-listener.texi docstrings

INCLUDES=-I docstrings -I examples -I figures

RESULTS=clim.pdf clim.info clim clim.html

VPATH=./figures

.PHONY: all clean distclean

all: $(RESULTS)

clim.info: $(SOURCES)
	makeinfo $(INCLUDES) --output clim.info clim.texi

clim.pdf: $(SOURCES)
	texi2pdf $(INCLUDES) clim.texi

clim: $(SOURCES)
	makeinfo $(INCLUDES) --html --css-include=style-multi.css clim.texi

clim.html: $(SOURCES)
	makeinfo $(INCLUDES) --html --no-split --css-include=style-common.css --css-include=style-single.css clim.texi

clean:
	rm -rf clim.cp clim.cps clim.fn clim.fns clim.toc \
		clim.tp clim.tps clim.vr clim.vrs clim.aux clim.log

distclean: clean
	rm -rf $(RESULTS)

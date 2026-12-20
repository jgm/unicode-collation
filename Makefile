TAILORINGS=$(patsubst %,data/tailorings/%.txt, af ar as az be bn ca cs cu cy da de_at_ph de_phone dsb ee eo es es_trad et fa fi fi_phone fil fo fr_ca gu ha haw he hi hr hu hy ig is ja kk kl kn ko kok lkt ln lt lv mk ml mr mt nb nn nso om or pa pl ro sa se si si_dict sk sl sq sr sv sv_refo ta te th tn to tr ug_cyrl uk ur vi vo wae wo yo zh zh_big5 zh_gb zh_pin zh_strk zh_zhu)
CJK=$(patsubst %,data/cjk/%.txt, Big5 GB2312 JISX0208 Pinyin Stroke Zhuyin)

test:
	cabal build --enable-tests -fexecutable
	cabal test unit --test-option=--hide-successes
	cabal run doctests -fdoctests --write-ghc-environment-files=always

bench:
	cabal bench --benchmark-options="+RTS -T -RTS"

clean:
	cabal clean

tailorings: $(TAILORINGS) $(CJK)

# Unicode::Collate's tailorings use DUCET 13.0.0 weights, so we
# remap them to the weights of the DUCET in data/allkeys.txt.
data/tailorings/%.txt: Unicode-Collate-1.29/Collate/Locale/%.pl allkeys-13.0.0.txt data/allkeys.txt
	awk '/^ENTRY/{exit} f; /ENTRY/{f=1}' $< > $@.tmp
	python3 scripts/remap-tailoring.py allkeys-13.0.0.txt data/allkeys.txt $@.tmp $@
	rm $@.tmp

allkeys-13.0.0.txt:
	curl -fsSL -o $@ https://www.unicode.org/Public/UCA/13.0.0/allkeys.txt

data/cjk/%.txt: Unicode-Collate-1.29/Collate/CJK/%.pm
	awk '/^__END__/{exit} f; /^__DATA__/{f=1}' $< > $@

Unicode-Collate-1.29/Collate/Locale/%.pl: Unicode-Collate-1.29.tar.gz
	tar xvzf $< $@

Unicode-Collate-1.29.tar.gz:
	wget https://cpan.metacpan.org/authors/id/S/SA/SADAHIRO/Unicode-Collate-1.29.tar.gz

lint:
	hlint src app test benchmark

.PHONY: test bench ghci clean tailorings lint

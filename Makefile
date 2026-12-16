# build.zig assembles the desk.  These targets remain for the release
# workflows in gwbtc/release and gwbtc/urbit, which run `make gw-btc` and
# read dist-gw-btc/; delete this file once they call zig directly.

.PHONY: gw-btc clean

gw-btc:
	zig build --prefix dist-gw-btc

clean:
	rm -rf dist-gw-btc

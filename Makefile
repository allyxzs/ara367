.PHONY: build test demo grafico serve clean

build:
	chmod +x bin/ara367
	./bin/ara367 --version

test: build
	./bin/ara367 test
	sh tests/testes.sh

demo: build
	./bin/ara367 demo

grafico: build
	./bin/ara367 grafico > assets/grafico.svg

serve: build
	./bin/ara367 serve

clean:
	rm -rf build

#!/bin/sh
# Verificações de integração do ARA 367 (o núcleo numérico é
# testado dentro do Standard ML, via `./bin/ara367 test`).
set -eu
DIR=$(CDPATH= cd -- "$(dirname -- "$0")/.." && pwd)
cd "$DIR"
falhas=0
total=0
confere() {
  total=$((total + 1))
  if [ "$2" != "$3" ]; then
    echo "FALHOU: $1 (obtido=$2 esperado=$3)"
    falhas=$((falhas + 1))
  fi
}
confere "versão" "$(./bin/ara367 --version)" "ARA 367 1.0.0"
confere "api-turan ex" \
  "$(./bin/ara367 api-turan 10 3 | grep -o '"ex":[0-9]*')" \
  '"ex":33'
confere "api-ekr estrela" \
  "$(./bin/ara367 api-ekr 7 3 | grep -o '"estrela":[0-9]*')" \
  '"estrela":15'
confere "api-ekr bruto" \
  "$(./bin/ara367 api-ekr 7 3 | grep -o '"bruto":[0-9]*')" \
  '"bruto":15'
confere "api-sperner máximo" \
  "$(./bin/ara367 api-sperner 10 | grep -o '"maximo":[0-9]*')" \
  '"maximo":252'
confere "api-caro-wei petersen" \
  "$(./bin/ara367 api-caro-wei 0 | grep -o '"caro_wei":[0-9.]*')" \
  '"caro_wei":2.500000'
confere "api-caro-wei alfa" \
  "$(./bin/ara367 api-caro-wei 0 | grep -o '"alfa":[0-9]*')" \
  '"alfa":4'
confere "api-zarankiewicz z(4,4)" \
  "$(./bin/ara367 api-zarankiewicz 4 4 | grep -o '"z":[0-9]*')" \
  '"z":9'
confere "api-kk sombra mínima" \
  "$(./bin/ara367 api-kk 20 3 | grep -o '"sombra_minima":[0-9]*')" \
  '"sombra_minima":15'
confere "grafico é o gerador SML" \
  "$(./bin/ara367 grafico | md5sum | cut -d' ' -f1)" \
  "$(md5sum assets/grafico.svg | cut -d' ' -f1)"
confere "grafico tem título" \
  "$(grep -c 'Mantel: ex(n,K3)' assets/grafico.svg)" "1"
confere "página tem formulários" \
  "$(./bin/ara367 pagina | grep -c '<form')" "5"
confere "página menciona ARA 367" \
  "$(./bin/ara367 pagina | grep -c 'ARA 367')" "3"
confere "demo determinística" \
  "$(./bin/ara367 demo | md5sum | cut -d' ' -f1)" \
  "$(./bin/ara367 demo | md5sum | cut -d' ' -f1)"
echo "$((total - falhas))/$total testes de integração passaram"
[ "$falhas" -eq 0 ]

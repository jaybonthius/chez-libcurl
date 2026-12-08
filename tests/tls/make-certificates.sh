#!/bin/sh
# Writes the tests' certificate authority and the server certificates it
# signs into this directory. The expired certificate needs openssl ca, the
# one command of OpenSSL 3.0 that takes explicit validity dates.
set -eu
cd "$(dirname "$0")"
work=$(mktemp -d)
trap 'rm -rf "$work"' EXIT

key() { openssl genpkey -algorithm EC -pkeyopt ec_paramgen_curve:P-256 -out "$1"; }

key "$work/ca-key.pem"
openssl req -x509 -new -key "$work/ca-key.pem" -subj "/CN=Test CA" -days 36500 \
  -addext "basicConstraints=critical,CA:true" -addext "keyUsage=critical,keyCertSign" -out ca.pem

touch "$work/index.txt"
echo 01 > "$work/serial"
cat > "$work/ca.cnf" <<CONF
[ca]
default_ca = test
[test]
database = $work/index.txt
serial = $work/serial
new_certs_dir = $work
certificate = ca.pem
private_key = $work/ca-key.pem
default_md = sha256
policy = any
copy_extensions = copy
unique_subject = no
[any]
commonName = supplied
CONF

# name, subjectAltName, start, end
server() {
  key "$1-key.pem"
  openssl req -new -key "$1-key.pem" -subj "/CN=$1" -addext "subjectAltName=$2" -out "$work/$1.csr"
  openssl ca -batch -notext -config "$work/ca.cnf" -startdate "$3" -enddate "$4" \
    -in "$work/$1.csr" -out "$1.pem" 2> /dev/null
}

server localhost DNS:localhost 20260101000000Z 21260101000000Z
server wrong-host DNS:wrong.example 20260101000000Z 21260101000000Z
server expired DNS:localhost 20000101000000Z 20010101000000Z
server address IP:127.0.0.1 20260101000000Z 21260101000000Z

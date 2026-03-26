# claude-autoresponder

An email autoresponder backed by [Claude Code](https://docs.anthropic.com/en/docs/claude-code). Send an email, get a response from Claude.

Polls an IMAP mailbox for new messages, processes them through Claude Code running in Docker, and sends replies via SMTP. Supports multi-turn conversations via session resumption and S/MIME signature verification for sender authentication.

## Requirements

- OCaml >= 5.1 with [opam](https://opam.ocaml.org/)
- Docker (for running Claude Code)
- An IMAP/SMTP email account
- An S/MIME certificate for sender authentication (recommended)

## Building

```sh
opam pin add imapd https://github.com/mtelvers/imapd.git
opam install . --deps-only
dune build
```

## Configuration

Copy `config.example.json` to `config.json` and fill in your details. See the example for all available options.

## Running

```sh
dune exec claude-autoresponder config.json
```

## S/MIME setup

Generate a self-signed certificate:

```sh
openssl req -newkey rsa:2048 -nodes \
  -keyout certs/sender.key -x509 -days 365 \
  -out certs/sender.pem \
  -subj "/emailAddress=you@example.com/CN=Your Name" \
  -addext "keyUsage=digitalSignature" \
  -addext "extendedKeyUsage=emailProtection"

openssl pkcs12 -export -legacy \
  -in certs/sender.pem -inkey certs/sender.key \
  -out certs/sender.p12 -name "S/MIME"
```

Import the `.p12` into your email client and configure signing. Add the `.pem` path to `trusted_certs` in your config.

## License

MIT

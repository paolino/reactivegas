# Reactivegas

Reactivegas keeps the money of a solidarity purchasing group (GAS, *gruppo di
acquisto solidale*) straight: what each member has paid in, what is pledged to
each purchase, which admin holds the cash, and what the group decided. It is for
the members of such a group and for whoever runs the group's server. The admins
decide together, by vote. Everyone signs their own actions, so nobody, not even
the server, can act in another's name. Amounts and purchases are read only by the
members: the server cannot read them.

Reactivegas tiene i conti di un gruppo d'acquisto solidale (GAS): quanto ha
versato ogni membro, quanto è impegnato in ogni acquisto, quale responsabile ha
i contanti e che cosa il gruppo ha deciso. Serve ai membri del gruppo e a chi ne
tiene il server. I responsabili decidono insieme, con un voto. Cifre e acquisti li
leggono solo i membri: il server non li può leggere.

It does not move money: cash is still handed over in person, and Reactivegas
records who gave what to whom.

## Try it

On Linux (x86-64), with nothing to install, take the archive from the
[latest release](https://github.com/paolino/reactivegas/releases) and run:

```console
$ tar -xzf reactivegas-v<version>-linux-x86_64.tar.gz
$ ./reactivegas/bin/reactivegas serve --port 8080 --data group.db
```

Then open `http://localhost:8080` in a browser and follow
[Usage](https://paolino.github.io/reactivegas/usage/). The same program is also a
command line: `./reactivegas/bin/reactivegas --help`.

## Documentation / Documentazione

- **English**: https://paolino.github.io/reactivegas/
- **Italiano**: https://paolino.github.io/reactivegas/it/

Sent an invitation to a group? The first page above takes you to your first
purchase. / Ti hanno invitato in un gruppo? La prima pagina qui sopra ti porta al
primo acquisto.

## Status

Releases are alpha: early versions, with no promise of support or of
compatibility with later ones. / Le versioni sono alpha: senza garanzia di
assistenza né di compatibilità con quelle successive.

The program is in `coordinator/` and `web/`, on the
[kelgroups](https://github.com/paolino/kelgroups) library. The rest of the
repository holds earlier work that is not part of the released program: the 2021
program, retired and kept at the tag
[`legacy-final`](https://github.com/paolino/reactivegas/tree/legacy-final), and a
first [money library](docs/money-custody.md).

## License / Licenza

BSD-3-Clause

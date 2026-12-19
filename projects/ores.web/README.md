# ORE Studio Web

A TypeScript web interface for ORE Studio.

The prototype that this component adopted was called Volga. It now lives in ORE
Studio as the component `projects/ores.web`.

The Qt client was slow to build and reached the limits of what a C++ UI toolkit
can express. This component reimplements the interface for the browser. It talks
to the same backend over the same NATS subjects. The structure allows desktop
packaging later without reworking the application.

## Two concerns, kept apart

Earlier versions of this project merged two different things into one screen:
where the application points, and who you are. They belong to different people.

**Where the application points is deployment configuration.** One JSON file
declares every environment and which one this site serves. An operator chooses
it at start. It never appears in the interface.

**Who you are is authentication.** A username and a password, on an ordinary web
login form. Nothing else. A browser that can name a host can ask the server to
connect to it. This browser cannot.

## Configuration

`config/environments.json` is the one place the environments are declared. It
also declares whether the developer surface is offered and the ACME test accounts. See `config/README.md`.

The gateway, `ores.http`, serves the environment `--site-env` names, then the one
`ORES_WEB_ENV` names, then the checkout's own:

```sh
ORES_WEB_ENV=brave_hopper compass services start
```

The process logs which environment it serves as its first line. The worst
failure mode is not knowing whether you are looking at staging or production.
The interface is to repeat the environment permanently, beside the copyright.

The component has no `.env` of its own. It reads the checkout's `.env` through
`ORES_WEB_*` for its own settings. The gateway serves it, and
`compass services start` starts the gateway. The session cookie holds an opaque
random identifier, so the gateway needs no signing secret.

## The interface

The interface is not built yet. The browser renders the application shell and a
session line, and it declares no screens and no routes
(`packages/web/src/main.tsx`). The paragraphs below state the design that the
journey screens are to follow.

The landing page uses the same layout as the project site at
orestudio.github.io. It uses the same artwork, the same heading, and the same
links to ORE and QuantLib. A link from there arrives here, and the two should
not feel like different products.

The header carries the mark, a link to the project site named Site, and Sign in.
Once signed in, it also offers Accounts, a Deployment page when the deployment
has the developer surface on, and Sign out.

Signing in is a username, a password, and a Show toggle. Nothing else. There is
no heading repeating the button, no environment notice, and no field for
anything the deployment already knows.

The environment is a small permanent marker in the footer beside the copyright.
It is not a field and not a header item. It is small because it is not an
action. It is permanent because the worst failure mode is not knowing which
environment you are looking at.

The Deployment page is reachable only after signing in. It holds everything a
person signing in should not have to think about: which environment this process
serves, where it points, which file chose it, and what else that file declares.
The server serves it only when the deployment has the developer surface switched
on, because it names the host, the port, and the namespace.

## Architecture

```
browser  --HTTP-->  ores.http  --NATS over mTLS-->  ores.*.service
                        |
                        +-- holds the session token, never the browser
```

The browser cannot reach NATS directly. The broker requires mutual TLS, and no
browser can present a client certificate on a WebSocket. A server component is
therefore mandatory. That component buys a stronger boundary than a direct
connection would. The browser is not told the host, the port, the namespace, or
the certificates. It never holds the bearer token.

## Packages

| Package               | Directory                | Responsibility                                                                                   |
| --------------------- | ------------------------ | ------------------------------------------------------------------------------------------------ |
| `@ores/wire-protocol` | `packages/wire-protocol` | The generated domain and protocol shapes, and the schemas the browser parses most answers with.  |
| `@ores/contracts`     | `packages/contracts`     | The schemas of the site, the curves and the market series, and the rule that reads a permission. |
| `@ores/web`           | `packages/web`           | The React client. It talks to the gateway only.                                                  |
| `@ores/harness`       | `packages/harness`       | The browser checks. They drive the running application, and no build or unit test includes them. |

## Running the stack

`compass services start` is the way to run this component, as it is for every
other one. The gateway, `ores.http.server`, serves the built browser bundle and
the `/api` routes from one process on `ORES_HTTP_PORT`, which is also
`ORES_WEB_PORT`.

Build the component before you start the fleet: the CMake target
`ores_web_bundle` builds it and publishes it where the gateway reads it.

For hot reload while working on the client, start the fleet and then the Vite
development server, which proxies `/api` to the gateway. It reads the checkout's
`.env`, so it needs no arguments and it cannot disagree with the gateway about
which port it is proxying to:

```sh
compass services start
npm run dev
```

`compass services stop` stops the fleet.

## Verification

One verifier asserts against the running system rather than a mock.

`scripts/verify-first-run.ts` walks the First run journey the way the browser
walks it: the same client (`packages/web/src/api/client.ts`), the same
request-building and password rules, in the journey's order, from an empty
installation to _Ready_. It refuses to run unless the deployment still needs its
administrator, because the first run is the one path that can only happen on an
empty database, so its run starts by wiping this environment's data.

```sh
npm test

compass services stop
compass db recreate -y -k
compass services start
npm run verify:first-run
```

## Signing in to the ACME demo tenant

Provision the ACME demo tenant (`compass` provisioning, or the web client's
first-run screen with the _ACME demo_ profile), then sign in as any of its
staff. Every ACME account shares the development password `Secure-Password-123`.

The accounts are published without credentials, and the provisioning step
`set_staff_passwords` gives each staff account that password through the
server's own password API, which hashes it and gives each account its own salt.
No password hash is stored in the seed data. The password is development data,
stated in one place, the `set_staff_passwords` row of the `acme_demo` profile in
`projects/ores.sql/populate/iam/iam_seed_profiles_populate.sql`; a production
tenant never uses it, and deleting that row leaves the accounts unpublished with
a password. Sign in with the staff username qualified by the tenant hostname,
for example `adrian.vance@acme_corporation`, and the password
`Secure-Password-123`. The username alone does not name a tenant, so it does not
resolve the account.

`compass open-as name 'Adrian Vance'` opens the web already signed in as a
persona.

## Local desktop packaging

This work is deferred, and the structure anticipates it. The web client talks to
an HTTP API and holds no token, so a Tauri or Electron shell can host the same
bundle unchanged and point it at a gateway.

## Generated types

`ores.codegen` generates the TypeScript from the same org models that drive the
C++ headers. Two facets write into this component:

- `ores.ts.protocol` writes
  `packages/wire-protocol/src/generated/{component}/protocol/{entity}_protocol.ts`.
  The file holds the wire payload interfaces and the NATS subject constants.
- `ores.ts.domain` writes
  `packages/wire-protocol/src/generated/{component}/domain/{entity}.ts`.
  The file holds the TypeScript shape of one entity or junction.

Regenerate the wire types of one entity:

```sh
./compass.sh codegen regenerate --component refdata --entity currency --address ores.ts.protocol
```

Or regenerate from one model file:

```sh
./compass.sh codegen generate --model projects/ores.refdata/modeling/ores.refdata.currency.org --address ores.ts.protocol
```

Regenerate all the TypeScript:

```sh
./compass.sh codegen regenerate --all --address ores.ts
```

Do not edit the generated files. Change the org model, then regenerate.

A codegen drift check covers the generated output. It regenerates the models and
fails when the checked-in files differ from the generated ones.

```sh
./compass.sh check --codec codegen
```

See `projects/ores.web/modeling/0001-protocol-types-from-codegen.org` for the
decision behind the generated wire types.

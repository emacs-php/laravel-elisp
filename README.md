# Laravel for Emacs Lisp (`laravel-elisp`)

A full-stack web framework built for Emacs Lisp, reimagining Laravel's developer ergonomics—and its cross-language ports ([Laravel for Go](https://laravel.com/go) and [Laravel for Rust](https://laravel.com/rust))—in idiomatic Emacs Lisp.

## Why Emacs Lisp?

`laravel-elisp` preserves Laravel's full-stack architecture while embracing what makes Emacs Lisp unique:

- **Dynamic Context (`let`-scoping)** — `laravel-current-app`, `laravel-current-request`, and `laravel-current-time` are bound dynamically across request lifecycles and `(laravel-travel ...)` test blocks, giving you Laravel's concise ergonomics (`(laravel-now)`, `(laravel-auth-user)`, `(laravel-config 'app.name)`) without mutable global state.
- **Declarative S-Expression DSLs** — `laravel-routes`, `laravel-defmodel`, `laravel-defcommand`, `laravel-defjob`, and `laravel-html` turn routing, ORM definitions, Artisan commands, and auto-escaped HTML into clean Lisp forms.
- **Native Emacs Runtime (Zero External Elisp Dependencies)** — Built on GNU Emacs 29+/31+ primitives:
  - Non-blocking TCP HTTP server via `make-network-process :server t` (hot-reload handlers inside your live Emacs session with `C-M-x`!)
  - Embedded SQLite ORM, Query Builder, Schema Builder & Migrations via native `sqlite-open`
  - GnuTLS HMAC-SHA256 signing & salted password hashing
  - Task Scheduler backed by Emacs `run-at-time` timers
  - Interactive Artisan console via `M-x laravel-artisan` (with `*Laravel Routes*` buffers) **and** CLI `./bin/laravel`
  - ERT-integrated feature testing (`laravel-deftest`) with in-process request dispatch, cookie jar, CSRF handling, Inertia assertions, DB assertions, and subsystem fakes.

## Project Structure

- `lisp/` — Framework packages (`laravel.el`, `laravel-core.el`, `laravel-http.el`, `laravel-routing.el`, `laravel-middleware.el`, `laravel-validation.el`, `laravel-db.el`, `laravel-model.el`, `laravel-view.el`, `laravel-inertia.el`, `laravel-auth.el`, `laravel-cache.el`, `laravel-async.el`, `laravel-console.el`, `laravel-test.el`)
- `bootstrap/app.el` — Application configuration (`app-configure`, `app-create`)
- `routes/` — Web (`web.el`) and stateless API (`api.el`) route definitions
- `handlers/` — Resource-oriented handlers (`welcome.el`, `posts.el`, `published_posts.el`)
- `models/` — Models, factories, and policies (`user.el`, `post.el`)
- `database/` — Migrations (`migrations/migrations.el`) and seeders (`seeders/seeders.el`)
- `resources/views/` — HTML templates (`app.html`, `layouts/app.html`, `posts/index.html`)
- `commands/`, `events/`, `jobs/` — Artisan commands, events/listeners, and queued jobs
- `bin/laravel` — CLI runner
- `tests/` — ERT unit, feature, and live HTTP server tests

## Quick Start

```sh
# List Artisan commands
./bin/laravel list

# List registered routes
./bin/laravel route:list

# Run migrations and seeders
./bin/laravel migrate
./bin/laravel db:seed

# Start the Emacs HTTP server on http://127.0.0.1:8000
./bin/laravel serve

# Run all ERT tests
eask test ert tests/*-test.el
```

Inside Emacs, evaluate `bootstrap/app.el`, call `(app-create)`, and invoke `M-x laravel-artisan` to run `route:list`, `migrate`, `serve`, or `inspire` interactively!

## License

`laravel-elisp` is open-sourced software licensed under the [MIT license](https://opensource.org/licenses/MIT).

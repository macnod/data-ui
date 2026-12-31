# Deploying a Data UI Application

*From a model that fits on a napkin to a live, TLS-terminated, RBAC-backed web application, with one command.*

This document explains everything about how Data UI deployment works: the big picture, the command, every moving part behind it, where the secrets live, how the cert renews itself at 3am while you sleep, and what to do on the rare day something goes sideways. It is written so that a junior programmer can follow along. If you can run a shell command and have seen a YAML file without crying, you are qualified.

## Table of Contents

- [The Big Picture](#the-big-picture)
- [Source Environments: Four Checkouts](#source-environments-four-checkouts)
- [Quick Start](#quick-start)
  - [Deploying to `prod-2`](#deploying-to-prod-2)
- [From Scratch to Production: End-to-End Walkthrough](#from-scratch-to-production-end-to-end-walkthrough)
- [What `deploy` Actually Does, Step by Step](#what-deploy-actually-does-step-by-step)
- [Selection, Locks, and Rollback](#selection-locks-and-rollback)
- [The Build Context: a Curated Archive](#the-build-context-a-curated-archive)
- [VIP Deploys: Handoff, Promotion, Recovery](#vip-deploys-handoff-promotion-recovery)
- [The Model Drives Everything](#the-model-drives-everything)
- [Environments](#environments)
- [Time Zones: Rollout and Goldens](#time-zones-rollout-and-goldens)
- [Deployment State: Where Things Live](#deployment-state-where-things-live)
- [Secrets, and How to Get the Admin Password](#secrets-and-how-to-get-the-admin-password)
- [Production Backups: Off-Site on S3](#production-backups-off-site-on-s3)
- [The Kubernetes Manifests](#the-kubernetes-manifests)
- [How HAProxy Routing Works](#how-haproxy-routing-works)
- [TLS: Certificates That Renew Themselves](#tls-certificates-that-renew-themselves)
- [Docker Credentials: Headless Deploys](#docker-credentials-headless-deploys)
- [Deploying From Another Machine](#deploying-from-another-machine)
- [Two Production Sites](#two-production-sites)
- [Dry Runs](#dry-runs)
- [Connecting a REPL to the Live App](#connecting-a-repl-to-the-live-app)
- [Troubleshooting](#troubleshooting)
- [Starting Over: the Clean-Slate Procedure](#starting-over-the-clean-slate-procedure)

## The Big Picture

Most deployment stories involve a wall of YAML you wrote by hand, a wiki page titled "DO NOT TOUCH unless you are Dave," and a Dave who left the company in 2023. Data UI's story is shorter: **the model is the configuration.**

Your model already declares the application's identity:

    (:title "To Do List"
      :name "todos"
      :version "0.1"
      :domain "todo.demo.data-ui.com"
      :repl t
      :types ...)

The deploy pipeline reads those five keys and derives *everything* from them: the Docker image tag, the Kubernetes namespace, the release directory, the HAProxy backend, the public URL. There is no separate deployment config to drift out of sync with the application, because there is no separate deployment config.

The target environment is deliberately modest: a single machine (the "deploy host") running a [k3d](https://k3d.io) cluster (k3s in Docker), with HAProxy in front terminating TLS. No cloud bill, no managed Kubernetes, no Helm charts. One box, one command. There are now **two production sites** on that shape — evo-x2 at home and prod-2 on EC2 (see [Two Production Sites](#two-production-sites)) — but each site is still one box, and staging, demos, and Model Bank live only on evo-x2.

## Source Environments: Four Checkouts

There are four kinds of source checkout. The development checkout may be dirty at any time, and an item clone holds an implementer's uncommitted work until Donnie reviews and commits it; the two deployment clones are never dirty when a build reads them:

- **Development** — `~/common-lisp/data-ui`, wherever you are hacking. It may be dirty, detached, or on a feature branch; none of that ever reaches production, because no production build reads it.
- **Staging** — an independent clone at `/data/data-ui/repos/staging`. Host profiles (`dataui@*` units) load their Lisp, models, and `scripts/data-ui` from here. It is updated only by `scripts/data-ui staging update` (default `private/master`), which also builds its frontend and installs the host ops files.
- **Production** — an independent clone at `/data/data-ui/repos/production`. Every `deploy` and `delete` runs *this* checkout's script, after fetching and fast-forwarding it to `public/master` (or to `--from REMOTE/BRANCH`). Canonical remotes: `public` = `git@github.com:macnod/data-ui.git`, `private` = `git@github.com:macnod/data-ui-private.git`.
- **Item clones** — one per backlog item the planning driver works on, at `/data/driver/{agent-config}/{item-slug}/repo`. Each is a clone of `private/master` on `master`, made by the driver (`~/r/backlog-driver`) and never pulled by it. Each runs an app of its own — the item's image, database and ports, under a user unit — so planning and implementing runs leave the development environment alone ([cli.md](cli.md#item-environments)). Not a deploy source: no `deploy`, no `staging update` and no `dataui@` unit reads it. It sits outside `~/common-lisp` like the deployment clones (the ASDF load contract pins each item's image to its own clone), with its state beside it rather than under `/data/data-ui`: `pgdata/`, `pgdata-test/` and `run/`. The driver deletes it at `60 Done`, behind its git guards. Each item clone belongs to the loop user — the system user the planning driver runs as, which owns `/data/driver` — so a hand reviews and commits in it through `driver open` and runs its app, its databases and its suite as that user (`sudo loop …`; [cli.md](cli.md#item-environments)). An agent working in one follows `AGENT.md` → *Working in an item's clone*.

Neither deployment clone lives beneath `~/common-lisp` (ASDF's default source-registry search tree), and neither is a worktree, a copy of a `.git`, or a second `.asd` — each is a real clone. `/data/data-ui` otherwise holds *runtime state* (profiles, databases, uploaded files, snapshots, credentials, exposure configuration, deploy state); the only source code under it is these two clones. Selection keeps one local branch per upstream (`deploy/REMOTE/BRANCH`), so switching sources switches branches and never resets one branch across unrelated histories.

`deploy MODEL` therefore always means: fetch and fast-forward a *clean* production clone to the selected revision, print the source and the full SHA, then **re-execute the production script** there for the actual build. `DRY_RUN=1` changes none of that (see [Dry Runs](#dry-runs)).

## Quick Start

For the default site (`evo-x2`), run this on the deploy host or [any machine with SSH access to it](#deploying-from-another-machine):

    cd data-ui
    scripts/data-ui deploy todos

That's it. The output ends with:

    Deployed To Do List todos-0.1-6d8f586.
      Source:    public/master @ <full SHA>
      Domain:    https://todo.demo.data-ui.com
      NodePort:  http://172.18.0.2:30303
      Swank:     kubectl -n dataui-todos port-forward deploy/dataui-todos 4005:4005

Open the domain, log in as `admin` with the password from [Secrets](#secrets-and-how-to-get-the-admin-password), and you are looking at your deployed application. If you've been developing against the dev REPL and want the app *with its data* in production, see [First deploy of an app you've been developing](#first-deploy-of-an-app-youve-been-developing) below. Starting from a blank file instead of an existing model? Follow [From Scratch to Production: End-to-End Walkthrough](#from-scratch-to-production-end-to-end-walkthrough).

Requirements:

- A **clean production clone** at `$DEPLOY_CHECKOUT` — the deploy fast-forwards it to the selected revision and refuses to touch a dirty tree (your development checkout is never inspected, cleaned, or pushed). `deploy-bootstrap` creates the clone on a fresh host.
- `sudo` access on the deploy host (for the HAProxy update, nothing else).
- The one-time host setup already done: k3d cluster, HAProxy, TLS certificate (see [TLS](#tls-certificates-that-renew-themselves)).

### First deploy of an app you've been developing

The one command above assumes the code is already at `public/master` and an empty database is fine. When you've been developing against the dev REPL and want the app *with its data* in production, the code should already be committed and pushed to `private/master` (your normal development flow), and then:

    scripts/publish-data-ui --prefer-private "SceneBook v0.6: …"  # code reaches public/master
    scripts/data-ui deploy scenebook
    scripts/data-ui snapshot restore dev-scenebook prd:scenebook  # dev data travels over
    scripts/data-ui snapshot save prd-scenebook prd:scenebook     # optional known-good marker

- `deploy` builds the production clone at `public/master`: committed but unpublished work never ships (publish first, or `deploy --from private/master`)
- a fresh deploy starts empty (RBAC seeded, no user rows); the snapshot restore replaces the schema with the dump's — model name must match, and uploaded files ride along in the files tar
- after the restore, the working admin password is the cluster Secret's `admin-password` (restore re-stamps the destination's own — see [Secrets](#secrets-and-how-to-get-the-admin-password))

### Deploying to `prod-2`

In a Data UI agent session on `evo-x2`, [`/deploy-new-app myapp`](../.agents/skills/deploy-new-app/SKILL.md) runs the first deployment and checks DNS and HTTPS.

From `~/common-lisp/data-ui` on `evo-x2`, substitute the model's `:name` for `myapp` and its `:domain` for `myapp.demo.data-ui.com` — the domain is a single lowercase host under `demo.data-ui.com`, or the zone apex `data-ui.com` itself, where the Data UI website lives.

**Once before the first deploy:** [Provision the DNS permission and image cache](#deploying-to-prod-2-ec2-for-sensitive-apps) with an administrator profile. The same command works for public and private models.

    AWS_PROFILE=prod-2-admin ops/prod-2-aws.sh \
        add-app myapp myapp.demo.data-ui.com

1. **Deploy** the private model `models/local/myapp.lisp`. For `models/myapp.lisp` on `public/master`, omit `MODEL_FILE=...`.

       DEPLOY_HOST=prod-2 MODEL_FILE=models/local/myapp.lisp \
           scripts/data-ui deploy myapp

2. **Publish DNS** if the summary says **Unpublished** or **Published but unrecorded**. If it says **Published**, you're done after step 1.

       ssh prod-2 /data/data-ui/repos/production/scripts/data-ui cutover myapp

If `cutover` reports Route 53 `AccessDenied` after a successful deploy, run `add-app` above and retry step 2. The next deploy fills the image cache.

### Where the deployed code comes from (`$DEPLOY_CHECKOUT`)

`deploy` never builds the checkout you are standing in. It builds the **production clone** at `/data/data-ui/repos/production` — a clean, independent git clone (remotes `public` and `private`), created by `deploy-bootstrap` on a fresh host. The path defaults in `scripts/lib/checkout.sh` and can be overridden per-invocation:

    DEPLOY_CHECKOUT=/some/other/clone scripts/data-ui deploy todos

The deploy fetches that clone, fast-forwards it to `public/master` (or exactly `--from REMOTE/BRANCH`), refuses a dirty tree, and re-executes the clone's own `scripts/data-ui` there for the actual build. Full story: [Source Environments](#source-environments-four-checkouts).

The Model Bank **Deploy button** is the same pipeline with one difference: the model. The button's action hook (`:deploy-model`) shells out to `scripts/data-ui deploy` — the production clone is selected, fast-forwarded, and built exactly as above — but the model the user typed into the form is handed over as `MODEL_FILE` (a unique file under `models/local/deploy-incoming/`). The engine still comes entirely from the selected revision; the typed model rides into the build context as `models/local/<name>.lisp` and is never committed — it is promoted to a stable copy in the production clone only after the deploy's health gates (see [VIP Deploys](#vip-deploys-handoff-promotion-recovery)).

### Update or take down a deployed app

    scripts/data-ui deploy todos         # update to the latest public/master
    scripts/data-ui deploy todos --from private/master
    scripts/data-ui delete todos         # take down the app (asks; FORCE=1 skips)

Update is the same command as the first deploy: publish the new code (`scripts/publish-data-ui`), run `deploy` again, and the clone is fast-forwarded, a new image is built and rolled out, and the instance keeps its database and uploaded files. A changed model rides the same command: the new process reconciles the kept tables with the model — a new nullable column is added, and anything else it will not apply is a `schema drift` warning in the log — so snapshot first when the model changes ([migration.md](migration.md) → The common case: adding a nullable field). A bad release is fixed by a revert commit on the upstream followed by another deploy — never by selecting an old tag (see [Selection, Locks, and Rollback](#selection-locks-and-rollback)). `delete` first saves a farewell snapshot of the instance's last state (`prd-todos-last` in the snapshot pool), then removes the Kubernetes namespace and volumes, the host-side application data, the HAProxy route, and the deploy state and secrets.

### Demos

A **demo** is not a Docker deploy but a *host profile*: a `dataui@<profile>` systemd unit running SBCL directly on the deploy host, loading code from the **staging checkout** (`/data/data-ui/repos/staging`), with its own PostgreSQL and uploaded files. All demos share the one engine checkout; the only per-demo things are `profile.env`, the database, and `files/`. The model must be committed and pushed to `private` (staging's default source — `publish-data-ui` is not needed) and delivered by `staging update` before `profile create` can see it; a local-only model is delivered instead by `profile install-model <model>` from the development checkout. Two classes share the same machinery: **e-demos**, whose data is disposable and reset nightly, and **persistent demos**, which keep their data. Verb reference: `docs/cli.md` → e-demo / demo; host machinery: `ops/README.md`; snapshot slots: `docs/snapshots.md`; user-facing walkthroughs of the live apps: `docs/demos.md`.

#### E-demos

Ephemeral: every morning at 04:10 the nightly reset restores the profile's `stg-<profile>-golden` snapshot, wiping the day's accounts, junk rows, and uploads. Until a golden exists the reset skips the profile (bootstrap window) — so take the golden right after seeding the demo content.

    git push private master                 # the model must reach staging's source
    scripts/data-ui staging update          # fast-forward staging, restart running demos
    scripts/data-ui profile create todos    # ports + secrets (prints admin password)
    scripts/data-ui e-demo start todos      # start; enrolls in the nightly reset
    
    # After you've added data
    scripts/data-ui snapshot save stg-todos-golden stg:todos
    
    # Makes it visible to the world at the host name specified by the model's
    # :domain-stg key.
    scripts/data-ui profile expose todos 

Update is `staging update` again — it rebuilds the frontend and restarts every active demo on the new code, health-gated; demo data is untouched. Delete is `e-demo stop todos` (saves `stg-todos-last` first), then `profile delete todos` (asks; `FORCE=1` skips).

#### Persistent demos

Same verbs with `demo` in place of `e-demo`, same machinery — the only difference is class: no nightly reset, and the golden stays a manual safety copy. `demo reset <profile>` restores the golden on demand. Model Bank is the persistent-class example.

## From Scratch to Production: End-to-End Walkthrough

This walkthrough takes a brand-new application from an empty file through local development to a live production deployment. Every step is listed first as a checklist, then expanded under its own heading below.

1. [Write the model](#1-write-the-model)
2. [Save the model to disk](#2-save-the-model-to-disk)
3. [Start the dev REPL and database](#3-start-the-dev-repl-and-database)
4. [Load the model in the REPL](#4-load-the-model-in-the-repl)
5. [Test the app in your browser](#5-test-the-app-in-your-browser)
6. [Save a dev snapshot (optional)](#6-save-a-dev-snapshot-optional)
7. [Check production settings and choose a delivery path](#7-check-production-settings-and-choose-a-delivery-path)
8. [Dry-run the deploy (optional)](#8-dry-run-the-deploy-optional)
9. [Deploy to production](#9-deploy-to-production)
10. [Restore the dev snapshot into production (optional)](#10-restore-the-dev-snapshot-into-production-optional)
11. [Log in with the production admin password](#11-log-in-with-the-production-admin-password)
12. [Set up off-site S3 backups (if the data matters)](#12-set-up-off-site-s3-backups-if-the-data-matters)

### 1. Write the model

Author the model plist following [`docs/model-reference.md`](model-reference.md). Start with optional `;` header comments (purpose, author, created date, prompt), followed by a single bare quoted plist `'(:title ... :types ...)` — no `defparameter`, no `#` reader macros or block comments, and nothing after the closing paren (`read-model-text` enforces a closed lexical grammar).

Required top-level keys:

- `:title` — display title string.
- `:name` — identifier matching `^[a-z][-a-z0-9]*` (`profile` and `profile-*` are reserved; must match the file name and the operand passed to `deploy`).
- `:version` — version string (for example `"0.1"`).
- `:domain` — production FQDN. Using `<name>.demo.data-ui.com` reuses the existing `*.demo.data-ui.com` wildcard DNS and TLS certificate with zero DNS or TLS setup. House convention: also set `:domain-stg "<name>-stg.demo.data-ui.com"` explicitly if you may expose the model in staging later.
- `:types` — your type definitions (`:table`, `:type-roles`, `:fields`, `:list-form` / `:add-form` / `:update-form` / `:view-form`, and so on).

Set `:repl nil` (or omit it) for production; add optional keys such as `:guest-allowed`, `:guest-auto`, `:landing-page`, or `:new-roles` as needed.

### 2. Save the model to disk

Save the file under `~/common-lisp/data-ui/` in one of two locations depending on whether the model belongs in git:

- **Committed (canonical) model:** `models/<name>.lisp`.
- **Local-only / private (VIP) model (not committed):** `models/local/<name>.lisp`. The `models/local/` directory is gitignored, and both dev's `(set-model "<name>")` and CLI helpers check `models/<name>.lisp` first and then `models/local/<name>.lisp` automatically.

Verify parenthesis balance before loading (in Emacs or with `(ai-check-parens "<path>")`).

### 3. Start the dev REPL and database

From the development checkout:

    cd ~/common-lisp/data-ui
    scripts/data-ui repl

This starts a throwaway PostgreSQL container on port `5444`, builds the React frontend (`web/dist`), loads Data UI in the `:data-ui` package, and starts Swank on port `4010`. From Emacs, attach with `M-x slime-connect` to `127.0.0.1` port `4010` (and run `(in-package :data-ui)` if Slime lands in `CL-USER`).

### 4. Load the model in the REPL

Load the model by its bare name — no directory path and no `.lisp` extension:

    (set-model "<name>")

*Tip while iterating:* `set-model` drops the currently loaded model's tables before it compiles. If you already have dev data loaded and want to validate edits without losing existing tables on a compile error, dry-compile the model first:

    (compile-model
      (getf (cadr (read-model-text
                    (u:slurp (resolve-model-path "<name>"))))
            :types))

### 5. Test the app in your browser

Open `http://127.0.0.1:8081` and sign in with the static dev credentials: `admin` / `admin-password-1`. Exercise your types, forms, validations, RBAC roles, and any seed records or file uploads.

### 6. Save a dev snapshot (optional)

If you want your dev records and uploaded files to carry over to production, snapshot them before exiting the REPL — the dev `5444` database container and its volume are removed automatically when `scripts/data-ui repl` exits:

    scripts/data-ui snapshot save dev-<name> dev:<name>

Run this while the dev REPL is still running (or pass `FORCE=1` if it is stopped). See [`docs/snapshots.md`](snapshots.md) for snapshot naming and address details.

### 7. Check production settings and choose a delivery path

Confirm that `:repl` is `nil` (or omitted), `:name` matches the CLI operand you will pass to `deploy`, and `:domain` names the target production host.

Remember that `scripts/data-ui deploy` never builds from your development checkout — it fetches and fast-forwards `/data/data-ui/repos/production` first (see [Source Environments: Four Checkouts](#source-environments-four-checkouts)). Choose the delivery path that matches where you saved the file:

- **Committed model (`models/<name>.lisp`):** commit the model on `master` in `~/common-lisp/data-ui`, push to `private/master`, and publish to `public/master` (the default production deploy source):

      scripts/publish-data-ui "Add <name> model"

  If you are deploying to `evo-x2` and do not want to publish to the public repository yet, you can skip `publish-data-ui` and pass `--from private/master` to `deploy` in step 9. (Deploys to `prod-2` pull `public` over anonymous HTTPS, so committed models destined for `prod-2` must be published to `public/master`.)
- **Local-only model (`models/local/<name>.lisp`, or any regular non-symlink file ≤ 1 MiB):** leave the file uncommitted and pass it with `MODEL_FILE=...` in steps 8 and 9. Make sure no canonical `models/<name>.lisp` with the same name exists upstream — the deploy refuses collisions (see [VIP Deploys](#vip-deploys-handoff-promotion-recovery)).
- **Model Bank row (the row's `:model` text):** no file at all. On `evo-x2`, run `scripts/data-ui deploy-from-modelbank <row-name> [--site evo-x2|prod-2]` — it reads the row by name, stages its text as the handoff file, and deploys it through the same path (see [VIP Deploys](#vip-deploys-handoff-promotion-recovery) and [docs/cli.md](cli.md)). The deploy operand is the `:name` the model declares, so make sure no canonical `models/<name>.lisp` with that name exists upstream either.

### 8. Dry-run the deploy (optional)

Verify compilation, manifests, and model identity before tagging, building a Docker image, or mutating the cluster:

    # Committed model:
    DRY_RUN=1 scripts/data-ui deploy <name>

    # Local-only model:
    DRY_RUN=1 MODEL_FILE=models/local/<name>.lisp scripts/data-ui deploy <name>

    # Model Bank row:
    DRY_RUN=1 scripts/data-ui deploy-from-modelbank <row-name>

Note that `DRY_RUN=1` is not side-effect-free: it still fetches and fast-forwards the production clone, compiles the model against the throwaway database, and writes deploy state, while skipping git tagging, image build, and cluster mutation (see [Dry Runs](#dry-runs)).

### 9. Deploy to production

#### Deploying to `evo-x2` (default)

On `evo-x2`, the `*.demo.data-ui.com` wildcard DNS record and Let's Encrypt wildcard certificate already cover `<name>.demo.data-ui.com` automatically:

    # Committed model (from public/master):
    scripts/data-ui deploy <name>

    # Committed model (from private/master only):
    scripts/data-ui deploy <name> --from private/master

    # Local-only model:
    MODEL_FILE=models/local/<name>.lisp scripts/data-ui deploy <name>

    # Model Bank row (read on evo-x2 from Model Bank's own database):
    scripts/data-ui deploy-from-modelbank <row-name>

This compiles the model against a throwaway database, builds the Docker image, imports it into k3d, applies the Kubernetes manifests in namespace `dataui-<name>`, configures HAProxy routing, runs both `/health` gates, and (for `MODEL_FILE`) promotes a stable copy to `/data/data-ui/repos/production/models/local/<name>.lisp`.

#### Deploying to `prod-2` (EC2, for sensitive apps)

On `prod-2`, DNS is explicit and ECR requires a per-app repository (see [Two Production Sites](#two-production-sites)):

1. First time only: on the control host, use an administrator `AWS_PROFILE` to create the app's ECR repository and grant Route 53 access for its `:domain`:

       ops/prod-2-aws.sh add-app <name> <domain>

   `add-app` checks a fresh clone of `public/master` for `models/<name>.lisp` first. If absent, it reads `models/local/<name>.lisp` in the checkout running the command, using `scripts/data-ui field` (requires Roswell). The private file must be a regular, non-symlink file with a matching `:name` and no unpublished `models/<name>.lisp` shadowing it. In both cases `<domain>` must match `:domain`, a single lowercase hostname under `demo.data-ui.com` — or the zone apex `data-ui.com` itself (the Data UI website), which `add-app` accepts like any app host. Nothing else in the zone passes: a grant is exact.

   The `cutover-<name>` policy grants the `data-ui-prod-2` role `UPSERT` and `DELETE` on that one A record. Repeating `add-app` updates only that app's grant and ECR setup. A missing `data-ui/<name>` repository causes a cache warning during `deploy`; missing DNS permission blocks `cutover`.

2. Deploy unpublished via the SSH forwarder (committed models must be on `public/master`):

       DEPLOY_HOST=prod-2 scripts/data-ui deploy <name>

   Or, for a local-only model:

       DEPLOY_HOST=prod-2 MODEL_FILE=models/local/<name>.lisp \
           scripts/data-ui deploy <name>

   Or, for a Model Bank row (run on evo-x2, where the row is read; the same handoff carries it to prod-2):

       scripts/data-ui deploy-from-modelbank <row-name> --site prod-2

3. Log into `prod-2` and publish DNS (verifies pinned health, upserts the per-app Route 53 A record, and records the publication in the site manifest):

       scripts/data-ui cutover <name>

4. Add a per-name DNS override for `<domain>` → `prod-2`'s Elastic IP on your home router and in `evo-x2`'s `/etc/hosts` so the home LAN resolves `<domain>` to `prod-2` rather than `evo-x2`.

#### Custom domain outside `*.demo.data-ui.com`

If `:domain` uses another domain family, point DNS at the deploy host and issue a TLS certificate lineage with `TLS_DOMAIN=<base-domain> deploy/setup-tls.sh` after attaching the Route 53 IAM policy (see [Another domain family on the same host](#another-domain-family-on-the-same-host)). On `prod-2` the zone apex needs none of this: its lineage is in `TLS_LINEAGES` (`ops/prod-2-host.sh`) and its TXT grant is in the role's `site` policy (`ops/prod-2-aws.sh`).

### 10. Restore the dev snapshot into production (optional)

A fresh production deploy starts with an empty database (RBAC seeded, no user rows). To bring over the dev snapshot saved in step 6, run on the deploy host (`prd:` snapshots are deploy-host-only):

    scripts/data-ui snapshot restore dev-<name> prd:<name>

Uploaded files ride along in the snapshot's files archive, the restore automatically re-stamps the production instance's own admin password hash, and the automatic post-restore orphan sweep runs at the end. Optionally save a known-good production baseline snapshot right afterward:

    scripts/data-ui snapshot save prd-<name> prd:<name>

### 11. Log in with the production admin password

Production generates a unique admin password on first deploy (never the dev password). Retrieve it on the deploy host:

    grep ADMIN_PASSWORD /data/data-ui/deploy/<name>/secrets.env

Or read it directly from the cluster Secret (the canonical source of truth; see [Secrets](#secrets-and-how-to-get-the-admin-password)):

    kubectl get secret -n dataui-<name> dataui-<name>-secrets \
        -o jsonpath='{.data.admin-password}' | base64 -d; echo

Open `https://<domain>` and log in as `admin` with that password.

### 12. Set up off-site S3 backups (if the data matters)

Nothing in `deploy` creates a backup timer automatically. If the production app's data must survive host loss, copy and adapt `ops/backlog-backup` or `ops/scenebook-backup` for `<name>`, symlink it into `~/bin/`, add S3 lifecycle rules for its key prefixes, and start its systemd timers (see [Production Backups: Off-Site on S3](#production-backups-off-site-on-s3)).

## What `deploy` Actually Does, Step by Step

`scripts/data-ui deploy` runs the following phases, in order. Each phase is a shell function in `scripts/data-ui`, so the script is the authoritative reference; this is the guided tour. (Phase 0, before all of these: the outer arm selects the production checkout and re-executes its script — see [Source Environments](#source-environments-four-checkouts); what follows is the inner, production-side body.)

Immediately before the compile gate (and only when the compile runs — a registry hit or a recorded release skips this along with the compile), the deploy fast-forwards the Roswell local-projects clones under `~/.roswell/local-projects/macnod/` — the second source stratum, which the host-side compile resolves `:rbac`, `:p-log`, and the other macnod libraries through on a host without a `~/common-lisp` dev tree (prod-2; on evo-x2 the dev tree masks the clones, and the refresh is hygiene). The repo list is parsed from the checkout Dockerfile's `ros install` lines, in file order. Per repo:

- quiet fetch of `refs/heads/master` into the explicit remote-tracking ref, then `merge --ff-only` onto `master` — one `macnod/<repo>: <old> -> <new>` movement line when HEAD moves, silence when the clone is current
- detached or wrong-branch clones (Roswell's versioned installs leave clones detached at tags) are attached to `master` first, via `git switch --guess`
- a missing clone (golden-AMI drift, a bake gap) self-heals with `ros install macnod/<repo>` in file order
- a dirty, diverged, or un-fetchable clone dies loudly, naming the repo — the same clean-means-clean contract as checkout selection; the automation never resets or force-updates anything

### 1. Compile the model (the gate)

    compile_model

Before anything ships, the model in `models/<model-name>.lisp` must compile. The script starts a *throwaway* PostgreSQL container (its own container name and port 5446, so it never collides with your dev REPL database on 5444 or the test database on 5445), initializes the schema, and runs the compilation phase of `set-model` (validation, SQL generation, lambda compilation) against it. Then the container and its volume are destroyed.

If the model doesn't compile, the deploy dies right here, before a tag, an image, or a manifest exists. A broken model never gets anywhere near the cluster.

### 2. Read identity from the model

    gather_deploy_facts

The script asks the model for its `:name`, `:title`, `:version`, `:domain`, and `:repl` values (via a tiny Lisp helper, `lisp/deployment.lisp`). From those plus the git short hash, it derives:

| Fact         | Example                                              |
|--------------|------------------------------------------------------|
| TAG          | `todos-0.1-6d8f586`                                   |
| IMAGE        | `macnod/data-ui:todos-0.1-6d8f586`                    |
| NAMESPACE    | `dataui-todos`                                        |
| RELEASE_NAME | `To Do List todos-0.1-6d8f586`                        |
| OUT_DIR      | `/data/data-ui/deploy/todos/releases/0.1-6d8f586` |

### 3. Tag the release

    create_deploy_tag

An annotated git tag (`todos-0.1-6d8f586`) is created at HEAD. If the tag already exists *and points at HEAD*, it is reused (re-deploying the same commit is fine). If it exists and points elsewhere, the deploy aborts: a tag must never silently change meaning.

### 4. Allocate a NodePort

    assign_node_port

Each instance gets a stable NodePort (starting at 30303; 30300–30302 are reserved for k3d's published loopback hops). The assignment is cached in `/data/data-ui/deploy/ports.lock`, but the cache is not the source of truth; the *cluster* is. If the lock file is missing, the port is recovered from the live Service. Only when neither exists is a new port assigned (lowest free port ≥ 30303, checked against both the lock file and every NodePort in the cluster).

### 5. Ensure instance secrets

    ensure_instance_secrets

See [Secrets](#secrets-and-how-to-get-the-admin-password). Same cache-vs-truth design: file missing → recover from the live Kubernetes Secret; no live Secret either → generate fresh credentials. Credentials are *never* regenerated for an existing instance, because the PostgreSQL volume keeps the old password and new credentials would lock the app out of its own database.

### 6. Render the manifests

    generate_manifests

The templates in `deploy/templates/*.yaml.tpl` are rendered with plain `sed` substitution of `{{PLACEHOLDERS}}`: no templating engine, no dependencies, nothing to install. Two special cases:

- Lines ending in `#@repl` survive (marker stripped) only when the model says `:repl t`; otherwise they are deleted. This is how the Swank port appears in the manifest for REPL-enabled instances and doesn't exist at all for production ones.
- The database init SQL is generated from `tests/init-template.sql` and wrapped into a ConfigMap with `kubectl create configmap --dry-run`.

Rendered manifests land in the release directory (`OUT_DIR` above), so every release's exact manifests are preserved for inspection or rollback.

### 7. Build and import the image

    build_image

A multi-stage Docker build:

- **Stage 1 (node:22-slim):** `npm ci && npm run build`, the React frontend, typechecked and bundled by Vite into static files.
- **Stage 2 (ubuntu):** Roswell + SBCL + all Lisp dependencies, then the data-ui source. The system is **pre-compiled at build time** so container startup loads fasls instead of compiling from scratch (this matters: slow startups once fought the liveness probe, and the probe won). The entrypoint runs with `--disable-debugger` so any unhandled error prints a backtrace and exits instead of waiting politely at a debugger prompt inside a container nobody is attached to.
- **The Quicklisp dist is pinned to an archived release** (`ARG QUICKLISP_DISTINFO_URL` in the Dockerfile, today 2026-01-01), never the rolling one, so no Quicklisp release can change or break a build with no change of ours. The pin has two parts, both in the Dockerfile just around the SBCL install. Part 1 writes a `quicklisp.dist` row into Roswell's config before the image's first `ros` command, so the Quicklisp that Roswell installs while bootstrapping SBCL is already the pinned dist. Part 2 then enforces the pin — it reinstalls the pinned dist and fails the build unless that is what is installed — before the first `ros install` resolves a single library. The build log shows `Quicklisp dist after bootstrap: 2026-01-01`, then `Installing dist "quicklisp" version "2026-01-01".`, both before the first `ros install`. The AMI bake mirrors both parts (see the golden AMI bullet, below). CI mirrors both parts too (`.github/workflows/ci.yaml`): part 1 is the step before the Roswell action, whose sbcl-bin install is the first `ros` command there — the bootstrap — and part 2 is the step after it, so CI resolves libraries from the dist the image is built from and not from whatever dist is current on run day (2026-11-29: a new `sanitize-html` release failed one `STY-SANITIZER-GRAMMAR` check in CI while the pinned copy passed it). The CI log shows the same two lines, in the part 2 step.

The image is then imported into the k3d cluster with `k3d image import`, so nothing leaves the machine. On evo-x2 (no `IMAGE_REGISTRY`) that is the whole story and no registry is involved. On prod-2 the registry path wraps the same steps: before the compile, a probe pulls the content-addressed image from ECR (`data-ui/<app>:deploy-<arch>-<git sha>-<model sha256>`) — a hit skips the compile and the build (only the k3d import runs); a miss builds exactly as above and pushes the image back as a best-effort cache fill (a push failure warns, never fails the deploy; `REBUILD=1` force-builds and re-pushes over the same tag).

**Moving the Quicklisp pin.** Change the ARG to another archived release's canonical `distinfo.txt` URL, build once to see the two lines, commit and publish, then deploy: each app's next build compiles against the new dist, so the first deploys are the test. The deploy hosts do not move with it. The compile gate keeps running on the host's own Quicklisp until that host is re-baked (the bake reads the ARG from the bootstrap clone's Dockerfile, so publish first) or, by hand as the host user, the bake's pin step is run followed by a replay of `dockerfile_ros_targets`. Deploys and hosts should not sit on different dists for long: the gate would compile against one dist while the image ships another.

### 8. Apply the manifests

    apply_manifests

`kubectl apply -f $OUT_DIR`, then wait for the PostgreSQL rollout, then the app rollout. First boot initializes the database (RBAC tables, roles, permissions, admin/guest users), which is why the app's startupProbe allows up to five minutes before the liveness probe is allowed to have opinions.

### 9. Update HAProxy

    update_haproxy

The only step that needs sudo. Details in [How HAProxy Routing Works](#how-haproxy-routing-works).

### 10. Update the row in Model Bank

    modelbank_sync_rows "<label>	<checkout>	<sha>	models/<name>.lisp	<origin>	<app-url>"

After promotion and the release record, beside the publication verdict, a deploy of a canonical model — its file is `models/<name>.lisp` at the deployed SHA, no `MODEL_FILE` — makes the model's row in Model Bank hold the code that deployment used. `scripts/lib/modelbank.sh` does it over Model Bank's REST API, as the service account in `$DATA_UI_STATE/modelbank-sync.env` (`/data/data-ui/modelbank-sync.env`, mode `600`): it finds the row by the `:name` the deployed code declares and, where Model Bank carries the Canonical checkbox, by its tick; files the old-code note and reads it back before anything changes; writes the deployed code; and creates the row, private to `models-user`, when the model has none. The closing summary carries one line per model, with three outcomes:

- `Model Bank: todos — row "To Do List" already holds the deployed code.` — nothing was written and no note was filed.
- `Model Bank: todos — row "To Do List" updated to the deployed code (v0.1 → v0.2); old-code note "Model code before v0.2: v0.1".`
- `Model Bank: scenebook — row "SceneBook" created (v0.6), private: shared with models-user, no public role; Canonical ticked.`

Anything else is a `WARNING: Model Bank:` line: the row was left alone and the deploy is unaffected — the step never fails a healthy deployment. Without the credentials file the step prints one skipped line and touches nothing. A handoff deploy (`MODEL_FILE`) and a dry run never reach it. The same step runs after a `staging update`'s last gate for every restarted profile's model and after a `staging activate-modelbank` restart verifies, for Model Bank's own row ([cli.md](cli.md#staging)).

## The Model Drives Everything

Worth repeating with the actual flow drawn out:

    models/<model-name>.lisp
        :name "todos" ──────────┬─→ namespace  dataui-todos
        :version "0.1" ────────┼─→ tag        todos-0.1-<git-hash>
        :domain "todo.demo..." ┼─→ HAProxy map entry + backend
        :repl t ───────────────┴─→ Swank port in the manifest (or not)

Change `:domain` in the model and redeploy: the new domain routes to the app. Bump `:version`: new tag, new release directory. Set `:repl nil`: the Swank listener vanishes from the deployment. The model is not *input to* the configuration; it *is* the configuration.

(Note the TODO in the example model: `:repl` should be `nil` in production. The Swank port is never exposed through a Service either way; it is reachable only via `kubectl port-forward`, which requires cluster credentials.)

## Environments

An *environment* is where a running instance lives. There are three: **development**, **staging**, and **production**. The word "mode" and ad-hoc "local"/"deployed" phrasing are retired in favor of these.

The environment is a property of the *launch path*, never stored in the model:

- `scripts/data-ui repl` (no profile) → development (throwaway 5444 database: the container and its volume are removed when the REPL exits, so the schema always matches the code just loaded)
- `scripts/data-ui repl <profile>` / `e-demo start <profile>` / `demo start <profile>` → staging (profiles run under systemd units via the e-demo / demo verbs); `profile expose` is a visibility toggle, not part of the definition
- `scripts/data-ui deploy <model>` → production (also the Deploy button, once production supports it — post-MVP)
- `scripts/data-ui item start` → an item's app, under the user unit `dataui-item@<name>`: development's shape (a REPL-able image on loopback, the static development admin password, an empty database that keeps its rows) on the item's own clone, database and ports, but always running until `item stop`. A fourth launch path that belongs to none of the three environments — it exists so planning and implementing runs leave development's ports (5444, 4010, 8081, 5445) alone ([cli.md](cli.md#item-environments))

One model may run in all three environments simultaneously, and each instance has its own database by construction:

- development: `dataui` in `pg-data-ui-repl` (port 5444)
- staging profile: `pg_ident(<profile>)` in `pg-data-ui-<profile>` (its own compose project)
- production: namespace `dataui-<name>` with its own postgres
- item: `dataui` in `pg-data-ui-item-<name>` (the item folder's `pgdata/`, its own compose project and port), with a test database of its own beside it in `pg-data-ui-item-test-<name>`

Convention: one instance per model per environment; a second copy in the same environment is a new model. Data: development is volatile (snapshots only); staging and production are persistent — staging is *not* disposable. The admin password is static in development (`admin / admin-password-1`, by convention — see [docs/snapshots.md](snapshots.md)) and generated per instance in staging (`profile.env`) and production (cluster secrets). Snapshot restore re-stamps the destination's own admin password hash, so a restored database always answers to its environment's password (see [docs/snapshots.md](snapshots.md) → Password re-stamping). During the MVP, staging is the flagship environment: it hosts Model Bank and has the Deploy button, which production lacks. Staging does not mirror production's substrate (host process vs k8s); passing staging is not a substrate guarantee. An environment is not a "tier": tiers are product offerings; environments are where an instance runs.

### `PUBLIC_ORIGIN` (public pages)

The public pages (`/p/`, the sitemap, the feed) build every absolute URL — canonical, `og:url`, `article:published_time`, feed guid, `Sitemap:` line — from one configured origin, never from the request's `Host`. It is an absolute `http`/`https` origin with no path, query, or fragment:

- development: defaults to `http://127.0.0.1:$HTTP_PORT` (no variable needed)
- staging: `profile create` writes `PUBLIC_ORIGIN=http://127.0.0.1:<port>` into `profile.env`; `profile expose` rewrites it to `https://<domain>` and `profile unexpose` restores the loopback spelling, each printing that the profile must be restarted so the image re-reads it. `load_profile` treats the key as required — existing profiles must add the line (a missing origin is how a staging unfurl ships a loopback canonical)
- production: the deploy template sets `PUBLIC_ORIGIN=https://{{DOMAIN}}` in the pod env

For Model Bank, `staging update` temporarily removes the public route. If Model Bank was public, `staging activate-modelbank` writes the selected model's HTTPS staging origin **before** restarting the service, even when it leaves the route closed. The later `--expose` reuses that process. Before restoring the route it checks the running server's `robots.txt` over loopback for the public `Sitemap:` URL. A mismatch leaves Model Bank unexposed: check the model's staging domain and the profile's `PUBLIC_ORIGIN`, then rerun `staging update` and activation. Editing `profile.env` alone cannot change the URLs a running process serves.

A bad value is a 500 on `/p/` (the log names `PUBLIC_ORIGIN`); the authenticated API keeps working. Public pages are rendered on request and need no rebuild after a snapshot restore.

### `LOG_SEVERITY` (log severity)

The threshold of the app's one p-log sink: the image reads the variable once, at load, and `init` opens the sink at it (`install-log-sink`, `lisp/startup.lisp`). The accepted values are `debug`, `info`, `warn` and `error`, in any case; an entry is written when its severity is at or above the threshold, and unset or blank means `INFO`. Any other word refuses the start — before a sink or Swank opens, naming the word and the four accepted — so a typo cannot silently select a level.

- production: the deploy template sets `LOG_SEVERITY=INFO` in the app container's env
- staging: `profile create` writes `LOG_SEVERITY=INFO` into `profile.env`; a profile whose file predates the variable reaching the sink may still say `LOG_SEVERITY=DEBUG` — the rollout note is in [cli.md](cli.md#log-severity)
- development and the test runner: `DEBUG` by default; an item's app `INFO` and its suite `DEBUG`

There is no live setter: the change is the environment and a restart. In production `kubectl -n dataui-<name> set env deploy/dataui-<name> LOG_SEVERITY=<value>` changes the pod template and rolls the deployment (`Recreate`), and the next deploy renders the template's value again. `DEBUG` is for deliberate investigations only ([Reading the app logs](#reading-the-app-logs)): at that severity rbac and the backend log every query's bound values, password hashes included, and the volume shortens the time the container log keeps.

### `:domain-stg`

The model's `:domain` remains the canonical production FQDN, used by `deploy`. Staging exposure (`profile expose`) reads `:domain-stg`; when the author omits it, the compiler derives it by suffixing `-stg` onto the first DNS label of `:domain` (`todo.demo.data-ui.com` → `todo-stg.demo.data-ui.com`). An explicit `:domain-stg` always wins; it must differ from `:domain` (one HAProxy map line, one owner) and requires `:domain` when written. The deploy-button exception is modelbank: staging keeps the clean canonical URL (`modelbank.demo.data-ui.com`) and production takes the `-p` suffix — both explicit. `-stg` hosts and modelbank's two names all live under the existing `*.demo.data-ui.com` wildcard (DNS + TLS), so no new zone or certificate is involved.

### Generate-button prompt log

Every real `:generate-model` LLM call (the Generate button on Model Bank) writes its full prompt — system message, user message, LLM model, temperature, record name, timestamp — as one org-mode file to the shared host directory `/data/k8s/data-ui/generate-log/`, named `<app-name>-<record-name>-<timestamp>.org`. Format: one level-1 org heading per field (the former JSON keys); the `* system-prompt` heading carries two level-2 children mirroring the prompt's two parts — `** Model Syntax Reference` (`docs/model-reference.md` verbatim in a `#+begin_src markdown` block) and `** Examples` (the framing prose, then every demo in one `#+begin_src lisp` block). Both blocks are org-comma-escaped so a `C-c '` edit round-trips; in the JSON body the two parts ride one system string, with part 2 opening under a `# Examples` markdown heading. (2026-09-27: the prompt's NUL pollution — a `u:slurp` UTF-8 bug that sent ~233 literal NULs to the LLM — was fixed at the source in dc-eclectic.) Unconditional and best-effort: a logging failure (missing dir, full disk) is logged and never fails Generate; test runs using the LLM override write nothing. The API key is a header and never rides the logged body. The directory is host-level today (every host instance runs as the same user); `/data/k8s/` placement means extending it to deployed production apps later is a pure ops change — mount a hostPath PV at the same path into app pods, zero code delta. The instance cannot yet name its environment (a backlog item), so dev and staging generations are distinguished only by app + record name.

## Time Zones: Rollout and Goldens

Backlog item "Time zone" (December 2026) made the database clock a decision and the REST API zone-aware. Storage, the backend, hooks and the public pages stay UTC; each user's Settings **Time Zone** field names the IANA zone the API reads and renders that user's `:timestamp` values in, `UTC` by default ([docs/rest.md](rest.md#timestamps-and-the-callers-time-zone)). Nothing in a deploy changes shape — no manifest, no model key, no environment variable — but three things are new: a dependency on a deploy host, an ownership a start needs, and what a site's goldens must contain.

### Deploy-host prerequisite: `local-time`

The zone arithmetic is the `local-time` library: a new dependency in `data-ui.asd` and a new `ros install local-time` line in the `Dockerfile`, which also installs the `tzdata` package — the system zone repository under `/usr/share/zoneinfo/` that the engine reads explicitly at start-up. The image build carries both, and a fresh AMI bake replays the Dockerfile's `ros install` lines. A **deploy host** runs the compile gate on its own SBCL before it builds the image, so its own Quicklisp needs `local-time` before its first deploy of this code — as the user that runs `scripts/publish-data-ui` and `scripts/data-ui deploy`:

    ros install local-time

`make install-dependencies` does the same through the Makefile's `third-party-stuff` target, which is what CI runs. The existing **prod-2 deploy host** gets the line by hand before its first deploy rather than waiting for a bake. A host without it fails the compile gate on a missing-component error for `local-time`: do not continue past that with a workaround — install the dependency. The host's own `tzdata` is never read; only the image's is.

### Preflight: the connecting user must be able to alter the database

Every start pins the instance's database clock to UTC — `ALTER DATABASE "<name>" SET TIME ZONE 'UTC'`, then `SET TIME ZONE 'UTC'` on the initializing session — and verifies both before any table or user is written; a pin it cannot verify stops the start (`init-database` → `pin-database-time-zone`, `lisp/database.lisp`). `ALTER DATABASE` needs the database's ownership, and every start runs it again, so the user the app connects as has to hold that ownership itself: the owner, or a member of the owning role. Each instance has its own database by construction ([Environments](#environments)), created by the user that connects to it, so a fresh instance — a new deploy, a new profile, a new item — needs no check. The check is for a database that came from somewhere else, and **prod-2's was not verified while this was built**. Before the first deploy of this code to such a site, run as the app's user (`scripts/data-ui psql prod-2:prd:<name>`, or the `psql` verb for the site at hand):

    select current_user as app_user,
           pg_get_userbyid(datdba) as owner,
           (datdba = (select oid from pg_roles where rolname = current_user)
            or pg_has_role(current_user, datdba, 'member')
            or (select rolsuper from pg_roles where rolname = current_user)) as can_pin
    from pg_database
    where datname = current_database();

`can_pin` must be `t`. When it is `f`, the present owner or a superuser gives the ownership once, before the deploy:

    ALTER DATABASE "<name>" OWNER TO "<app_user>";

or, keeping the ownership where it is, `GRANT "<owner>" TO "<app_user>";`. Running the two pin statements by hand as the owner instead does **not** help: the next start runs the `ALTER` again as the app's user and stops there, with an error naming the statements and the ownership. A missed preflight is therefore a loud CrashLoop at the first start, never a silently unpinned clock. And add nothing that would override the pin on a connection — no `PGTZ` in an instance's environment, no `SET TIME ZONE` of your own in a connection setup: either moves that connection's clock off UTC while the database default still reads UTC, the start's own session still verifies, and nothing shows it.

### Per-site rollout

Once per site, in this order:

1. **Snapshot the site** — the ordinary pre-deploy save, `scripts/data-ui snapshot save prd-<name>-<stamp> prd:<name>` from the deploy host ([docs/snapshots.md](snapshots.md)).
2. **Deploy, then read the start's log at once.** The first start pins the clock — one line, `"in":"pin-database-time-zone","status":"database clock pinned to UTC"` — and on a database that predates the item `create-tables` then adds `settings.setting_time_zone` (nullable, default `UTC`, so every existing row reads UTC) as a `"state":"added column"` line and converts a legacy `usage_when` to a timestamp as a `"state":"converted column type"` line, both under `in=create-tables`. A database that also predates backlog item "Timestamp display format" gains `settings.setting_timestamp_format` in the same pass, as another `"state":"added column"` line (nullable, default `YYYY-MM-DD h:mm AM/PM`, so every existing row reads it); no account needs a hand-set value, and a golden restores whatever each account had chosen. All of it happens before the web server listens. Read it with `kubectl -n dataui-<name> logs deploy/dataui-<name>`, or the unit's journal for a profile, and read it soon after the rollout: the container log is a rotating tail, and a busy instance keeps a limited time of it — about four minutes while every instance logged at debug (the Backlog on prod-2, 2026-12-21, before `LOG_SEVERITY` reached the sink), more at the `INFO` a start now takes, though no retention window is promised. The start's log opens with its own confirmation, `"in":"install-log-sink","status":"log sink open"`, whose `severity` field names the threshold the sink took ([`LOG_SEVERITY`](#log_severity-log-severity)). A start read later shows none of these lines, and that is not a failure. The same three facts stand in the database and do not rotate, read as the app's user the way the preflight above is: `show timezone` answers `UTC` and `pg_db_role_setting` holds `{TimeZone=UTC}` for the database; `usage.usage_when` is `timestamp without time zone` in `information_schema.columns`; `settings.setting_time_zone` stands and its rows read `UTC`. What the database cannot show is a warning the start logged, which is what the log is for. The pin line is not optional: a start without it is a CrashLoop carrying the pin's error (the preflight above). A usage cast that fails is an error line under `in=create-tables` and the start goes on — finish it by hand as [docs/migration.md](migration.md#the-one-applied-type-change-usage_when) says, after looking at each value it refused.
3. **Set the zones by hand.** Each real and demo account's Settings **Time Zone** field is set to the zone it works in — Donnie's, or Sofia's when he asks her. Machine accounts stay `UTC`. Until an account's zone is set it reads and types in UTC, as everything did before this item. Know what the setting does to old data, Donnie's decision of 2026-12-20: a timestamp typed before the item was stored exactly as typed, so it now reads in the account's zone at the instant that wall clock names in UTC, and visibly moves by the old typist's offset — an 08:00 typed in Los Angeles before the item is 08:00 UTC, midnight there. Nothing is rebased.
4. **Take the site's new golden at once** — `stg-<profile>-golden` for each e-demo, and Model Bank's manually restored golden. A golden taken before step 3 restores `UTC` to every account at each nightly reset; one taken before the item restores `usage_when` as text, which the next start converts again by itself ([docs/migration.md](migration.md#the-one-applied-type-change-usage_when)).

Rolling this item back is a restore of the pre-deploy snapshot under the old image, never the old image over the converted database: [docs/migration.md](migration.md#the-one-applied-type-change-usage_when).

## Deployment State: Where Things Live

Deployment state lives **outside the repository**, in `/data/data-ui/deploy/` on the deploy host:

    /data/data-ui/deploy/
    ├── ports.lock                      # name env port, one per line
    └── todos/
        ├── secrets.env                 # instance credentials (0600)
        └── releases/
            ├── 0.1-c13571a/            # every release's manifests, kept
            └── 0.1-6d8f586/
                ├── 00-namespace.yaml
                ├── 05-secrets.yaml
                ├── 10-pv.yaml
                ├── 15-pvc.yaml
                ├── 20-init-sql.yaml
                ├── 30-postgres.yaml
                ├── 40-data-ui.yaml
                ├── haproxy-backend.cfg
                └── haproxy-map-entry

Beside that directory stands the credentials file of the Model Bank write (step 10): `$DATA_UI_STATE/modelbank-sync.env`, `/data/data-ui/modelbank-sync.env` on both sites, mode `600` and owned by the user that runs the script. It holds three keys — `MODELBANK_SYNC_USER` and `MODELBANK_SYNC_PASSWORD`, the service account `deploy`, and `MODELBANK_SYNC_URL`, the public HTTPS address of Model Bank, on a site that is not the staging host — and is parsed, never sourced. It is a secret like `secrets.env` and not recoverable state: delete it and the Model Bank write turns into one skipped line until it is written again.

Why outside the repo? Because rendered manifests are *derived output* (rebuildable from model + templates + state) and secrets are, well, secret. The repo holds source; the state directory holds facts about one particular machine's cluster. Deleting the whole state directory is recoverable: ports and secrets are re-read from the live cluster on the next deploy.

Application *data* lives in a third place: the k3d cluster binds `/data/k8s` (host, on the SSD) into the node at the same path, and each instance's PersistentVolumes use `/data/k8s/data-ui/<name>-<env>/{db,files}`. So even `k3d cluster delete` cannot destroy application data; it survives on the host filesystem.

Three layers, three lifetimes:

| Layer                          | Lives                         | Survives                  |
|--------------------------------|-------------------------------|---------------------------|
| Source (model, templates)      | git repo                      | everything                |
| Deploy state (secrets, ports)  | `/data/data-ui/deploy` | cluster recreation      |
| App data (database, files)     | `/data/k8s/data-ui`           | cluster deletion          |

## Secrets, and How to Get the Admin Password

Each instance has exactly three secrets, generated once at first deploy:

- `DB_PASSWORD`: PostgreSQL password for the `dataui` user
- `ADMIN_PASSWORD`: the application's `admin` login
- `JWT_SECRET`: signs the API's access and refresh tokens

### Getting the admin password

The easy way (on the deploy host):

    grep ADMIN_PASSWORD /data/data-ui/deploy/todos/secrets.env

The canonical way (works even if the secrets file is gone, from any machine with cluster access):

    kubectl get secret -n dataui-todos dataui-todos-secrets \
        -o jsonpath='{.data.admin-password}' | base64 -d; echo

Both should agree. If they don't, trust the cluster: the file is a cache; the Secret is the truth. (This is a recurring design theme. When a cache and the cluster disagree, the cluster wins, the same way the dictionary wins at Scrabble.)

A war story, so you don't repeat it: the very first end-to-end deploy "failed" with a wall of 401s. Backend verified healthy, JWTs verified valid, much head-scratching: the operator was logging in with the *old* admin password from a previous instance's secrets. If your freshly deployed app rejects you, read the password again, slowly.

### Password re-stamping on snapshot restore

The snapshot machinery (dev + staging profiles, and production via `prd:` addresses) re-stamps the destination's own admin password hash after every restore, so the env and the database never disagree. For a `prd:<name>` destination the working password after a restore is the cluster Secret's `admin-password` — restore reads it live from the Secret (never the `secrets.env` cache) and re-stamps with exactly that value. See [snapshots.md](snapshots.md) → Production for the full `prd:` story (deploy-host-only, scale-to-0 restore, prerestore slot, the EXIT trap's failure modes).

### Password format trivia

`ADMIN_PASSWORD` is generated as `$(openssl rand -hex 8)-a1`. The `-a1` suffix is not decoration: the rbac library's password policy requires at least one letter, one digit, and one punctuation character, and sixteen random hex characters can satisfy the first two but never the third. The suffix guarantees all three, and the sixteen random hex chars provide the entropy. Yes, this was learned the hard way. No, the instance that taught us is no longer with us.

### Rotation

There is no rotation tooling yet. If you must rotate manually: update the Kubernetes Secret, update `secrets.env`, restart the deployment, and for `DB_PASSWORD` also `ALTER USER dataui PASSWORD ...` inside postgres (that is `scripts/data-ui psql prd:<name>`, typed on the deploy host — [cli.md](cli.md#psql)), in that order of caution. For a demo instance, the clean-slate procedure below is honestly less error-prone.

## Production Backups: Off-Site on S3

The snapshot pool lives on the same SSD as the databases it protects, which makes it a convenience, not a disaster recovery plan. Six production instances have data that must survive the machine: SceneBook (the first paying customer's continuity data), Second Take (the public showcase twin of SceneBook, its content entered by hand) and Model Bank (the model catalogue) on evo-x2, and the Backlog app (the project's own memory), the Business app and the website at `data-ui.com` (the blog app) on prod-2. For those, host-side timers upload fresh snapshots off the machine entirely — into a private, versioned S3 bucket. The pool can burn with the house; the S3 copy cannot. (Until November 2026 this role was filled by a Google-Drive folder synced by Insync — but the folder lived on the same host's `/data`, so a dead host took its only off-site copy with it, the 2026-11-18 outage class. The Drive folders remain as a read-only legacy archive; nothing new depends on them.)

The target is one bucket, `data-ui-backups-232168665831` (us-east-1, private, public-access-blocked, SSE-S3, versioned). Retention is **lifecycle rules, never scripts** — deletion is S3's job, and the backup credentials cannot delete at all. The key prefix carries the host and the tier:

| Key prefix (`s3://<bucket>/…`) | Contents | Expires |
|---|---|---|
| `evo-x2/backlog/hourly/` | full triple per hour | 1 day |
| `evo-x2/backlog/daily/` | server-side copy of one hourly triple | 30 days |
| `evo-x2/scenebook/rpo/` | `.dump` + `.meta`, by hand only (no timer since 2026-12-23) | 1 day |
| `evo-x2/scenebook/daily/` | full triple incl. photos tar, one a week (Sundays 03:20) | 30 days |
| `evo-x2/second-take/rpo/` | `.dump` + `.meta`, by hand only (no timer) | 1 day |
| `evo-x2/second-take/daily/` | full triple incl. photos tar, one a week (Sundays 03:20) | 30 days |
| `evo-x2/modelbank/hourly/` | full triple per hour | 1 day |
| `evo-x2/modelbank/daily/` | server-side copy of one hourly triple | 30 days |
| `evo-x2/backlog/model/`, `evo-x2/scenebook/model/`, `evo-x2/second-take/model/`, `evo-x2/modelbank/model/` | the model file | never (noncurrent after 90 d) |
| `prod-2/<app>/…` | the same tiers, written by prod-2's timers | same (the `evo-x2/` rules were cloned onto `prod-2/` when the site was built; later apps' rules were added by hand) |
| `prod-2/blog/hourly/` | full triple per hour — the website, which was born on prod-2 | 1 day |
| `prod-2/blog/daily/` | server-side copy of one hourly triple | 30 days |
| `prod-2/blog/model/` | the website's model file (`models/local/blog.lisp`) | never (noncurrent after 90 d) |
| `prod-2/site/…` | release records + the per-site manifest | 90 d noncurrent |

The site prefix is parameterized (`BACKUP_SITE`, default the site marker, else `evo-x2`): prod-2's timers write `prod-2/`, evo-x2's stay `evo-x2/`. `RESTORE_SITE` (default `BACKUP_SITE`) retargets `restore`/`recover` reads — the move runbook stages evo-x2's set onto prod-2 with `RESTORE_SITE=evo-x2`, and the reverse (staging prod-2's set on evo-x2, e.g. for a drill or a move back) is `RESTORE_SITE=prod-2`. On prod-2 the instance role carries the credentials (the env file holds only `AWS_REGION` and `AWS_BUCKET`); on evo-x2 the `dataui-backup-evo-x2` IAM user remains.

Lifecycle filters are **full key prefixes** (`evo-x2/` first) — a filter like `backlog/hourly/` matches nothing under `evo-x2/backlog/hourly/…` and the rule never fires. Versioning is the backstop for the no-delete posture: every rule carries a `NoncurrentVersionExpiration` too (1 day for the data tiers, 90 days for the model prefixes), or the bucket would grow forever behind delete markers.

The machinery is *not* part of `scripts/data-ui` — it is host machinery, one script per app shipped in the repo under `ops/` (`ops/backlog-backup`, `ops/scenebook-backup`, `ops/second-take-backup`, `ops/blog-backup`, `ops/business-backup`, `ops/modelbank-backup`) and run from `~/bin/<unit>` as a symlink into the production clone's copy, driven by **user-level** systemd timers (lingering is enabled for the user, so they run at boot with no login session). Each app installs **five units**: the base `.service`/`.timer` pair, a `-daily.service`/`-daily.timer` pair (`OnCalendar=*-*-* 03:20:00`, `Persistent=true`), and one shared `-fail.service` — all but `scenebook-backup` and `second-take-backup`, which install **three**: the `-daily` pair, weekly (`OnCalendar=Sun *-*-* 03:20:00`), and the fail unit:

- `scenebook-backup` — **weekly** since 2026-12-23: the 03:20 cycle saves a **fresh full triple** to `scenebook/daily/` every Sunday (`OnCalendar=Sun *-*-* 03:20:00`, `Persistent=true`; there is no hourly tier to promote from), kept 30 days — four or five backups. Until then a second timer ran every 30 minutes and uploaded `.dump` + `.meta` only to `scenebook/rpo/` (the RPO tier — the full-cycle-only photos tar kills the tar-multiplication problem); `run` without an argument still takes such a pair, by hand, and the tier still expires after a day. The schedule went weekly on the evidence that the instance's own data is idle (nothing of the customer's had changed in 27 days). If SceneBook goes into daily use, a week is a long way to fall — revisit the schedule then.
- `second-take-backup` — Second Take, the public showcase twin of SceneBook at `second-take.demo.data-ui.com` (`prd:second-take`), in `scenebook-backup`'s weekly shape from its first day (2026-12-23): the 03:20 cycle saves a **fresh full triple** to `second-take/daily/` every Sunday, kept 30 days, and `run` without an argument takes a database-only pair by hand. The script is a twin of `scenebook-backup` — the same code under the app's names, plus header notes of its own — so the bullet above describes its cycle. Its content was entered by hand on 2026-12-21 and 2026-12-22 and is finished: it is a demo that will not change from here, and it has a golden snapshot in the pool, so the week rests on the same ground as SceneBook's. The weekly schedule was Donnie's choice. Second Take is deployed on prod-2 as well, but that copy holds no content and the public domain is served from evo-x2: the timer exists on evo-x2 alone. Its model lives only in `models/local/`, so the model sync takes the lookup's second path.
- `backlog-backup` — hourly, saves `prd-backlog-<YYYYMMDD-HHMM>` from `prd:backlog` and uploads the full triple to `backlog/hourly/`. The 03:20 daily **promotes** the newest hourly triple to `backlog/daily/` with a server-side copy (S3-to-S3, no download, no egress).
- `blog-backup` — the website at `data-ui.com` (the blog app, `prd:blog`), in Backlog's shape: hourly, saves `prd-blog-<YYYYMMDD-HHMM>` and uploads the full triple to `blog/hourly/`, and the 03:20 daily promotes the newest hourly triple to `blog/daily/`. The website runs on prod-2 alone, so its objects live under `prod-2/blog/`; its lifecycle rules are its own three — the `prod-2/backlog-*` rules with the app name changed — because the one-time clone of the `evo-x2/` rules that equipped prod-2 had nothing to copy for an app that never ran there.
- `business-backup` — the Business app at `business.demo.data-ui.com` (`prd:business`), in Blog's shape: hourly, saves `prd-business-<YYYYMMDD-HHMM>` and uploads the full triple to `business/hourly/`, and the 03:20 daily promotes the newest hourly triple to `business/daily/`. Business runs on prod-2 alone, so its objects live under `prod-2/business/`; its lifecycle rules are its own three likewise.
- `modelbank-backup` — Model Bank, the host profile at `modelbank.demo.data-ui.com` (`stg:modelbank`), in Backlog's shape: hourly, saves `stg-modelbank-<YYYYMMDD-HHMM>` and uploads the full triple to `modelbank/hourly/`, and the 03:20 daily promotes the newest hourly triple to `modelbank/daily/`. Model Bank runs on evo-x2 alone, so its objects live under `evo-x2/modelbank/`; its lifecycle rules are its own three. It is the one backup of a host profile rather than a k3d deploy: the address resolves through the profile's `profile.env`, `scripts/data-ui` routes the `stg:` save to the staging checkout itself, and snapshot names follow the `stg-` family, beside the profile's word-named slots (immune to the prune). `restore` only stages a triple into the pool; a `stg:` restore does not stop the app by itself, and Model Bank's restore procedure is not settled yet (the "Backup refactor" item).

Each app's daily cycle also syncs the **model file** into `<prefix>/model/` (resolved in the production checkout with set-model's shadow order: `models/<name>.lisp` first, else `models/local/<name>.lisp`). Snapshots do not carry the model, and VIP models live in gitignored `models/local/` — the model rides the backup so a cold host never dies mid-crisis for lack of it. A missing model file fails the daily run loudly. (The website's, the Business app's and Second Take's models are `models/local/` models, never committed, so their syncs take the second path of that lookup.)

The scripts live in git under `ops/` and reach the host through a symlink: `~/bin/<unit>` → `/data/data-ui/repos/production/ops/<unit>`. The repo home gives them history, review, and a cold-host rebirth path (clone the repo, re-link, `start`); the stable `~/bin` name keeps the public verbs, the `PATH`, and the units' `ExecStart` unchanged. A symlink into a local clone carries none of the old Drive-symlink hazard — that risk was the Insync daemon behind the link, not symlink-ness. The coupling to accept: backup-machinery changes ride the normal deploy train, so a routine deploy pull updates the running scripts (each change lands reviewed and versioned, where untracked real files in `~/bin` had neither). Link a script into the production clone only after a deploy has put its file there. Until then it may point at a checkout that holds it, as SceneBook's link did until 2026-12-23 and Model Bank's and Second Take's did for a few hours that day; pointed at the production clone too early, the link dangles and the run fails with `203/EXEC`, its failure ping failing the same way. On evo-x2 the links of the three timers, `~/bin/scenebook-backup`, `~/bin/modelbank-backup` and `~/bin/second-take-backup`, now resolve to the production clone.

One base cycle: `snapshot save` the timestamped triple via the production clone's `scripts/data-ui` (downtime-free), verify all three files, upload `.meta` (+ `.files.tar.gz` where the tier holds it) then `.dump` **last**, head-verify each object's size, then `rm` the pool triple and prune the pool. S3 objects are atomic — there is no half-written-file hazard. The prune matches only names whose suffix parses as `YYYYMMDD-HHMM` (the name is the save time; mtimes are never consulted), so word-named snapshots (`-final`, `keep-*` copies) and the machinery's own slots (`-last`, `-prerestore`, the bare `prd-<name>`) are immune; the S3 side is never pruned by a script — lifecycle owns remote retention. The daily promotion copies with the plain `CopyObject` API (`aws s3api copy-object`), never `aws s3 cp`: from 8 MiB the high-level command copies in parts — it does not raise its threshold from `AWS_S3_MULTIPART_THRESHOLD` — and there first calls `GetObjectTagging` on the source, which no backup identity was granted. Until 2026-12-23 every promotion of a triple holding an object that size failed (Backlog lost nine dailies between 2026-12-09 and 2026-12-20).

The aws CLI is **stateless** (no agent, no local sync state; the script is the sync) and lives in `/snap/bin` — the scripts put a `PATH` that includes it after the inherited one, because systemd user units would not find it otherwise. Credentials live in `~/.config/data-ui-backup.env` (mode 600, not synced): on evo-x2 `AWS_ACCESS_KEY_ID`, `AWS_SECRET_ACCESS_KEY`, `AWS_REGION`, `AWS_BUCKET` — the `dataui-backup-evo-x2` IAM user, scoped to the `evo-x2/` prefix of this bucket for writes and reads (`PutObject`/`GetObject` + the five multipart actions, `ListBucket` conditioned to the prefix), plus read-only on `prod-2/*` (`GetObject`, and `ListBucket` conditioned to that prefix) so a reverse move or cross-site drill can stage prod-2's sets on evo-x2. **No `DeleteObject`, no lifecycle or bucket admin** — a buggy script cannot destroy history. On prod-2 the key pair is optional: the instance role carries the credentials (the env file there holds only region and bucket), scoped to `prod-2/*` with read on `evo-x2/*` for the moves. The role also carries a separate read-only inline policy, `backup-read-object-tags` (`s3:GetObjectTagging` on `prod-2/*`), added 2026-12-23 so a plain `aws s3 cp` can promote there too; `write_role_policy` in `ops/prod-2-aws.sh` grants the same action, so a `site-policy` re-apply keeps it.

If a cycle fails, the shared `OnFailure` fail unit pings Mattermost (the macnod-bot user; the Operations channel, Water Bottle until 2026-12-23) naming the failed service, with the journal tail. Its credentials live in `~/.config/<unit>.env` (mode 600, not synced); a missing or incomplete file degrades the ping to a stderr line — it never blocks a backup or a stop. The posting account (`evo-x2`) is an ordinary member of the channel, not a system administrator (since 2026-12-23), so a new channel needs that account added as a member before the env files are pointed at it. `mm_ping` judges a post by its HTTP status — only a 2xx is `ping sent.` — so a post Mattermost refuses (401, 403, 404) or an unreachable server is reported as a failure on stderr, with the status and the reply, and the fail unit itself then shows as failed. (Until 2026-12-23 it looked for `"id"` in the reply, which Mattermost's error replies carry too, so a refused post was reported as sent.)

### Verbs

    scenebook-backup status      # timer states, last-run results, newest object per tier, model sync date
    scenebook-backup run         # one base cycle now (by hand for SceneBook, weekly since 2026-12-23; the hourly timers' body for the rest)
    scenebook-backup run daily   # the daily cycle (weekly for SceneBook: full save + model sync; promotion + model sync for the rest)
    scenebook-backup restore     # newest daily-tier backup -> snapshot pool
    scenebook-backup restore prd-scenebook-daily-20261119-1000
    scenebook-backup restore prd-scenebook-20261119-1000 rpo   # a specific RPO-tier backup
    scenebook-backup location    # print the S3 backup prefix
    scenebook-backup stop        # disable the timers, remove their units (S3 objects stay)

(`backlog-backup`, `blog-backup`, `business-backup` and `modelbank-backup` take the same verbs, with the tiers `daily` and `hourly`; `second-take-backup` takes them with SceneBook's tiers, `daily` and `rpo`.) Restoring downloads the tier's objects back into the snapshot pool, where `snapshot list` sees it; from there the normal `snapshot restore` machinery takes over. The pool is the interface — S3 is just another place triples live. The tier is the second argument or a `--tier` flag, never a bare snapshot-name slot. The printed follow-up command targets `prd:<app>` by default; `RESTORE_PRINT_TARGET=<address>` retargets it (drills and gates point it at a scratch profile) — it changes only the printed text, never where anything lands.

    <unit>-backup recover          # select the freshest COMPLETE set, download it, print the restore order
    <unit>-backup recover --check  # select + verify completeness without downloading (rebirth preflight)

`recover` never relies on key order across tiers: candidates group by exact basename per tier, sidecars complete a candidate only from the same tier, and the newest **complete** candidate wins — a newest candidate missing `files.tar.gz` falls back to the older complete triple. Backlog prefers the hourly tier when its newest complete triple is newer than the daily's. SceneBook and Second Take pick the newest complete daily triple, then apply the newest rpo dump+meta pair on top **only when its timestamp is newer** (that tier is empty unless a by-hand `run` left a pair); the daily-files / rpo-database age gap is printed verbatim first (which files tree accompanies which database, and how far apart). The printed `restore: <name>` lines are the restore order — `scripts/data-ui rebirth --fresh-data` runs them itself.

### Example: pull the latest production backlog backup onto evo-x2

Backlog runs on prod-2, so its freshest triples are in prod-2's pool and in the `prod-2/` S3 prefix, not on evo-x2. The short road is the snapshot verb's site prefix: from evo-x2 it reaches prod-2's pool over its ssh alias, and every file is verified by size and sha256 before anything lands (see [snapshots.md](snapshots.md#copying-a-snapshot)). On evo-x2:

    scripts/data-ui snapshot list prod-2:
    scripts/data-ui snapshot copy prod-2:prd-backlog-20261122-2300 prd-backlog-20261122-2300

The first lists prod-2's whole pool; the second pulls the triple it names into the local pool — substitute a name the listing shows (the hourly backup names its slots `prd-backlog-<YYYYMMDD-HHMM>`; a run on 2026-11-22 left `prd-backlog-20261122-2300`). The verb copies; it never restores, and it prints the restore line.

Confirm it landed, then restore it into the local dev instance. Postgres has to be up first (`scripts/data-ui db` or `repl`):

    scripts/data-ui snapshot list
    scripts/data-ui snapshot restore prd-backlog-20261122-2300 dev:backlog

Do not restore to `prd:backlog` from evo-x2. That instance lives on prod-2, and a `prd:` restore scales the app to 0. A model mismatch is a hard refuse, not a warning.

The other road is S3. `recover` stages into the snapshot pool of the host it runs on; it does not touch the live app, and S3 keeps its copy — and it is the only road by which prod-2 itself pulls evo-x2's data, since a production-only site takes no `evo-x2:` operand. Log into prod-2 and run `~/bin/backlog-backup status`, then `~/bin/backlog-backup recover`: `status` is the look, `recover` is the pull, and it prints the name it staged (it picks the newest *complete* set, so the name may differ from the pool's newest). On evo-x2, `RESTORE_SITE=prod-2 ~/bin/backlog-backup recover` stages prod-2's set the same way.

### The gap to know about

Coverage is per app and explicit. A newly deployed production instance has **no off-site backup** until someone installs a timer for it (copy the script from `ops/`, change its per-app constants — `PREFIX`, `APP_PROFILE`, `S3_APP_PREFIX`, `MODEL_NAME` — and the unit name, symlink it into `~/bin`, add the app's tier prefixes and lifecycle rules, and run `start`); nothing in `deploy` creates one. If an app's data matters, its backup timer is part of its definition of done.

## The Kubernetes Manifests

Each instance is fully isolated in its own namespace, `dataui-<name>`. The manifests, in apply order:

| File                | What it creates                                          |
|---------------------|----------------------------------------------------------|
| `00-namespace.yaml` | The namespace `dataui-<name>`                            |
| `05-secrets.yaml`   | `dataui-<name>-secrets` (the three credentials)          |
| `10-pv.yaml`        | Two hostPath PersistentVolumes: db (2Gi), files (5Gi)    |
| `15-pvc.yaml`       | The matching PersistentVolumeClaims                      |
| `20-init-sql.yaml`  | ConfigMap with the schema init SQL                       |
| `30-postgres.yaml`  | PostgreSQL 16 Deployment + `postgres` Service            |
| `40-data-ui.yaml`   | The app Deployment + NodePort Service                    |

Highlights of `40-data-ui.yaml`:

- **An init container** waits for postgres to answer, then applies the schema SQL, but only if the `users` table doesn't already exist, so restarts don't re-run it. On a restart the app's own start-up brings the existing schema up to the model instead: it creates missing tables, adds new nullable columns, and reports the rest as drift ([migration.md](migration.md)).
- **The app container** gets its entire configuration through environment variables (12-factor style): DB coordinates, the three secrets via `secretKeyRef`, document root, the version tag, and `LOG_SEVERITY=INFO`, the log sink's threshold ([`LOG_SEVERITY`](#log_severity-log-severity)).
- **Probes:** a `startupProbe` gives first boot up to 5 minutes (database initialization happens then); after startup succeeds, a `readinessProbe` (every 5s) gates traffic and a `livenessProbe` (every 15s) restarts a hung container. All three hit `GET /health`.
- **Request serialization (interim):** every dispatched request except the exact `/health` script name enters a gate in `lisp/rest.lisp` one at a time per Lisp process. For MP4 downloads, `/p/files/` and `/api/file` authorize each request, open the file and prepare the response under the gate, then release it before sending headers or bytes. A slow viewer can keep a connection open while other visitors navigate. `/health` deliberately stays outside the gate, so the probes above and the HAProxy `option httpchk GET /health` check in "How HAProxy Routing Works" keep answering even when a request holds the gate indefinitely: a passing `/health` reports liveness, not that the app is serving. Async workers and REPL activity are not covered. The backlog item **Interim request serialization** owns the temporary gate; **Deadlock under concurrent requests** owns the real fix and the gate's removal.
- **Strategy `Recreate`**, because the files PVC is ReadWriteOnce: a rolling update would deadlock with old and new pods both claiming it.
- **Swank lines** carry the `#@repl` marker in the template and exist only for REPL-enabled models.

## How HAProxy Routing Works

HAProxy was already serving other domains on this host, so Data UI had to move in without rearranging the furniture. The design adds exactly one line to the existing config, once, and after that **new instances never touch the main config at all.**

Three pieces:

### 1. The map file: `/etc/haproxy/data-ui.map`
A plain text file mapping hostnames to backend names:

    todo.demo.data-ui.com dataui-todos
    parts.demo.data-ui.com dataui-parts     # (a future instance)

### 2. One routing rule in the https frontend (added once)

    use_backend %[req.hdr(host),lower,map(/etc/haproxy/data-ui.map)] \
        if { req.hdr(host),lower,map(/etc/haproxy/data-ui.map) -m found }

In English: lowercase the Host header, look it up in the map; if found, route to that backend. One line handles every current and future Data UI instance. The deploy script inserts it (idempotently) just above the existing `default_backend` line.

### 3. Per-instance backend drop-ins: `/etc/haproxy/conf.d/dataui-<name>.cfg`

    backend dataui-todos
        mode http
        option forwardfor
        option httpchk GET /health
        server dataui-todos 172.18.0.2:30303 check inter 2000 rise 2 fall 3

That points at the k3d node's IP and the instance's NodePort, with an active health check against the same `/health` endpoint the Kubernetes probes use. (`assign_backend_target` is fail-closed on the k3d-published loopback hop `127.0.0.1:<NodePort+1000>` — e.g. `127.0.0.1:31303` — since 2026-09-30: if the hop does not answer, the deploy dies rather than render a bridge-IP target that goes stale when docker reassigns node IPs.) The `conf.d` directory is enabled via `EXTRAOPTS` in `/etc/default/haproxy` (also a one-time, idempotent step).

On every deploy, the script: installs/updates the backend file, upserts the map entry, **validates the whole config** (`haproxy -c` across the main file and conf.d), and only then reloads. If validation fails, nothing is reloaded and the old routing keeps working.

Locally-run host profiles (`scripts/data-ui profile expose`) use the same machinery with a different backend name: `dataui-profile-<name>` points at `127.0.0.1:<HTTP_PORT>` on the host instead of a k3d NodePort (the model `:name` values `profile` and `profile-*` are reserved so the two can never collide). One domain, one backend: `profile expose` refuses a map line owned by a deployed instance, and a deploy refuses a map line owned by a profile exposure — neither stops the other side's pods; `delete` (undeploy) first, then `profile expose`. `profile unexpose` (and `profile delete`) remove the exposure.

One subtlety, learned in production (where else): `systemctl reload haproxy` re-execs the master process *with its original command line*. If `EXTRAOPTS` was just modified to add `-f /etc/haproxy/conf.d`, a reload will not pick that up: the running master has never heard of conf.d, and your shiny new backend 503s while the NodePort works perfectly. The script handles this: the deploy that *first enables* conf.d does a full `systemctl restart`; every subsequent deploy does the gentler `reload`.

### 4. The demo directory and the 404 page (`demo404`)

Hosts under `*.demo.data-ui.com` that the map does *not* know about (typos, retired demos) used to be redirected to data-ui.com — a 301 browsers cache forever, which stranded visitors after a rename. They now get a real 404 page that names the requested host and lists the demos that *are* running. The bare apex, `demo.data-ui.com`, serves the same list as a normal 200 page — the directory.

HAProxy has no CGI, so the page comes from a tiny local service, `demo-directory.service`: a stdlib-only Python HTTP server on `127.0.0.1:8484` (hardened: `DynamicUser`, `ProtectSystem=strict`), wired in as the host-owned `demo404` backend (`ops/demo404.cfg`; no `dataui-` prefix, so the profile/deploy tooling never touches it). Two `use_backend demo404` rules in the https frontend cover the apex and the unmapped-host fallthrough; everything routed by the map is unaffected.

The list can never go stale: the service re-reads `/etc/haproxy/data-ui.map` on **every request**, so `profile expose` / `unexpose` and deploys are reflected instantly, with no restart. Hosts listed in the `EXCLUDE` set at the top of the script (currently `chat`, which is infrastructure, not a demo) stay routed but are never listed.

It survives reboots on both sides: the unit is `enable`d (a `Wants` symlink into `multi-user.target`) with `Restart=on-failure`, and HAProxy loads `conf.d` — and with it `demo404.cfg` — at boot via the `EXTRAOPTS` line in `/etc/default/haproxy`. If the service is down anyway, unmapped hosts get a plain HAProxy 503 (backend down); mapped demos keep working.

Sources live in `ops/` (`demo-directory.py`, `demo-directory.service`, `demo404.cfg`); the installed copies are targets, never edited in place. Everything is managed by the `demo-directory` CLI (source: `ops/demo-directory`, installed to `/usr/local/bin/demo-directory`; checkout override via `DATA_UI_CHECKOUT`):

    # one-time: install the CLI itself, then everything else
    sudo install -m 755 ops/demo-directory \
         /usr/local/bin/demo-directory
    demo-directory install    # script + unit + HAProxy backend,
                              # enable --now, validate, reload
    demo-directory status     # enabled/active/health/demo list
    demo-directory start|stop

#### Making a change to the page

There are two copies of the script: the source (`ops/demo-directory.py` in the repo) and the installed target (`/opt/demo-directory/demo-directory.py`, the one systemd runs). Edit the repo copy, then push it live with one command:

    demo-directory update

It syntax-checks the script (refusing to install a broken file), installs it over the target, restarts the service (Python loaded the old code at startup), and health-checks the result. Never edit `/opt` directly — the next update would silently overwrite it.

Verification: the 404 page is served `no-store`, so a bogus host shows changes instantly (`curl -s https://no-such-demo.demo.data-ui.com/`); the 200 directory page at the apex caches in a browser for 60s. If the service refuses to come up, `systemctl status demo-directory` / `journalctl -u demo-directory` show the startup line.

## TLS: Certificates That Renew Themselves

All demo instances live under `*.demo.data-ui.com`, so a single wildcard certificate covers every app, present and future. Adding a new instance requires zero TLS work. That is the entire point.

### The moving parts

- **DNS:** A wildcard A record `*.demo.data-ui.com` points at the deploy host's public IP (Route 53). A small cron-driven script (`update-dns`) re-upserts the record if the host's IP changes, because residential ISPs consider a stable IP a premium feature.
- **Certificate:** Let's Encrypt, obtained with certbot's Route 53 plugin. Wildcards require the DNS-01 challenge: certbot proves domain control by creating a TXT record, which it can do because it holds an IAM access key for exactly one capability: editing records in hosted zones it has been granted, one policy per zone. (The IAM user, `certbot-evo-x2`, can do nothing else. Least privilege isn't paranoia; it's just manners.)
- **HAProxy:** the `:443` bind is `crt /etc/haproxy/certs/`, a *directory*, and nothing else. HAProxy loads every pem in it and uses SNI to pick the right certificate per hostname. New cert for a new domain family? Drop a pem in the directory, reload. No bind-line surgery. A client that sends no SNI gets a default pem instead of a name match, today the `demo.data-ui.com` one.

### One-time setup

`deploy/setup-tls.sh` does the whole dance idempotently: installs the IAM credentials for root (renewals run as root), installs the renewal hook, runs `certbot certonly --dns-route53` for `demo.data-ui.com` + `*.demo.data-ui.com`, builds the combined pem, patches the bind line, validates, reloads. Run it once per deploy host and forget it.

Note the wildcard covers `anything.demo.data-ui.com` but **not** the bare `demo.data-ui.com`; that's why the cert requests both names.

### Another domain family on the same host

Every lineage on the host renews through the same timer and the same hook, so a second domain family is one IAM policy and one script run, in three steps.

1. **IAM.** A managed policy scoped to the new domain's hosted zone, attached to `certbot-evo-x2` and shaped like `certbot-dns-route53-data-ui`: `ListHostedZones`, `GetChange`, and `ChangeResourceRecordSets` on that one zone's ARN. The script does not create it. The precedent is `certbot-dns-route53-sinistercode`, for the `sinistercode.com` zone (`Z2YP4EHL6JNPJV`).
2. **Issue and install.** `TLS_DOMAIN=<name> deploy/setup-tls.sh` runs the same dance for `<name>` and `*.<name>`: certbot issues the certificate, the hook drops `<name>.pem` into `/etc/haproxy/certs/`, and SNI starts picking it per hostname. With `TLS_DOMAIN` unset the script is the `demo.data-ui.com` run that a fresh host uses; prod-2 names each of its lineages explicitly (`TLS_LINEAGES` in `ops/prod-2-host.sh`).
3. **Retire what it replaces.** `TLS_RETIRE_CRT=<path>` takes that explicit `crt` off the `:443` bind once the new pem is on disk, and leaves the file in place. This is the switch: an explicit `crt` wins over a directory pem carrying the same names, so until this step every reload keeps serving the old certificate.

A dry run against Let's Encrypt staging proves the IAM grant end to end before the first real issuance. It makes the real Route 53 change and then discards the certificate:

    sudo certbot certonly --dns-route53 --dry-run -n -d <name> -d '*.<name>'

evo-x2 carries two lineages this way: `demo.data-ui.com` since June 2026 and `sinistercode.com` since December 2026. The second replaced a paid GlobeSSL wildcard for the same names that sat ahead of the directory on the bind and was due to expire January 4, 2027; `TLS_RETIRE_CRT` took it off the bind, and the timer now renews that name like any other.

### Renewal (the part where you do nothing)

The `certbot.timer` systemd unit fires twice a day. When the cert is within 30 days of expiry, certbot renews it via DNS-01 and then runs the deploy hook installed at `/etc/letsencrypt/renewal-hooks/deploy/haproxy-pem.sh` (source: `deploy/letsencrypt-haproxy-hook.sh`), which:

1. concatenates `fullchain.pem` + `privkey.pem` into `/etc/haproxy/certs/<lineage>.pem` (HAProxy wants one file; written atomically via a `.new` + `mv`, mode 600),
2. reloads HAProxy.

To rehearse the whole thing without touching the real certificate:

    sudo certbot renew --dry-run

If that passes, future-you has nothing to do, ever. Past-you already did it.

## Docker Credentials: Headless Deploys

Deploys are triggered two ways: from a shell (interactive, you are present) and by the **Deploy button** on Model Bank, which runs the deploy script from inside the app's process — a headless systemd context with nobody watching. The second way must never depend on a human answering a prompt. One of the two prompt traps was fixed with the NOPASSWD sudoers rule for HAProxy; the other is Docker's credential helper, and it bites quietly:

`~/.docker/config.json` says `"credsStore": "pass"`, so every registry operation — including the anonymous-looking pulls of `node:22-slim` and `ubuntu` inside `docker build` — consults `docker-credential-pass`, which decrypts `~/.password-store` with the user's GPG key. If gpg-agent's cache is cold, gpg pops a **pinentry dialog on the host desktop** and waits. Nobody answers (it's a guest's deploy; the dialog isn't even on their screen), the helper times out or gets a wrong passphrase, and the build dies with:

    getting credentials - err: exit status 1, out: `exit status 2:
    gpg: public key decryption failed: Bad passphrase
    gpg: decryption failed: Bad passphrase`
    ERROR: Docker build failed.

A wrong passphrase in that dialog — typed in haste at the desktop — produces exactly this. A *correct* one only buys you gpg-agent's cache TTL; the next guest, hours later, hangs again.

### The fix on this host (done, 2026-09-30)

The password store now encrypts to a **dedicated passphrase-less GPG key**. Decryption never prompts, so credential lookups work in any context — cold boot, systemd, ssh, cron. The tradeoff: the store's contents are readable by anyone who can read `~/.password-store` (file permissions, not cryptography, protect them). That's acceptable here because the store holds nothing but the Docker Hub token; the protecting passphrase was guarding nearly nothing, while the prompt was breaking guest deploys entirely.

What was done:

    # dedicated no-passphrase key (encryption subkey, never expires)
    gpg --batch --passphrase '' --quick-generate-key \
        "data-ui-docker-creds (pass store, no passphrase)" default default never
    FPR=$(gpg --list-secret-keys --with-colons "data-ui-docker-creds" \
          | awk -F: '/^fpr:/ {print $10; exit}')
    gpg --batch --passphrase '' --quick-add-key "$FPR" default encr never

    # two stale artifacts of an old docker login (index.docker.io/v1/
    # access-token and refresh-token subpaths) — the helper only needs
    # the plain index.docker.io/v1/ entry
    pass rm -f 'docker-credential-helpers/<b64>/macnod'   # x2, the stale ones

    # re-encrypt the store (prompts once for the old key's passphrase)
    pass init "$FPR"

If the one-time pinentry times out during `pass init` (nobody at the keyboard), just re-run it — the .gpg-id is already updated and each retry re-encrypts what remains.

### The check (run after any credential change)

    # must print JSON, no dialog, no delay — even right after
    # gpgconf --kill gpg-agent (i.e. with nothing cached)
    gpgconf --kill gpg-agent
    echo "https://index.docker.io/v1/" | docker-credential-pass get

That kills gpg-agent first on purpose: a warm cache can mask a broken setup, which is exactly how the first button deploys passed and a later guest deploy failed.

### Notes for the future

- A `docker login` on this host stores the token into the `pass` store under the same no-passphrase key — nothing to redo after a re-login.
- Prefer a **read-only, non-expiring** Docker Hub access token: the deploy pipeline only ever pulls public base images; authenticated pulls just rate-limit better. When such a token does expire, the failure mode is a 401-and-anonymous-fallback, not a prompt — still no dialogs.
- A deploy running under some *other* user would read that user's `~/.docker/config.json`, not this one; every host that runs button deploys needs the same treatment (or a bare config with no `credsStore` at all, which is the anonymous-pull alternative and works fine for public images).

## Deploying From Another Machine

You don't have to be on the deploy host. If `hostname` doesn't match `$DEPLOY_HOST` (default `evo-x2`), the script becomes a **thin forwarder** — nothing more:

1. it validates its arguments (the same fail-fast grammar as a local deploy),
2. optionally snapshots + SHA-256-checks a `MODEL_FILE`, transfers it non-interactively to a fresh mode-700 host temp directory *outside both checkouts*, and verifies type, size, and hash there (a host-side trap cleans the temp directory; cleanup after a network partition is best-effort),
3. ssh-es to the deploy host (`-t`, so sudo and delete confirmations can prompt) and runs a host-side launcher: `/data/data-ui/repos/production/scripts/data-ui` if it exists and is executable, otherwise `$DEPLOY_BOOTSTRAP_CHECKOUT/scripts/data-ui`. A missing launcher fails before any mutation.

The caller never selects a local production clone, never inspects or clean-checks its own repo, and never derives a SHA, writes facts or tags, pushes, or queries `origin` — including under `DRY_RUN=1`. The host-side outer deploy then does everything a local invocation does. After first bootstrap, the bootstrap checkout is never consulted; its dirt and branch are never inspected.

The whole remote command travels as one `bash -c <quoted>` argument through exactly one reparse, and only an environment allowlist is forwarded (`DRY_RUN`, `FORCE`, checkout/state/source overrides, cluster configuration) — never secrets on a command line.

### One host, for now

Staging and production must name the same host (`STAGING_HOST` == `DEPLOY_HOST`; a differing pair is rejected before any lockfile, Git, npm, SSH, or systemd mutation). This is load-bearing, not a simplification: `get-deployed-admin-password` is a plain local read of `$DATA_UI_STATE/deploy/<name>/secrets.env` written by the deploy on the deploy host, so Model Bank's `deploy-model-record-secret` works only on one machine; profile HAProxy operations are host-local too. Splitting the hosts (including remote secret retrieval) is a separate item.

The second production site does not split them: prod-2 is production-only (`staging`, `demo`, `e-demo`, and `profile` verbs are refused there outright), so `STAGING_HOST == DEPLOY_HOST == evo-x2` continues to hold for everything staging-shaped. See [Two Production Sites](#two-production-sites).

## Two Production Sites

Production runs on two sites, partitioned by app sensitivity. **evo-x2** (the home machine) keeps staging, demos, Model Bank, the Deploy button, and the less-sensitive production apps. **prod-2** (a single EC2 instance, `t4g.xlarge`, Ubuntu 26.04 arm64, us-east-1) hosts the sensitive apps — Backlog first, then SceneBook — so a power outage at home can no longer take the paying customer's app dark. Every app instance is owned by exactly one site; there is no active/active (no transactions today). Moving an app is a one-way migration: snapshot-replicate → restore → swing DNS.

- **The site marker** `/data/data-ui/site` (one line, `^[a-z][a-z0-9-]*$`) is a host's identity. With it, `local_site` decides deploy/delete/cutover locality and `apply_site_defaults` arms the site's settings; without it the hostname decides and the behavior is exactly the old single-site one. The marker is never written by a verb: `ops/prod-2-host.sh post-image` writes prod-2's, evo-x2's is stamped by hand.
- **Site settings** (all `:=` defaults — the environment wins): prod-2 sets `DEPLOY_HOST=prod-2`, `K3D_CLUSTER=prod-2`, `DATA_UI_PUBLIC_URL=https://github.com/macnod/data-ui.git` (anonymous HTTPS — no GitHub credential on prod-2), `IMAGE_REGISTRY=232168665831.dkr.ecr.us-east-1.amazonaws.com`, `SITE_DNS_MODE=explicit`, `SITE_DNS_ZONE_ID=Z0152779JVWMFEK6RAKU`, `SITE_STATE_URI=s3://data-ui-backups-232168665831/prod-2/site`, `SITE_PRODUCTION_ONLY=1`. evo-x2 (stamped) sets `SITE_WILDCARD_ZONE=demo.data-ui.com`. Deploys run over SSH from anywhere via the existing thin forwarder: `DEPLOY_HOST=prod-2 scripts/data-ui deploy <app>`.
- **The forwarder forwards only what the operator set.** An allowlisted variable crosses the SSH boundary only when its name was present in the entry environment — values the script defaulted itself (site defaults, deploy-environment exports) stay local, so the remote site's own defaults win there. `REBUILD` and `MOVE` are forwarded.
- **prod-2 is production-only.** `staging`, `demo`, `e-demo`, and `profile` verbs (and every staging-routable shape: `stg:` snapshot addresses, named `repl`/`db`, and a `psql` naming a profile, `stg:` or `itm:`) die at the public boundary with "this site is production-only" — before any routing, mutation, or stub call. `profile install-model` is exempt (it never routes). A `psql` target that is `prd:<instance>` or `<site>:prd:<instance>` passes, as a `prd:` restore does: a session on a deployed app is that site's own work ([cli.md](cli.md#psql)), and from evo-x2 `scripts/data-ui psql prod-2:prd:<instance>` reaches an app here; `psql evo-x2:prd:<instance>` is refused there by the site rule below. `deploy-from-modelbank` is refused there too: it reads Model Bank's rows, and Model Bank lives on evo-x2. A Model Bank row reaches prod-2 by running it on evo-x2 with `--site prod-2` (`scripts/data-ui deploy-from-modelbank <row-name> --site prod-2`), which forwards over the same SSH/scp handoff as `DEPLOY_HOST=prod-2 MODEL_FILE=... scripts/data-ui deploy <name>`; unpublished, the app still needs `cutover` on prod-2.
- **A prod-2 deploy reaches Model Bank at its public address.** Model Bank lives on evo-x2, so the row write a deploy of a canonical model makes (step 10) goes from prod-2 to the public HTTPS address named in `MODELBANK_SYNC_URL` in the credentials file; on evo-x2 the same step speaks to Model Bank's loopback port.
- **Snapshot pools cross sites by a `<site>:` prefix.** `snapshot list prod-2:`, `snapshot save prod-2:<name> <address>` and `snapshot copy` with a prefix on either name reach another site's pool over its ssh Host alias: the site's own production clone runs the remote half, and the site's marker is read back before anything moves, so a stale alias can never copy to the wrong site. The transport is scp plus a size and sha256 check per file, staged to temp names and committed onto the slot names once every file verified; `restore` and `drop` stay site-local, and the copy prints the restore line ([snapshots.md](snapshots.md#copying-a-snapshot)). **The site rule:** a production-only site exchanges pools only with other production-only sites — on prod-2 any operand naming `evo-x2:` is refused at the boundary; from evo-x2 both directions with prod-2 work; and prod-2 pulling evo-x2's data stays on the S3 `recover` path. Until the change reaches a site's production clone (with its next deploy), a cross-site verb stops at `did not answer the site protocol` and nothing is written.
- **Registry semantics on prod-2** are in step 7 above: hit → no compile, no build, import only; miss → build + best-effort push; `REBUILD=1` → login, build, push over the same content tag. The registry is a cache for deploys and the fast path for a rebirth — never a deploy gate.
- **DNS is explicit on prod-2.** App names keep `<app>.demo.data-ui.com`; per-app A records (TTL 300) shadow the wildcard, and the wildcard itself is never touched. `deploy` never touches DNS there — **`scripts/data-ui cutover <model>`** publishes: pinned health → A record UPSERT (`ops/prod-2-dns.sh`) → INSYNC → pinned health again → the manifest row last, so the record only ever asserts a verified publication. Idempotent; a half-finished cutover is detectable (deploy's closing summary reads the live A record via an exact type-A lookup and prints *published* / *published but unrecorded — run cutover to converge* / *unpublished* / *publication unknown*). `delete` removes the A record only when it holds this site's address, using every domain the manifest rows and `release.json` name together. A model may also live at the zone apex, `data-ui.com` (the Data UI website, decided 2026-12-15): `add-app <name> data-ui.com` grants its A record and `ops/prod-2-dns.sh` manages that record like any app's, since the zone `SITE_DNS_ZONE_ID` names is `data-ui.com` itself. The script writes A records only and never deletes a record it did not write: an apex inherited from another host keeps its AAAA record set (`data-ui.com` carried GitHub Pages' four), and browsers try AAAA addresses before the A record — remove them by hand before or at the first publication, as one change repeating every value, and check that `dig +short AAAA data-ui.com @1.1.1.1` prints nothing. Nothing re-adds them.
- **The wrong-site guard** (evo-x2, wildcard sites): a bare `deploy backlog` on evo-x2 after the moves would build a zombie there and report success — the home router answers every name in the zone with evo-x2's LAN address, so the public-domain gate always tests evo-x2 itself. The guard asks a public resolver (`dig @1.1.1.1`) whether the domain's public answer differs from the wildcard's; when it does, the deploy dies with the corrected command (`DEPLOY_HOST=<site> scripts/data-ui deploy <name>`). `MOVE=1` overrides and pins gate 2 to loopback.
- **Health gate 2 is pinned** on prod-2 to the site's own address (`--resolve <domain>:443:<public ip>`), proving this host, its certificate, and its security group during a move, in steady state, and on a temporary IP during a rebirth. `SITE_HEALTH_IP=127.0.0.1` pins past a hairpin failure.
- **TLS on prod-2** is one lineage per domain family — `demo.data-ui.com` + `*.demo.data-ui.com` (the apps) and `data-ui.com` + `*.data-ui.com` (the zone apex) — each from `deploy/setup-tls.sh` with `TLS_AWS_AUTH=instance-role` (no IAM user, no credentials file); the instance role may change only the two DNS-01 TXT names, `_acme-challenge.demo.data-ui.com` and `_acme-challenge.data-ui.com` (`WildcardDns01Only` in the role's `site` policy — `ops/prod-2-aws.sh site-policy` re-applies it to the standing role, `foundation` being otherwise its only writer). The lineages live on `/data` (`/etc/letsencrypt` → `/data/letsencrypt`), so an adopted volume needs no issuance, and `post-image` runs the script once per name in `TLS_LINEAGES` (`ops/prod-2-host.sh`): an adopted lineage is kept and only its pem rebuilt on the new root volume; the fresh lane issues each. A new domain family is one name in that list and one TXT grant in the `site` policy, held together by `tests/scripts/checkout-tests.sh`. Do not loop fresh-lane drills: Let's Encrypt allows five certificates per exact name set per week, shared with evo-x2's renewals.
- **Host state on S3.** Every successful prod-2 deploy writes `release.json` (image reference, full SHA, model hash, source, and the render facts) to deploy state and `${SITE_STATE_URI}/releases/<app>.json`; `cutover` upserts and `delete` removes rows in the per-site manifest (`$DATA_UI_STATE/ops/prod-manifest.jsonl`, mirrored to `${SITE_STATE_URI}/prod-manifest.jsonl`; rows keyed by model + site + domain). The manifest is the rebirth's inventory — S3 backup prefixes never resurrect an app. A missing local manifest is re-materialized from S3 on read.
- **The failure ladder** (a dead or untrusted prod-2): 0. reboot/stop-start (volumes and Elastic IP survive); 1. **adopt** the data volume (RPO 0): `ops/prod-2-aws.sh replace --adopt-data` → `post-image adopt` → `scripts/data-ui rebirth --adopt-data` → verify → `publish-eip`; 2. **snapshot** (RPO ≤ 1 h): `replace --from-snapshot`; 3. **S3** (database ≤ 30 min / 1 h; SceneBook photos ≤ 24 h): `replace --fresh-data` → `rebirth --fresh-data`. In every lane the old instance is fenced (stopped and retagged; a `shutting-down` straggler is waited out; more than one live match fails explicitly), the Elastic IP moves last, DNS never changes, and the retired resources are kept until Donnie approves `retire`.
- **`scripts/data-ui rebirth --adopt-data|--fresh-data`** redeploys every manifest app from its **recorded release image** (`DEPLOY_RECORDED_RELEASE=1`: pull-or-die, no compile/build/tag; the record's model hash is checked against the checkout first — a mismatch dies; a full-SHA mismatch proceeds with a warning). `--fresh-data` also materializes the S3 manifest locally and restores each app's freshest complete backup set (`~/bin/<app>-backup recover` prints the order; the restore runs inside a per-app child envelope so the supervisor survives failures). A populated destination files tree dies demanding `REBIRTH_ALLOW_POPULATED_FILES=1`. `REBIRTH_APPS="a b"` overrides the inventory; `REBIRTH_ALLOW_BUILD=1` builds at HEAD instead. Rebirth never touches DNS or manifest rows. Every restore runs the automatic post-restore orphan sweep: a NOT-SAFE verdict on the **final** restore of the printed set halts the rebirth there with the healing pointer in hand (the app is up — stop-the-line for the report, not an outage; retry after healing with `snapshot sweep-orphans prd:<app>`); an **earlier** restore's verdict only warns (`SWEEP_VERDICT_FATAL=0` set per iteration, only inside the rebirth loop) so the sequence reaches the fresher data first. That warning rule is the rebirth loop's alone — never generalize it to hand-run restore sequences.
- **The golden AMI** is baked from a clean builder (`ops/prod-2-aws.sh bake`; `ops/prod-2-host.sh base`): OS packages, Docker, k3d (checksum-verified), kubectl, HAProxy baseline (`ops/prod-2-haproxy.cfg`), certbot, Roswell + the SBCL/Quicklisp world, on the Quicklisp dist the Dockerfile pins, parsed from the Dockerfile, the macnod user (fixed UID 1500), the sudoers rule, the fstab label line, pre-pulled base images, and the Docker drop-ins (`LimitNOFILE`, and `RequiresMountsFor=/data` — the cluster never starts on an unmounted `/data`). No cluster, no credentials, no data. Re-bake on host-setup changes and at least every 90 days; a re-baked AMI earns `Validated=true` only by passing the scratch restore drill.
- **Hourly EBS snapshots** of the data volume (DLM, retain 48) cover database, photos, deploy state, and the TLS lineage together. **S3 lifecycle** rules were cloned from the `evo-x2/` prefixes onto `prod-2/` once, when the site was built (a merge, never a replace), plus a 90-day noncurrent expiry under `prod-2/site/`. The rules live in the bucket, not on the host: replacing the host needs nothing, and a new app's rules are added by hand, as Blog's and Business's were. The verb that did the clone is gone from `ops/prod-2-aws.sh` (2026-12-23): it refused to run twice and had nothing left to do. **Backups** run from prod-2 under the `prod-2/` prefix with the same scripts and timers (`~/bin/<app>-backup start`); `RESTORE_SITE=evo-x2` reads the source site during a move.
- **The prune timer** (`ops/prod-2-prune.timer`, daily 09:40 UTC) clears BuildKit cache and every unused deploy image on the host and in the k3d node, under the deploy lock.
- **The budget** is a tag-filtered $200/month cost budget (`Project=data-ui-prod-2`), e-mail at $150 and $200 actual (`ops/prod-2-aws.sh budget`; never an automatic stop).
- **Appendix A** — the complete AWS creation sequence (VPC through budget) is `ops/prod-2-aws.sh`: `foundation`, `bake`, `launch [--fresh-data|--adopt-data|--from-snapshot] [--az AZ] [--scratch]`, `publish-eip`, `snapshots-policy`, `budget`, `replace`, `ssh-allow`, `add-app <name> <domain>`, `site-policy`, `retire <instance-id>`. It requires an administrator `AWS_PROFILE` on the control host; every lookup is by tag, every returned scalar is checked, and nothing depends on evo-x2 surviving. `publish-eip` **replaces** the `~/.ssh/config` stanza for the `prod-2` alias instead of appending one (it used to append on every run, and ssh honors the first stanza that matches, so after an address change a newer stanza was silently ignored); stanzas left by older runs go by hand — `grep -c '^Host prod-2' ~/.ssh/config` should say 1 — or with the next `publish-eip`. **Adding an app to prod-2** starts with [`add-app` for either a public or a private model](#deploying-to-prod-2), followed by the smoke lifecycle.
- **SSH from the home /32 only**; when the home IP changes, `ops/prod-2-aws.sh ssh-allow` from any machine with the administrator profile re-points the rule (the forwarder's ssh timing out is the symptom).

### The move runbook (per app; E = evo-x2, P = prod-2)

1. **Deploy, unpublished:** `DEPLOY_HOST=prod-2 scripts/data-ui deploy <app>` (from evo-x2; DNS still answers from evo-x2).
2. **Trial restore, no downtime:** on prod-2 `RESTORE_SITE=evo-x2 ~/bin/<app>-backup recover`, then `snapshot restore <name> prd:<app>` per printed name; verify row counts, the files tree, an admin login, and pinned health. Each per-name `snapshot restore` is its own process and the sweep is automatic: a NOT-SAFE verdict exits 1 *after* the "Restored snapshot" line — the restore itself did not roll back, the database is the dump, and the prerestore slot still holds the destination's previous state (restoring that slot is the deliberate undo if the operator wants it); the operator heals per the sweep's report or judges, and a multi-name trial continues by running the next printed name. "Earlier restores only warn" is the rebirth loop's rule and only its rule — never this runbook's.
3. **Stop the source timers** (E): `~/bin/<app>-backup stop`.
4. **Fence — downtime starts** (E): scale the app to 0 and wait for the pod to go (`kubectl -n dataui-<app> scale deploy/dataui-<app> --replicas=0; kubectl -n dataui-<app> wait --for=delete pod -l app=dataui-<app> --timeout=120s`). PostgreSQL stays up; `snapshot save` works against a scaled-down app.
5. **Final backup** (E): `~/bin/<app>-backup run` (SceneBook: `run daily`); confirm the triple in S3.
6. **Final restore** (P): as step 2 (per-name `snapshot restore`, automatic sweep, NOT-SAFE verdicts fatal per name); row counts must now equal the fenced source.
7. **Cutover — downtime ends as resolvers converge (≤ 300 s)** (P): `scripts/data-ui cutover <app>`.
8. **Verify the public view** (E): `dig +short A <domain> @1.1.1.1` shows the Elastic IP; `curl -fsS --resolve <domain>:443:<EIP> https://<domain>/health`; a login from outside the home network.
9. **Teach the home LAN**: a per-name router override (`<domain>` → the Elastic IP) and, immediately, the same line in evo-x2's `/etc/hosts` — the home LAN's split-horizon DNS otherwise keeps resolving the name to evo-x2 (the agents' `backlog` wrapper depends on this step).
10. **Backups on the new site** (P): `~/bin/<app>-backup start` plus one `run`; verify fresh objects under `prod-2/<app>/`.
11. **Retire the source** (E): `scripts/data-ui delete <app>` (the farewell snapshot `prd-<app>-last` stays in evo-x2's pool).

Before step 7 nothing is public and everything can be put back; after step 7 never un-fence evo-x2 — fix forward on prod-2, or reverse deliberately.

### Troubleshooting (two-site)

- **The forwarder's ssh times out** — the home IP changed; `ops/prod-2-aws.sh ssh-allow`. A cross-site snapshot verb says the same thing as `Cannot reach '<site>' via ssh`.
- **A cross-site snapshot verb says the site `did not answer the site protocol`** — that site's production clone predates the `<site>:` prefix verbs; deploy once (`DEPLOY_HOST=prod-2 scripts/data-ui deploy <app>`) and retry. `Site '<site>' is '<other>' (its own marker)` is a stale ssh alias: the alias points at a host whose marker names another site, and the verb refuses rather than copy to the wrong one.
- **An app is unreachable publicly but healthy pinned** — check the closing summary's publication verdict; `cutover` (or its re-run) is usually the missing step.
- **A deploy on prod-2 ends "registry miss"** — the build will run and push; if the push also failed, the next rebirth of that app may have to build (`REBUILD=1` repairs the cache).
- **A bare deploy on evo-x2 dies "served by another site"** — that is the wrong-site guard working; deploy with `DEPLOY_HOST=prod-2` (or `MOVE=1` for a deliberate move back).
- **The apex, or any extra domain family, serves the wrong certificate after a rebuilt host** — its pem is missing from `/etc/haproxy/certs/`. On the host, from the production clone: `TLS_DOMAIN=<lineage> TLS_AWS_AUTH=instance-role deploy/setup-tls.sh`. It keeps happening on every rebuild until the lineage is in `TLS_LINEAGES` (`ops/prod-2-host.sh`) on `public/master`.

### Legacy VIP identity migration

`deploy-bootstrap` (beyond creating/validating the production clone) also migrates legacy VIP identities: it inventories `models/local/*.lisp` in every checkout production historically deployed from (the bootstrap/development checkout, plus any existing production clone), cross-checks them against live `dataui-*` namespaces, and copies each file bytes-intact (SHA-256 verified) to the production clone's `models/local/<declared-name>.lisp` under the production lock. It refuses to overwrite a different destination file, rejects malformed names, declared-name mismatches, conflicting duplicates, and symlink sources for operator resolution, and never modifies the legacy checkout. An empty inventory is printed and is fine. An instance whose identity cannot be inventoried requires `MODEL_FILE=<archived model file> scripts/data-ui delete NAME`.

Configuration knobs (environment variables, all with defaults):

| Variable          | Default                          | Meaning                       |
|-------------------|----------------------------------|-------------------------------|
| `DEPLOY_HOST`     | `evo-x2` (the site marker on a stamped host defaults it to that site) | ssh destination & site identity (production) |
| `STAGING_HOST`    | `evo-x2`                         | staging host (must equal `DEPLOY_HOST`) |
| `DEPLOY_CHECKOUT` | `/data/data-ui/repos/production` | production clone              |
| `STAGING_CHECKOUT`| `/data/data-ui/repos/staging`    | staging clone                 |
| `DEPLOY_BOOTSTRAP_CHECKOUT` | `~/common-lisp/data-ui`  | last-resort launcher on a host with no production clone |
| `CHECKOUT_LOCK_ROOT` | `/data/data-ui/repos`         | deploy/staging lock directory |
| `DATA_UI_PUBLIC_URL` / `DATA_UI_PRIVATE_URL` | canonical GitHub URLs | clone URLs (prod-2's site default is the anonymous HTTPS URL) |
| `DEPLOY_STATE_DIR`| `/data/data-ui/deploy`           | state directory               |
| `DATA_UI_STATE`   | `/data/data-ui`                  | root for deploy state (and the site marker, `<root>/site`) |
| `MODEL_FILE`      | (unset)                          | explicit model file (VIP deploys and delete identity) |
| `K3D_CLUSTER`     | `evo-x2` (site default on prod-2: `prod-2`) | k3d cluster name |
| `IMAGE_REGISTRY`  | (unset; site default on prod-2: the ECR registry) | registry cache for deploy images |
| `REBUILD`         | (unset)                          | `1` skips the registry probe, builds, and pushes over the same content tag |
| `MOVE`            | (unset)                          | `1` overrides the wrong-site guard and pins gate 2 to loopback |
| `SITE_DNS_MODE`   | `wildcard` (site default on prod-2: `explicit`) | how publication works on this site |
| `SITE_DNS_ZONE_ID`| (unset; prod-2: `Z0152779JVWMFEK6RAKU`) | Route 53 hosted zone for per-app records (the `data-ui.com` zone) |
| `SITE_WILDCARD_ZONE` | (unset; stamped evo-x2: `demo.data-ui.com`) | arms the wrong-site guard |
| `SITE_STATE_URI`  | (unset; prod-2: `s3://data-ui-backups-232168665831/prod-2/site`) | S3 prefix for release records and the manifest |
| `SITE_PRODUCTION_ONLY` | (unset; prod-2: `1`)          | refuse staging/demo/profile verbs outright |
| `SITE_PUBLIC_IP` / `SITE_HEALTH_IP` | (unset; IMDSv2 on prod-2) | pin the site's address / the health gates |
| `DEPLOY_RECORDED_RELEASE` | (unset)                | `1` = redeploy the recorded image (the rebirth path) |
| `REBIRTH_APPS` / `REBIRTH_ALLOW_BUILD` / `REBIRTH_ALLOW_POPULATED_FILES` | (unset) | rebirth overrides (see Two Production Sites) |
| `DRY_RUN`         | (unset)                          | see Dry Runs                  |
| `STAGING_HEALTH_TIMEOUT` | `300`                     | per-profile restart gate deadline (seconds) |
| `MODELBANK_DRAIN_TIMEOUT` | `600`                    | Model Bank drain deadline (seconds) |

## Selection, Locks, and Rollback

- **Clean means clean.** Selection requires `git status --porcelain --untracked-files=all` to be empty in the production clone (ignored files like `web/dist`, `web/node_modules`, and `models/local/` are fine). A dirty clone aborts with no build, no `git clean`, no `reset --hard`, no auto-stash, and no force — including under `DRY_RUN` and `MODEL_FILE`. A local branch that is ahead, diverged, or whose upstream rewound aborts (the fast-forward merge exits 0 even when the local branch is ahead, so a post-merge recheck of branch, upstream, and HEAD is the gate).
- **One lock per role.** `production.lock` (deploy, delete, the production half of staging update and activation) and `staging.lock` live under `$CHECKOUT_LOCK_ROOT`. A deploy holds the production lock across selection, compile, build, rollout, both health gates, and promotion; `DRY_RUN=1` takes it like a real deploy (the compile database on port 5446 is one global resource, and the lock serializes a developer's dry run against a Model Bank worker's deploy). The lock is a `flock` on a descriptor that is inherited across the production re-exec; it is released when the last descriptor closes.
- **Rollback is a revert.** Application-code rollback means a revert commit on the same upstream that supplied the bad release, published there, followed by a normal update/deploy. Never select an older SHA or tag, force checkout, or reset a shared deployment checkout. Local annotated deploy tags are diagnostics only.

## The Build Context: a Curated Archive

The Docker context is never the raw checkout (`Dockerfile` uses `COPY .`, and ignored stale VIP models under `models/local/` would ride into canonical images). Instead the inner deploy builds a fresh restrictive temp directory populated by `git archive <full SHA>`:

- Any `models/local` path in the archive listing aborts the build — the tracked root `.dockerignore` exists and rides along in the archive, but it never excluded `models/local/`; it is not isolation.
- A VIP deploy (Model Bank's Deploy button) creates `models/local/` *in the context*, copies the immutable handoff candidate there as `models/local/<name>.lisp`, SHA-256-checks it against the snapshot the outer arm took, and asserts the archived canonical `models/<name>.lisp` is absent; a canonical deploy asserts no `models/local/` path exists in the context.

## VIP Deploys: Handoff, Promotion, Recovery

A VIP deploy's model text crosses as *data*: the Model Bank worker writes a unique file `models/local/deploy-incoming/<token>.lisp` in its staging checkout (exclusive create; no worker ever mutates another's input), and the outer deploy snapshots and validates it (regular file, ≤1 MiB, no symlinks, SHA-256) *before* any Git or network mutation, then installs its own candidate at the same relative path in the production checkout — under the production lock, the only writer. The inner arm compiles, builds, and rolls out from that candidate.

**From the CLI**, `scripts/data-ui deploy-from-modelbank <row-name> [--site evo-x2|prod-2] [--from REMOTE/BRANCH]` (run on evo-x2) is the same handoff with a Model Bank row as its source: it reads the row's `:model` text straight from Model Bank's database (read-only), stages it as the `MODEL_FILE`, and runs the ordinary deploy path — every rule below applies unchanged. The deploy operand is the `:name` the model declares, not the row's name; with `--site prod-2` the staged file crosses to prod-2 through the forwarder's SSH/scp handoff. Details in [docs/cli.md](cli.md).

- **Collision refusal.** If `models/<cli-name>.lisp` exists in the selected revision, the deploy is refused right after selection and before compilation: `resolve-model-path` prefers the canonical file, so the image would silently run it instead of the VIP model. Never delete or overwrite the canonical file to make a VIP deploy fit.
- **Adoption.** When a VIP-deployed name later gains a canonical file upstream, the next bare `deploy <name>` is canonical and succeeds; a VIP re-deploy of that name is refused, naming the upstream canonical file as the reason; and the canonical promotion removes the now-stale stable `models/local/<name>.lisp`, reporting the removal, so a bare `delete` resolves the canonical identity.
- **Promotion.** Only after image import, rollout, `update_haproxy`, and **both** production health gates (the NodePort `/health` gate and the public-domain `/health` gate) does a VIP deploy rename its candidate onto the stable `models/local/<name>.lisp`; workers never write the stable copy. Failures and dry runs leave any prior stable copy byte-identical.
- **Recovery records.** A failure *before* `apply_manifests` removes the candidate. A failure *after* `apply_manifests` begins preserves it as `$DEPLOY_STATE_DIR/<name>/recovery/<SHA>-<token>.lisp` (mode 600) and prints `MODEL_FILE=<recovery path> scripts/data-ui delete <name>` — a failed `:domain` change may have left a route only the record describes. Only an operator removes recovery records; a later successful deploy prints any it finds but never deletes them.
- **Leftovers.** Right after acquiring the lock, every deploy/delete moves any file already sitting in production's `deploy-incoming/` (bytes intact) to `$DEPLOY_STATE_DIR/orphaned-candidates/<UTC timestamp>-<basename>` — it may be the only identity of an instance a killed deploy rolled out.

## Dry Runs

    DRY_RUN=1 scripts/data-ui deploy todos

A dry run is **not side-effect-free**: it still fetches and fast-forwards the production checkout, compiles the model through the throwaway database, and writes deploy state (manifests, `ports.lock`, secrets cache). It skips tagging, image build, and cluster mutation, and never waives cleanliness or source verification. With a handoff it runs the same validation path and its exit trap removes the temporary candidate, so `models/local/deploy-incoming/` ends byte-identical and nothing is promoted.

## Connecting a REPL to the Live App

If the model was deployed with `:repl t`, the container runs a Swank server on port 4005, reachable *only* through Kubernetes port forwarding (it is never exposed via Service, NodePort, or HAProxy). From a workstation (never on a production-only host such as `prod-2`), use the `swank` verbs (see [cli.md](cli.md#swank)):

    scripts/data-ui swank start evo-x2 todos            # one-hop on evo-x2, default port 4005
    scripts/data-ui swank start prod-2 backlog 4006     # two-hop over ssh (requires a prod-2 ssh Host alias)
    scripts/data-ui swank list                          # inspect local and remote unit states
    scripts/data-ui swank stop prod-2 backlog           # tear down local and remote units

`swank start` pre-flights deployment existence, `SWANK_PORT` (`:repl t`), and port availability on both ends, manages the `kubectl port-forward` and (for remote sites) `ssh -N -L` hops as systemd user units (`Restart=on-failure`, started not enabled), and prints the Emacs connect line (`M-x slime-connect RET 127.0.0.1 RET <port>`). For a manual fallback on the deploy host itself:

    kubectl -n dataui-todos port-forward deploy/dataui-todos 4005:4005

Then in Emacs: `M-x slime-connect RET localhost RET 4005`, and you have a live REPL inside the running production container. Inspect the compiled model, poke RBAC state, debug a hook: the full Lisp experience against the deployed instance. With great power, et cetera: this is the expert-tier escape hatch, and production models should ship `:repl nil`.

## Troubleshooting

### A diagnostic ladder

Work from the inside out; each rung isolates one layer:

    # 1. Are the pods up?
    kubectl -n dataui-todos get pods

    # 2. Does the app answer inside the cluster? (NodePort, bypasses HAProxy)
    curl http://<node-ip>:30303/health        # expect: OK

    # 3. Does HAProxy route it? (full path: TLS, map, backend)
    curl https://todo.demo.data-ui.com/health # expect: OK

    # 4. Does login work? (POST the real admin password; see Secrets)
    curl -s -X POST https://todo.demo.data-ui.com/api/login \
      -H 'Content-Type: application/json' \
      -d '{"username":"admin","password":"<see Secrets section>"}'

    # 5. Login still 401s? Read the Secrets section again — a deploy
    #    never rewrites admin credentials, so the password is exactly
    #    what the cluster Secret says.

If (2) works and (3) doesn't, it's HAProxy: check `/etc/haproxy/data-ui.map` for the domain, `/etc/haproxy/conf.d/` for the backend file, and remember the reload-vs-restart subtlety above.

### Reading the app logs

    kubectl -n dataui-todos logs deploy/dataui-todos            # current
    kubectl -n dataui-todos logs deploy/dataui-todos --previous # last crash

`scripts/data-ui logs` reads these through one verb, from whichever checkout you stand in: `scripts/data-ui logs prd:todos --previous` on the deploy host, `scripts/data-ui logs prod-2:prd:backlog --tail=200` for an app on another site (it knows the namespace, the deployment and the app container, relays over ssh, and asks nothing), and the same grammar for a host profile's, a staging app's or a backlog item's log, which are journald's, not kubectl's ([logs](cli.md#logs)). The bare `kubectl` lines above are what it runs.
The app logs structured JSON lines. A crash prints a full backtrace and exits (`--disable-debugger`), so the evidence is always in `--previous`.

Each entry is one JSON object: `timestamp`, `severity` (`debug`, `info`, `warn` or `error`) and `message`, the logged plist — `in` names the function, and an access line (`in` `acceptor-log-access`, `type` `access`) carries the method, the `uri` and the `status`. What reaches the log depends on `LOG_SEVERITY` ([Environments](#log_severity-log-severity)): production starts at `INFO`, a host profile at what its `profile.env` says (`INFO` as `profile create` writes it), the development REPL and the test runner at `DEBUG`, and an item's app at its `run/profile.env` value. At `INFO` and above a line carries no credential this repository knows by shape — a `?token=` value, a `:password` field's value, the built-in Secrets value, a raw JSON body — because the access line and the two error funnels redact them. `DEBUG` is not credential-safe, and it is also where the volume is: rbac and the backend log every query's bound values there.

To open a deliberate `DEBUG` window on a production app, save the current log first (`kubectl -n dataui-<name> logs deploy/dataui-<name> > before-debug.log`), then `kubectl -n dataui-<name> set env deploy/dataui-<name> LOG_SEVERITY=DEBUG`: the pod template changes and the deployment rolls (`Recreate`), and its new start's `install-log-sink` line says `debug`. Read what you need, then restore `INFO` the same way (`kubectl -n dataui-<name> set env deploy/dataui-<name> LOG_SEVERITY=INFO`); the next deploy renders the template's value again. DEBUG includes credential-bearing rbac and query values — every login writes its password hash — and increases retention pressure: a busy instance kept about four minutes of container log at that severity.

### Known failure modes

- **CrashLoopBackOff with "permission 'create' already exists":** the database is half-initialized: a previous first boot died partway through RBAC initialization (which is not yet idempotent; a post-MVP fix). Recovery: clean slate (below). The classic trigger, an admin password that failed rbac's complexity policy, is fixed, but other mid-init interruptions (OOM, node reboot) could reproduce it.
- **503 from the domain, NodePort fine:** HAProxy doesn't know the backend. Almost always the conf.d/EXTRAOPTS reload-vs-restart issue, on a host where conf.d was newly enabled.
- **Start fails with `The database clock could not be pinned to UTC`:** the app's user cannot run `ALTER DATABASE` on its database, or the pin's verification read another zone. The connecting user must be the database's owner or a member of the owning role — a statement run once by hand as the owner does not spare the next start. The query and the fix are in [Time Zones](#preflight-the-connecting-user-must-be-able-to-alter-the-database).
- **CrashLoopBackOff with `Invalid log severity … LOG_SEVERITY must be one of debug, info, warn, error`:** the pod's `LOG_SEVERITY` — a `kubectl set env`, an edited manifest — is a word outside the four; `warning` is not accepted either. `init` refuses the start before a sink or Swank opens, so the message is the process's own error output (in `--previous` too). Set one of the four values, or remove the variable for `INFO` ([`LOG_SEVERITY`](#log_severity-log-severity)).
- **401s in the browser after a redeploy:** are you *sure* you're using the current admin password? Read [Secrets](#secrets-and-how-to-get-the-admin-password). Ask us how we know.
- **Docker build suddenly slow:** check the build context size in the first lines of build output. A fat log file in the repo once inflated the context to 44 GB. `.dockerignore` excludes `*.log` now, but entropy never sleeps.
- **Docker build pathologically slow (minutes per `RUN ros` step, low I/O, ~1 core CPU):** first build after the Ubuntu 26.04 upgrade (Sept 2026): BuildKit `RUN` processes inherited the daemon's `LimitNOFILE=infinity` (=2147483584), and SBCL's startup fd sweep (`close()` across the whole fd space) takes minutes at that limit — one `ros install sbcl-bin` went from ~2s to 592s. Two fixes, both in place: a systemd drop-in (`/etc/systemd/system/docker.service.d/limit-nofile.conf`, `LimitNOFILE=1048576`) and `ulimit -n 1048576 &&` prefixes on every `RUN ros …` in the Dockerfile (host-independent). Verified: same step 592s → 4s.
- **"getting credentials ... Bad passphrase", then "Docker build failed":** Docker tried to consult the `pass` credential store and gpg prompted. Should be extinct since the store moved to a no-passphrase key — see [Docker Credentials: Headless Deploys](#docker-credentials-headless-deploys). If it returns, first suspect a new `credsStore` entry in `~/.docker/config.json` (a stray `docker login` on another host user), not the store itself.
- **Dies at `ros install sbcl-bin` with `System "simple-date-time" not found`:** the Quicklisp dist pin names a `distinfo.txt` that does not exist. Both parts of the pin read the same ARG, and part 1 meets it first: the sbcl-bin install bootstraps Quicklisp from the ARG, an archived release that is not there (S3 answers 403 for a date that does not exist) leaves a dist with no releases, and Roswell's own setup dies loading its helper systems. Check the date in `ARG QUICKLISP_DISTINFO_URL`. For a bake, the same death at the bake's sbcl install means the bootstrap clone's Dockerfile carries the bad ARG — the bake reads GitHub master, so fix the pin and publish first.
- **Dies at `ros install <library>` with `Component "X" not found, required by NIL`:** the build is running a Dockerfile that predates the pin. Since the pin landed no library can resolve from a dist nobody chose, so first check the production checkout's Dockerfile for `QUICKLISP_DISTINFO_URL` — and, for a bake, that the pin is published, because the bake reads GitHub master. Before the pin, this signature was a Quicklisp release arriving on build day: Roswell's bootstrap took whatever dist was current and the image tag named the commit but not the dist, so a `REBUILD=1` of the same tag on another day shipped different dependencies — on 2026-11-29 the new dist split `mgl-pax` and every image build died this way. If the pin is present and the signature is still here, the library is missing from the pinned dist itself.
- **Dies at the Quicklisp dist pin step:** with `Unhandled UIOP/RUN-PROGRAM:SUBPROCESS-ERROR … roswell-internal-use download … exited with error code 2`, the pinned `distinfo.txt` could not be fetched (beta.quicklisp.org is down — an ARG that names no archived release dies one step earlier, at the sbcl-bin install). The step fails the build on purpose. An ARG that differs textually from the dist's canonical URL (the `https://` spelling, a trailing slash) fails the same step at the post-condition. A pin step that prints a bootstrap version other than the pin's means part 1 has stopped working and part 2 is carrying the pin alone — the image is still right. CI's part 2 step reads the same way: the run is still against the pinned libraries.

### Rate limiting

`scripts/data-ui traffic` reports the HAProxy per-IP rate-limit counters (stick-table in the https frontend) and flags clients near or over the limits. It needs sudo for the HAProxy admin socket.

## Starting Over: the Clean-Slate Procedure

The fast path: delete the whole instance with one command:

    scripts/data-ui delete todos

It deletes the namespace and PVs, wipes the instance's data on the host, removes the HAProxy backend and map entry, and removes the deploy state (including secrets), then prompts you to type the instance name before doing any of it (set `FORCE=1` to skip the prompt, e.g. in a deploy/record/delete rehearsal loop). Before destroying anything it saves a farewell snapshot of the instance's last state to the shared pool as `prd-<name>-last` (the prd twin of the stop verb's `-last` slot; `FORCE=1` skips that too, and a failed save aborts the delete with the data still intact). Docker images, git release tags, and the farewell snapshot are left alone. A failed delete can simply be re-run; every step tolerates already-deleted resources, and the re-run skips the farewell (nothing left to save).

The manual equivalent, if you want to do it piecewise (or only partway; steps 1–3 are enough for a clean redeploy of the same instance):

    # 1. Remove the app and its namespace
    kubectl delete namespace dataui-todos

    # 2. PVs are cluster-scoped with Retain policy; delete them explicitly
    kubectl delete pv dataui-todos-demo-db-pv dataui-todos-demo-files-pv

    # 3. Wipe the instance's data on the host (root-owned; same path
    #    on host and node via the /data/k8s bind)
    sudo rm -rf /data/k8s/data-ui/todos-demo

    # 4. Optional: drop cached secrets to get fresh credentials
    rm /data/data-ui/deploy/todos/secrets.env

    # 5. Deploy
    scripts/data-ui deploy todos

Steps 2 and 3 are the ones people forget. A Released PV refuses to bind to a new claim, and stale postgres data under `/data/k8s/data-ui` will be happily adopted by the new instance, old password and all. (Or skip the list entirely and use `scripts/data-ui delete`, which forgets nothing — except the farewell snapshot it deliberately leaves in the pool.)

---

That's the machine. A napkin's worth of model in, a running application out: database, API, RBAC, frontend, TLS, DNS, all of it derived, none of it hand-maintained. The 10,000 lines you didn't write are the feature.

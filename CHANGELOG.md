# Data UI v0.1.0 — Minimum Viable Product

Data UI reached MVP on **December 31, 2026**. This release marks [the public source code at that milestone](https://github.com/macnod/data-ui/tree/eae6675c948b43b5a89a489817d7cd0f10918b47).

Describe your data, relationships, and access rules in a small Common Lisp model. Data UI compiles that model into a PostgreSQL database, a REST API, and a React application. One command deploys the application to Kubernetes at its own domain over HTTPS.

The first application was a [to-do list](https://github.com/macnod/data-ui/blob/eae6675c948b43b5a89a489817d7cd0f10918b47/models/todos.lisp). Today, Data UI runs [its own website](https://data-ui.com/), the [backlog](https://backlog.demo.data-ui.com/) where we plan and review changes to the engine, and [Model Bank](https://modelbank.demo.data-ui.com/), where we keep the models and deploy applications from them.

## Try it

Open [Second Take](https://second-take.demo.data-ui.com/), a film continuity application built with Data UI. Sign in as `guest` with no password.

Suppose you’re filming scene 033 of *Night of the Living Dead* before you’ve shot scene 006. Which shoes should Barbra wear? Open **Barbra’s appearances** and compare **006 Barbra** with **033 Barbra**. The wardrobe notes and photographs show where she loses her shoes and which pair she has by the later scene.

The [demo walkthroughs](https://github.com/macnod/data-ui/blob/eae6675c948b43b5a89a489817d7cd0f10918b47/docs/demos.md) also show how to sign in as two different users and see how their roles change which records they can read.

## What’s included

- **Access control.** Manage users, roles, permissions, and access to individual records in the running application. The same rules apply through the REST API.
- **Data entry and reporting.** Define forms, validation rules, relationships, file uploads, and summary reports in the model. Users can search, filter, sort, and share saved views.
- **Workflows.** Attach actions to buttons and hooks to record changes. The Home Chores demo uses one button to record who completed a chore and create its next occurrence.
- **Publishing.** Serve public pages and RSS feeds alongside private records. Public pages respect the guest account’s read permissions.
- **Operations.** The command-line tools support deployment, health checks, and snapshots of an application’s database and files.

## Before you use it with live data

- **A failed operation can leave changes behind.** The primary write, hooks, and writes to related records do not share a transaction. If a later step fails, earlier writes can remain committed. Check what succeeded before retrying.
- **Reloading a model can drop tables.** Calling `set-model` when a model is already loaded drops that model’s application tables. Take a snapshot and follow the [migration guide](https://github.com/macnod/data-ui/blob/eae6675c948b43b5a89a489817d7cd0f10918b47/docs/migration.md) when you need to preserve existing data.

The [MIT-licensed engine](https://github.com/macnod/data-ui/blob/eae6675c948b43b5a89a489817d7cd0f10918b47/LICENSE) is available for self-hosting. To discuss a custom application, [contact Donnie Cameron](mailto:donnie@data-ui.com).

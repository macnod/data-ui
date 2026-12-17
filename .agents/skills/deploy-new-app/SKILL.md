---
name: deploy-new-app
description: "Deploy a new Data UI app to production on prod-2 from evo-x2. Use when Donnie invokes /deploy-new-app <model-name> or asks to launch a new private or public model on prod-2. Read the model's actual :name and :domain, provision the per-app Route 53 grant and ECR repository with add-app, deploy with MODEL_FILE for models/local/ or from public/master for canonical models, run cutover over SSH only when needed, and verify DNS and HTTPS. Also handles resuming an interrupted first publication. Project-scoped to data-ui."
---

# Skill: deploy-new-app

## Purpose

Take one existing model live on `prod-2`. Run the commands from `~/common-lisp/data-ui` on `evo-x2`. The first deploy creates an empty production database with the standard roles and admin account.

## When to use

Use for an explicit request to deploy a new app to `prod-2` or finish its first publication. For a question about how deployment works, explain the steps without running them. Moving a live app between sites requires the [move runbook](../../../docs/deployment.md#the-move-runbook-per-app-e--evo-x2-p--prod-2).

## Input

One bare model name or its path, e.g. `/deploy-new-app ledger` or `/deploy-new-app models/local/ledger.lisp`. Ask for the model if missing. The command examples use `$name`, `$domain` and `$ip` for values established below; substitute the verified values in each fresh shell.

## Instructions

1. **Check the source.** Read [Environments](../../../docs/deployment.md#environments) and the [prod-2 Quick Start](../../../docs/deployment.md#deploying-to-prod-2). Use the development checkout, never an item clone. Strip only the supported path prefixes (`models/`, `models/local/`) and `.lisp` suffix. Require a name matching `^[a-z][-a-z0-9]*$` other than `profile` or `profile-*`. Resolve `models/<name>.lisp` first, then `models/local/<name>.lisp`. Stop on a missing file or if the requested private file is shadowed.

   ```bash
   scripts/data-ui field "$name" name
   scripts/data-ui field "$name" domain
   scripts/data-ui field "$name" repl
   ```

   The declared `:name` must match. Use `:domain` verbatim, never `:domain-stg` or a host guessed from the filename. Require `<label>.demo.data-ui.com`, or the zone apex `data-ui.com` itself. Check that `:repl` is off unless Donnie explicitly requested it. A private file must be regular, non-symlink, nonempty and at most 1 MiB. A canonical model must already be on `public/master`; a private model must have no canonical namesake there. Never publish a private model to Git.

2. **Check ownership.** Check the `dataui-<name>` namespace and the exact hostname in `/etc/haproxy/data-ui.map` on both sites. A wildcard DNS answer alone doesn't mean an app exists. Stop on an existing owner on `evo-x2`, a different app using the hostname, or an unresolved conflict. For a requested update to the same published app on `prod-2`, skip provisioning. If a successful deploy is already confirmed and only publication failed, resume at step 5.

3. **Provision once per new app.** Use the administrator profile only for this command. It checks the domain against the model, grants access to just that A record and prepares the ECR image cache. Stop if it fails.

   ```bash
   AWS_PROFILE=prod-2-admin ops/prod-2-aws.sh add-app "$name" "$domain"
   ```

4. **Deploy.** Allow time for the image build. Run exactly one variant. The deploy prints the admin password; filter it before output reaches the conversation and preserve the deploy exit status with `pipefail`. Use a shell without inherited `DRY_RUN`, `MOVE` or `MODEL_FILE` overrides.

   Private model:

   ```bash
   set -o pipefail
   DEPLOY_HOST=prod-2 MODEL_FILE="models/local/$name.lisp" \
       scripts/data-ui deploy "$name" 2>&1 | sed '/Admin:/d'
   ```

   Canonical model:

   ```bash
   set -o pipefail
   DEPLOY_HOST=prod-2 scripts/data-ui deploy "$name" 2>&1 | sed '/Admin:/d'
   ```

   Require exit 0, a `Deployed` summary and the expected production domain. On failure report the failed step and stop before DNS. A cache push warning alone is not a failed deploy.

5. **Publish according to the closing verdict.** `Published:` means skip to verification. For `Unpublished` or `Published but unrecorded`, run the command below. On `Publication unknown` or a missing verdict, resolve the lookup failure first. An exact A record pointing to another site is a possible move; don't overwrite it.

   ```bash
   ssh prod-2 /data/data-ui/repos/production/scripts/data-ui cutover "$name"
   ```

   Require `Cutover complete` for the expected domain. If Route 53 denies `ChangeResourceRecordSets` because provisioning was missed, run step 3 and retry this command once. If the failure persists, report it. A failed cutover can leave DNS live but the manifest incomplete; retry `cutover` after fixing the cause, without rebuilding the app.

6. **Verify and report.** Take `$ip` from `Published:` or `Cutover complete`. Check public DNS, local resolution and prod-2's HTTPS health separately:

   ```bash
   dig +short @1.1.1.1 "$domain" A
   getent ahostsv4 "$domain"
   curl -sS --max-time 15 --resolve "$domain:443:$ip" \
       -o /dev/null -w '%{http_code}\n' "https://$domain/health"
   ```

   Expect the public A record to match `$ip` and the pinned health check to return HTTP 200. For the zone apex (`data-ui.com`) also require that `dig +short @1.1.1.1 "$domain" AAAA` prints nothing: an apex inherited from another host keeps AAAA records that `cutover` never removes, and browsers try them first. Report any pending DNS propagation separately. If home DNS points to `evo-x2`, give Donnie the exact `$ip $domain` override for the router and `/etc/hosts`. Return the app URL, release, provisioning and publication results, and health status. Keep credentials out of the report.

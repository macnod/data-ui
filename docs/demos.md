# Demo Walkthroughs

Guided tours of the live applications introduced in [Live Demos](../README.md#live-demos). Each e-demo walkthrough logs in as an ordinary user, shows you something the model is hiding from that user, then logs in again as a user holding the role that reveals it. Same data, same compiled app; the only variable is who you are. That is RBAC working end to end, and all of it was decided by the model, not by per-user code.

## Conventions

- **Guest access.** Every app, e-demo or demo, accepts the login `guest` with no password. Guests are read-only.
- **Demo users.** The e-demo apps (To Do List, Home Chores, Books & Authors) publish demo users with write access. To Do List and Books & Authors publish `demos`, `alice`, and `bob`; Home Chores publishes `demos`, `donnie`, `tracy`, and `mel`. All share one public password: `TryDataUI2026!`. The roles they hold are what the stories below turn on.
- **Nightly reset.** The e-demo apps reset to a known state every morning at 04:10 (US Pacific). Anything you change is gone by then; that is the point of a shared demo.
- **Persistent demos.** Model Bank, Second Take, and Data UI Backlog keep their data overnight. All three are read-only for guests. Model Bank write access is available on request.

## To Do List

**Link:** https://todo-stg.demo.data-ui.com/ **Login:** `demos` / `TryDataUI2026!`

Log in as `demos` and look around. The list is missing something: any item tagged both `mvp` and `frontend` that is not yet `Done` is invisible to you. Here's one way to see what's missing:

(Keep in mind that the system resets every day at 04:10 (US Pacific), and that the row references in the steps are for a reset system. If other users come along during the day and make changes, the references will be off.)

1. Ensure the list in the `todos` tab is sorted by `Done`, in ascending order (this is the default, from the model).
2. Find and click an `mvp` chip. (There's one on the 6th row, "More example models".)
3. Now find and click a `frontend` chip. (You'll find one toward the bottom, among the first rows that are marked `Done`, "Login button blues".)
4. Note how all the remaining items are marked `Done`!

Now click the Admin link near the top right to see the RBAC types. The `roles` list includes a role `frontend`, and if you check the `users` list you will see that `alice` and `bob` hold it. They can see those hidden items. Nothing was coded per user; the model scopes the view by role, and the compiled app enforces it.

Log out and back in as `alice` (same password as `demos`) and the missing items appear. Just follow steps 1-4 above. This time, for Step 2 you'll find an `mvp` chip on the 4th row, "Cursor in first field on Edit forms". For Step 3, you'll find a `frontend` chip in the first row, "Cursor in first field on Edit forms". And, in Step 4, you'll find 9 rows where `Done` isn't checked. One of those rows appears to have no role. That's the "Break up App.tsx" row, which is assigned exclusively to `alice`. Thus, `bob` can see everything `alice` can see (they both hold the `frontend` role), except for the "Break up App.tsx" row, which is visible to `alice` only.

## Books & Authors

**Link:** https://books-stg.demo.data-ui.com/ **Login:** `demos` / `TryDataUI2026!`

A similar story in a different shape. As `demos` you can see most of the library, but books tagged with both genres `Nonfiction` and `Self-Help` are withheld. Those require the `new-books` role, which only `alice` and `bob` hold.

Log in as `alice` (same password) and the self-help shelf appears.

## Home Chores

**Link:** https://chores-stg.demo.data-ui.com/ **Login:** `demos` / `TryDataUI2026!` (`donnie`, `tracy`, and `mel` work too, with the same password)

A different story: not hidden data, but durable history. This is the `:spawn` pattern pilot. Each chore row is an open instance; a Complete button closes it and inserts a fresh successor in one click.

1. In the `chores` tab, find an open chore (Done unchecked) and click the row to open it, then click Edit.
2. Click **Complete** on the edit form. The row closes with Done checked, Completed At stamped, Completed By set to you.
3. Back in the list, a fresh open instance of the same chore has appeared: same name, points, and tags; notes cleared. The definition persists, the instance restarts. Nothing was coded per chore; the model's `:spawn` action does it all.
4. Open the `scoreboard` tab. The rollup sums points and counts completed chores per user; the column headers are sortable. Your completion just moved your row.

The completed rows stay in the list. That is the point. History is kept, not overwritten. (Keep in mind the nightly reset: scoreboard standings reflect the golden state plus whatever visitors have done since 04:10.)

## Model Bank

**Link:** https://modelbank.demo.data-ui.com/ **Login:** `guest`; no password, read-only.

A gallery of models with ownership, images, and ratings. Anything beyond `guest` (write access, including the Generate and Deploy buttons) is available on request: [contact Donnie](https://sinistercode.com/public/donnie/contact).

## Second Take

**Link:** https://second-take.demo.data-ui.com/ **Login:** `guest`; no password, read-only.

Suppose you're shooting scene 033 of *Night of the Living Dead* before you've filmed the cemetery sequence. Which shoes does Barbra need? Second Take connects the reconstructed screenplay to the makeup, hair, wardrobe and photographs for each appearance.

1. On Home, open **Barbra’s appearances**. Select **006 Barbra** to find out where she loses her shoes.
2. Open **011 Barbra**. Enlarge the first photograph and check her feet at the kitchen door.
3. On the second page of the list, open **033 Barbra**. The wardrobe now includes spare shoes. Enlarge the photograph to see which shoe is still on the rug.
4. Open the **script** tab. On a wide screen, use the contents to jump to page 20 and find the fitting. Pages 5–8 cover the escape, including the scenes without dialogue.

## Data UI Backlog

**Link:** https://backlog.demo.data-ui.com/ **Login:** `guest`; no password, read-only.

The backlog behind everything else on this page. Guests see only the items chosen for public viewing, each with its plans and journal notes; everything else is private.

1. In the `items` tab, open **Saved list views**. Two agents each wrote an independent plan (Grok and Sofia), and a synthesizer merged them into one canonical plan.
2. Follow the journal. Review findings 1 through 4 each drew an update disposition; the fifth found nothing substantive, which is the loop's stop signal.
3. The implementation summary follows, and the item is Done.

---

More demos are on the way; this page will grow with them. These demo apps work well, but Data UI is a system in motion: the MVP was declared on December 31, 2026, and development continues.

---
keywords:
  - how_to_guide
  - content_editor
  - site_administrator
  - content_authoring
  - user_interface_and_interaction
  - search_and_discovery
module: mod_admin
---

# Customize the admin dashboard

Open **Dashboard** in the admin menu to pick up where you left off. You can
keep frequently used pages close at hand, see what needs attention and follow
a changing list of search results.

Suppose you edit news articles. You want the editorial calendar to stay in
one place, a list of unpublished articles that updates as you work, and a
quick way to reopen yesterday’s edits. This guide shows how to set up all
three and share the article list with your team.

## Choose whose dashboard to change

If the dashboard title has an arrow, select it to switch layouts. Choose
**My dashboard** before you start if you want to experiment privately.

| Dashboard | Who uses the layout? |
| --- | --- |
| **My dashboard** | Only you. It starts with the settings you inherit from your group or site. |
| A group dashboard | Members of that group. The title is the group’s name. |
| **Site dashboard** | Everyone with admin access can use it. It also supplies defaults for groups and personal dashboards. |

Select **Customize** at the top right. **Check the dashboard name in the
dialog before saving.** If you can edit the dashboard you’re viewing,
Customize opens that layout. Otherwise it opens your personal layout.
Saving a different layout in Customize also switches you to that dashboard.

## Set up your own panels

1. In **Customize**, select **Pinned pages**, **Recently edited by me** and
   **Needs attention**. Clear the checkboxes for panels you want to hide.
2. Drag the handles or use the up and down arrows to put the panels in order.
3. Open the cog beside **Recently edited by me**. Choose **Compact list**
   and set **Results** to **5** for a short list of recent work.
4. Select **Save**.

You can also open a panel’s settings directly from the cog in its header.
Options vary by panel. **Full width** gives a panel its own row. **Counter**
shows the number of matches. **Hide when empty** saves space when there’s
nothing to show.

**Recently edited by me** uses the revision history, so a page can still
appear after a colleague edits it. Sites without the backup module show
**Last modified by me**, which lists pages where you made the latest change.

**Needs attention** appears when there’s work to review. Select a row to
open the matching pages or log entries. Depending on your permissions and
the modules installed, you might see unpublished pages, upcoming publication
dates or an unusually high number of email delivery failures.

## Pin the editorial calendar

1. Open the calendar page in the editor and select the star beside its title.
2. Choose **My pins**. To share the bookmark, choose a shared list you manage.
   A checkmark shows each list that already contains the page.
3. Return to **Pinned pages** on the dashboard. Use the arrows to reorder
   pins or select **Unpin** and confirm to remove a bookmark from that list.

The list you choose in the star menu determines who sees the bookmark.
You can keep **My pins** private even while viewing the site dashboard.
People only see pinned pages they have permission to view. Pinning and
unpinning leave the page and its modification date unchanged.

## Follow unpublished articles

1. Open **All pages**. Filter by the category your site uses for articles
   and by publication status. Choose the sort order you want.
2. Above the results on the right, open **Save search** and choose
   **Add to dashboard**.
3. Enter a unique name such as **Articles to review** and select
   **Add to dashboard**.
4. Open **My dashboard** to see the results. The panel starts with five
   matches. Use its cog to change the name or number of results.

The panel runs the saved filters each time it loads. New articles can
appear and published articles can drop out of the list. Hiding the panel
keeps the search. **Delete search** removes the saved search and leaves
the articles intact.

## Share a query with your team

Personal searches belong to their creator. To give a team the same filters,
save them as a reusable query and add that query to the group dashboard.
You need permission to create admin queries and to edit the shared layout.

1. With the filters applied in **All pages**, choose **Save search** →
   **Save as admin query**. Name the query and save it.
2. Zotonic opens the new, unpublished query in the editor. Review its
   settings and make sure the intended group can view it.
3. Open **Dashboard** → **Customize** and choose the group in the dialog.
4. Select **Add query panel**. Search by title or resource ID. If the
   query already exists, you can start with this step in the chosen layout.
5. Select **Preview results** to check up to three matches. Select **Add**,
   choose the display options and select **Save shared defaults**.

Changes to the query apply wherever it is used. Each person sees results
according to their own permissions, so counts can differ. Removing a panel
keeps the query available for other dashboards.

## Restore inherited settings

The **Inherited from** line in Customize shows where your starting layout
comes from. For example, if the team changes the article panel from five
results to ten, you inherit ten unless you set your own limit.

* Use the undo button beside **Results** to follow the team’s limit again
  while keeping your display choice.
* Use **Reset panel** to restore its visibility and options, or **Reset order**
  to restore panel order. Select **Save** to apply these changes.
* Use **Restore defaults** to remove your personal layout overrides.
  On a shared dashboard, **Reset shared defaults** affects everyone who
  inherits that layout. Check the dashboard name before confirming.

## If something is missing

* **No group in the selector** — A group needs admin access and a saved
  or configured layout. An administrator can set one up in **Customize**.
  Collaboration groups can have shared pin lists without separate dashboards.
* **No query results** — Check that you can view the query and its matching
  pages. Check **Hide when empty** in Customize as well.
* **No Customize button** — A read-only session lets you view dashboards
  without changing them.
* **Your selection is forgotten** — Ask the site administrator whether
  `mod_tkvstore` is enabled. Without it, or in a read-only session, the
  dashboard choice is temporary.

Site administrators and developers can find the configuration options and
panel registration example in the [dashboard model reference](model#admin_dashboard).

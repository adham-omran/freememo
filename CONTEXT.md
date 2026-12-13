# FreeMemo Learning Context

FreeMemo organizes personal study materials, practice, assessment, and
progression. This glossary names the concepts that connect those areas.

## Curriculum

**Curriculum**:
A personal, ordered study program owned by one user.
_Avoid_: Course, syllabus, shared curriculum

**Block**:
The main curriculum progression unit. A Block contains ordered Materials and one
Block Exam.
_Avoid_: Module, section, stage

**Material**:
One study source inside a Block, such as a PDF, Markdown document, or Web
Article.
_Avoid_: Resource, content item, document

**Available Block**:
An unlocked Block that the learner can study. Several Blocks can be available
at the same time.
_Avoid_: Current block, open stage

**Focus Block**:
The Available Block that Schedule plans first.
_Avoid_: Current block, active block

**Block Completion**:
The state produced by a passing Block Exam Result.
_Avoid_: Unlock, finished material, passed checkpoint

**Unlock Override**:
Permission to enter the next Block without completing the preceding Block.
_Avoid_: Completion override, forced completion

**Curriculum Completion**:
The state produced when every Block in a Curriculum has Block Completion.
_Avoid_: Reached the end, unlocked all blocks

## Exams

**Material Exam**:
A five-question long-form assessment for one Material. Its score guides study
but does not control progression.
_Avoid_: Material quiz, checkpoint quiz

**Block Exam**:
A five-question long-form assessment that samples priority outcomes from one
Block. A passing result completes the Block.
_Avoid_: Final quiz, block quiz

**Exam Blueprint**:
A coverage map from learning outcomes and source evidence to Essay Questions.
_Avoid_: Question list, generated exam

**Exam Form**:
One frozen version of an Exam Blueprint, its Essay Questions, rubrics, evidence,
and passing threshold.
_Avoid_: Exam template, question set

**Outdated Exam Form**:
An Exam Form whose source Material changed after approval.
_Avoid_: Invalid exam, deleted exam

**Essay Question**:
A long-form prompt that asks the learner to explain, compare, apply, evaluate,
or synthesize source material.
_Avoid_: Card, fact question, short-answer question

**Exam Sitting**:
One learner attempt against one Exam Form.
_Avoid_: Session, run

**Grade Revision**:
One immutable AI evaluation of an Exam Sitting. The latest successful AI Grade
Revision is authoritative.
_Avoid_: Regrade result, mutable grade

**Exam Result**:
The current scored outcome derived from the authoritative Grade Revision of one
Exam Sitting. It includes the score and pass or fail decision.
_Avoid_: Grade Revision, verdict

**Targeted Retry Form**:
A new five-question Exam Form that emphasizes outcomes from a failed Block Exam.
_Avoid_: Mixed-form retry, copied exam

**Timed Quiz**:
The existing timed assessment over short knowledge-graph questions.
_Avoid_: Exam

## Topics

**Source Document**:
The topic at the top of a topic tree. An import makes one for each PDF, EPUB
book, web article, Wikipedia page or video. Every topic in the tree belongs to
it. A topic with no parent is its own Source Document. A Material can name a
Source Document or a topic inside one.
_Avoid_: Material, root, book, document (alone)

**PDF Chapter**:
A named run of consecutive pages in one PDF **Source Document**. Its first
and last pages are positions in the PDF, counting the first page as 1, even
when the printed numbers differ. Split into chapters stores the name and
range on one **Document Schedule** per selected chapter. Each has its own
repetitions in Learn. The pages stay under the PDF, and the split creates
no Library entry or Curriculum **Material**.
_Avoid_: File, extract, **Block**

**Document Schedule**:
A plan to study a PDF **Source Document** or a range of its pages by a target
date. Several Document Schedules can cover the same Source Document.
For a split, FreeMemo distributes chapter target dates over the time
available. A target date is a reading deadline. Learn tracks when to
repeat the chapter separately.
_Avoid_: **Learn Session**, curriculum schedule

**Parent Topic**:
The topic directly above a topic in its tree. For a topic one level down, the
Parent Topic is also the Source Document.
_Avoid_: Source Document, container

**Hierarchy Panel**:
The left panel beside a topic's body that lists the topic's Source Document as
a tree. It shows the Source Document's own children, the children of every
topic on the path down to the open topic, and the children of each topic the
reader expanded. Nothing else in the tree is shown. The page topics of a PDF,
EPUB or web Source Document never show: their extracts appear directly under
the Source Document. With **Cards in Hierarchy** on, it also lists the cards
of each shown topic under that topic.
_Avoid_: Sidebar, outline, tree view, side panel (alone)

**Branch**:
A topic together with every topic below it in its tree. A **Source
Document**'s Branch is its whole tree.
_Avoid_: Subtree (outside code), descendants (for the whole), children (for
the whole)

**Documents View**:
The Library page that lists every **Source Document** as a row, with its
extracts below it as a tree the reader expands. The other Library page lists
cards.
_Avoid_: Library (alone, for this page), document list, knowledge tree (outside
code), contents

**Row Selection**:
The rows a reader has ticked in a list such as the **Documents View**, to act
on all of them at once. It stays while the reader filters, sorts, expands or
collapses the list, and ends when the reader clears it or reloads the page. It
is not a **Selected Passage**.
_Avoid_: Selection (alone), checked items, multi-select (for the set)

**Batch Bar**:
The bar that appears over a list's header while a **Row Selection** exists. It
says how many rows are selected and how many of them the list does not show
now, and offers the actions that apply to them.
_Avoid_: Bulk bar, action bar, toolbar (for this bar)

**Viewer**:
The page that opens one topic outside a Learn Session, from the Library,
Import, search, Continue or a link. It shows the topic's body, its toolbars,
its cards and the panes around it. A Learn Session shows its topic in the
**Topic View**, not the Viewer.
_Avoid_: Reader, document page, editor (for the page)

**Dismissed Topic**:
A topic that Learn Sessions leave out while it stays in the Library, the
**Hierarchy Panel** and search. Dismiss marks every topic in a **Branch**, and
Undismiss clears every topic in a Branch. It is independent of Done: a topic
can be both.
_Avoid_: Done, suspended, hidden, archived, ignored

## Import

**Import Batch**:
The documents and audio files that a reader drops or picks together on the
Import page and imports with one confirmation. Each file becomes its own
**Source Document**. A file that fails does not stop the others. Videos and
archives are never part of an Import Batch: several videos import together as a
playlist or as separate videos, and an archive imports alone.
_Avoid_: Bulk import, multi-upload, upload queue, playlist (for documents)

**Waiting Import**:
A fetched PDF or EPUB that a link click left for the reader to confirm on the
Import page. It is not an **Import Batch**, and an Import Batch never makes one.
_Avoid_: Staged upload (outside code), pending import, draft import

## Learn

**Learn Session**:
A run of due topics and PDF Chapters that a user starts from the Learn page.
The queue stays fixed from the start, even when the user resumes after an update.
_Avoid_: Review session, study session, Learn page

**Subset Review**:
A run of the topics of one subtree of the Library, read one after the other
like a Learn Session. Topics that are done or were reviewed today are left out.
A due topic has its schedule advanced. A topic that is not due is only touched.
_Avoid_: Subtree review, branch review

**Next**:
The action that saves the **Pending Edit**, advances the current item's
repetition schedule when due and shows the next item in a Learn Session
or **Subset Review**. For a PDF Chapter it advances only that chapter.
_Avoid_: Advance, skip

**Done**:
The action that marks an extract as fully processed. In a Learn Session and
in a **Subset Review** it also ends the topic and shows the next one, like
**Next**, but it does not schedule a review.
_Avoid_: Complete, finish, auto-advance (for the action)

**Pending Edit**:
The newest change to a topic's body, or to a field on a **Card Page**, that no
save has written yet. **Next**, Postpone and **Done** write it before the
session leaves the topic, and leaving a Card Page writes the card's.
_Avoid_: Dirty HTML, unsaved changes, draft

**Auto-save**:
The save that writes each edit to its topic, or to its card on a **Card
Page**, while the reader types, with no action from the reader. A save of an older edit never replaces a newer one.
_Avoid_: Background save, autosync

**Topic View**:
The part of the Learn Session screen that shows one topic, its body, its
toolbars, its cards and the panes around it. For a PDF Chapter it opens
the original PDF at the assigned range and identifies the chapter under review.
_Avoid_: Viewer (that is the page outside a Learn Session), reader, topic page

## Cards

**Card Table**:
The table under a topic's body that lists the cards of the topic and of every
topic in its **Branch**.
_Avoid_: Cards table view, bottom panel, card list

**Cards in Hierarchy**:
A reader's choice to see each topic's cards as rows under that topic in the
**Hierarchy Panel**, the way SuperMemo shows items in its knowledge tree. While
it is on, no **Card Table** shows.
_Avoid_: SuperMemo mode, SuperMemo view, item view, tree cards

**Card Page**:
The page that opens one card, or one group of cards made together, with every
field of the card open for editing. Each edit saves itself. In the **Viewer**,
a **Learn Session** and a **Subset Review** it takes the place of the topic
body only: the toolbars, the **Hierarchy Panel** and the panes around the body
stay as they were, and leaving the card shows the body as the reader left it.
_Avoid_: Card view, element window, card editor, Edit Card modal, element (for
a card or a topic)

**Selected Passage**:
The text a reader has selected when they run a card action such as Add new
card, Extract or Generate. It comes from the first surface that holds a
selection: a read-only rendered view, the code pane's source view, then the
document editor.
_Avoid_: Selection (alone), highlight, clipping

**Front Field**:
The first field of a card in the Add Card modal: the Question of a Basic card,
the Cloze text of a Cloze card, the question of an Overlapping card.
_Avoid_: Primary (outside code), prompt

**Back Field**:
The second field of a card in the Add Card modal: the Answer of a Basic card,
the Back Extra of a Cloze card, the list items of an Overlapping card.
_Avoid_: Answer (for a Cloze or Overlapping card), extra

**Cloze Context**:
The text that Add cloze card… puts in the Cloze text around the Selected
Passage: the sentence or sentences that hold the passage, with the passage as
deletion `c1`.
_Avoid_: Parent, element, surrounding text

**FreeMemo Note Type**:
An Anki note type that FreeMemo creates and owns: FreeMemo Basic, FreeMemo
Cloze, FreeMemo Overlapping Cloze, FreeMemo IO and FreeMemo Score. A push
restores its fields, card templates and styling, so an edit made in Anki does
not last.
_Avoid_: Model (outside code), card type, Anki template

**Card Styling**:
The one stylesheet that every FreeMemo Note Type shares. It decides how a card
looks in Anki, and a push copies it into each FreeMemo Note Type that the push
writes a card of.
_Avoid_: Anki CSS, theme, template

## Reading Assistant

**Reading Assistant**:
The AI chat beside a topic that answers the reader's questions about what they
read. Each chat keeps its messages, and a reader can fork a chat from any
message.
_Avoid_: Chatbot, AI chat, AI pane

**Attached Image**:
An image that a reader adds to one of their own messages to the Reading
Assistant. The model sees it together with that message's text. It belongs to
that one message, so a fork that keeps the message keeps the image.
_Avoid_: Upload, file, screenshot, attachment (alone)

**Body Image**:
An image that is part of a topic's body: pasted, dropped or inserted in the
editor, or brought in by an import. It belongs to the topic, not to a chat. The
Reading Assistant reads it with the text around it, as it reads the rest of
the topic.
_Avoid_: Uploaded image, inline image, figure (alone), Attached Image

**Assistant Context**:
Everything the model of the Reading Assistant reads for one answer: the open
topic or the reading window of a PDF or book, the topics the reader
@-references, the chat's earlier turns or the summary that replaced them, and
their Attached Images and Body Images.
_Avoid_: Context (alone), prompt, sources (for the whole)

## Navigation

**Not Found Page**:
The page a signed-in reader sees at an address that names no page, or that
names an item the reader cannot open. It looks the same whether the item never
existed, was deleted, or belongs to another account, and it offers a way back.
_Avoid_: 404 (in the product), error page, empty page, missing page

## Service Commitments

**Availability**:
The share of minutes in a window in which a customer can reach FreeMemo from
the public internet. Failures between the customer and the server count.
_Avoid_: Uptime (alone), internal uptime

**Uptime Target**:
The published Availability that FreeMemo aims to meet. Missing it gives no
compensation.
_Avoid_: SLA, uptime guarantee, uptime promise

**SLA**:
A commitment that compensates the customer when Availability falls below a
stated level. FreeMemo does not offer one.
_Avoid_: Uptime Target

**Backup**:
A copy of every account's data that the operator keeps to restore the service
after a loss.
_Avoid_: Export, Account Archive, snapshot

**Account Archive**:
A copy of one account's data that the customer makes and keeps.
_Avoid_: Backup, export file

**Paying Customer**:
An account with at least one completed purchase, of credits or of a Sync
License, in the last 12 months. Granted credits do not count.
_Avoid_: Paid user, subscriber, customer (alone)

## Distribution

**Local Install**:
FreeMemo that runs on the customer's own study computer, with its own local
database, and syncs with a FreeMemo account on freememo.net. It is the paid way
to use FreeMemo offline.
_Avoid_: Self-host, self-hosted, desktop app (for this product)

**Independent Self-Host**:
A FreeMemo server that a person runs from the public code, with no freememo.net
account. FreeMemo gives it no support.
_Avoid_: Self-host (alone), official self-host

**Release**:
One publication of FreeMemo on freememo.net and GitHub. Several pushes to
`unstable` can contribute to one Release, with or without user-facing notes.
_Avoid_: Deploy, build, version (alone)

**Release Version**:
The name of a Release: the UTC time of its commit, written as the two-digit
year, the month, and the minute of that month (`26.11.13832` is 10 November
2026, 14:32). A later Release always has a larger Release Version.
_Avoid_: Major, build number, semver

**Update available**:
A notice that a newer Release is ready for this installation.
Each installation tracks updates even for Releases without user-facing notes.
_Avoid_: New chip, release notes

**What’s new**:
The in-app changelog for Releases with user-facing notes. One dialog groups
missed announcements for the account, newest first.
_Avoid_: Update prompt, restart notice

**New chip**:
The label beside **What’s new** for notes the user has yet to acknowledge.
**Got it** clears the chip across the account after sync.
_Avoid_: Update available, restart reminder

**Active Session**:
An interval when a user has work that an update must preserve.
Examples include a Learn Session, a Pending Edit, a Timed Quiz, an import, or
an Anki sync.
_Avoid_: Open tab, signed-in account

**Idle Tab**:
A FreeMemo tab that has stayed hidden for at least 15 consecutive minutes
and has no unfinished work. It can update automatically when the user returns.
_Avoid_: Background tab, inactive window

**App Update**:
The app part of a Release, which a Local Install downloads by itself and starts
using at its next start. It needs no new installer.
_Avoid_: Patch, hot update, upgrade

**Runtime**:
The parts of a Local Install that an App Update cannot change: the Java
runtime, PostgreSQL and the bundled media tools. A new Runtime needs a new
installer.
_Avoid_: Platform, bundle, major

**Sync Protocol**:
The number that names how a Local Install talks to freememo.net. A Local
Install syncs only while its Sync Protocol matches the one freememo.net runs.
_Avoid_: Major, desktop version, API version

**Sync License**:
A one-time purchase on a FreeMemo account that lets its Local Installs sync
with freememo.net and use AI through freememo.net, on every Release, with no
end date.
_Avoid_: Desktop license, subscription, versions 1 and 2

**Computer Sign-in**:
One sign-in of a Local Install to a FreeMemo account. It is signed in until the
student signs it out on freememo.net, and after that it stays on the account as
signed out. A computer that signs in again gets a new Computer Sign-in, so one
computer can have one signed-in and several signed-out Computer Sign-ins.
_Avoid_: Device, token, session, signed-in computer (for one row)

## Add-ons

**FreeMemo for Zotero**:
The plugin that a user installs in their own Zotero, so that FreeMemo can
import from their local Zotero library. It is a different add-on from
**FreeMemo Web Capture**.
_Avoid_: Zotero extension, Zotero connector, the extension (alone)

**FreeMemo Web Capture**:
The browser extension that saves the page the user is looking at into their
library, with the user's own browser session. It is a different add-on from
**FreeMemo for Zotero**.
_Avoid_: Chrome extension (alone), Zotero extension, the plugin (alone)

**Update Feed**:
The `extensions/zotero/updates.json` file on the GitHub `unstable` branch.
An installed FreeMemo for Zotero reads it to find a newer version
(ADR-0009). Plugins up to 0.1.1 read the copy on GitHub `main`.
_Avoid_: update manifest, updates file

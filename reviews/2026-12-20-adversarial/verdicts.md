# Verdicts on the two adversarial critiques (2026-12-20)

Sources: critique-arguments.md (A1–A36) and critique-studies.md (S1–S29), in this directory, written by two fresh agents of Claude Opus 5.5 given the instructions in instructions.txt. They read the repository as it stood at commit 477f45b, and did not see the conversation in which the register was written. The verdicts are the analyst's.

Every quotation from the repository that I checked was accurate:
- front.txt's scale;
- legal-uses "36.4%" and "P1 holds, narrowly";
- the Juvenal codes;
- Thorpe and Le Roy in terence;
- pseudonyms "13/367" and "cannot confirm";
- #18 "25th", #63 "11th", #67 "about 1587", #53 "weak evidence against", #7 "middle of the field".

Facts outside the repository are marked:
- **K**: I'm confident from general knowledge. Still to be cited from a source before any edit.
- **?**: needs checking.
- **✗**: I think it's wrong.

Verdicts:
- **Accept**: fix as proposed, or close to it.
- **Partly**: part of the complaint holds.
- **Reject**: with the reason given.

## The structural problem: ratings vs. the scale

The two critics found the same thing independently, and it's the most important finding: **A1, A2, A3, S3, S9, S10, S11, S17**.

The scale in front.txt and the outcome tables in the studies don't agree.

- **_negligible_.** front.txt reserves it for "a misreading of its evidence, or a method that could produce any conclusion". The tables award it when a feature turns out to be common: #18, #33, #49, #57, #72. "Common" is a textual answer, which the scale calls _weak_.
- **_weak_ vs _moderate_.** At least six refutations rest mainly on lost records or probability (#1, #5, #8, #9, #11, #12), which the scale calls _moderate_. They're rated _weak_.
- **One-sided errors.** Every miscall the critics list goes the same way.

**Verdict: Accept.** It's a real inconsistency, and it isn't a matter of taste.

**How to fix it without cheating the other way.** Quietly re-rating would repeat the paper-trail mistake: post-hoc revision chosen by someone who knows which way they want it to go. I recommend one rule-level change, registered in advance and applied to all 72 arguments at once:

1. **Register a "rating audit".**
   - Fix the scale's wording first. That includes stating what a study's base-rate result counts as: "common" gives _weak_, not _negligible_.
   - For every argument, an independent rater gets only the scale, the argument and the refutation, and assigns a rating.
   - Disagreements with the current rating are reported and resolved by a rule set in advance.
2. **Keep the studies' registered outcomes as results.** "By the table, X". From then on, the rating comes from the scale, with the study as evidence, as A3 proposes.
3. **Add a note to each affected argument's history.** It says that the rating moved because the scale was applied consistently, not because of new evidence.

Expected effect: #18, #33, #49, #57 and #72 probably go back to _weak_, and several _weak_ ratings probably become _moderate_. That's fine as long as the procedure is fixed before anyone looks at the outcome.

## Study-specific complaints

| # | Verdict | Reason |
|---|---|---|
| S1 terence | **Partly** | The rule on what counts as "the story" was made while reading. Meres is admittedly lenient. The asymmetry is real enough to report. But Thorpe's "Pacuvius, Terence, or Ennius … so he be yours" really is patronage, not help with writing, and I'd still code it _no_. Fix: an independent blind recode of the borderline items (Meres, Le Roy, Thorpe, Balzac), done by the method of paper-trail-2. |
| S2 ever-living | **Accept** | The deciding measure (the share of uses for God) doesn't bear on the claim, which is about a person. Fold into the rating audit; any new extraction should be registered as a follow-up. |
| S3 legal-uses control | **Accept** | Passing with a shuffle p of 0.36 isn't validation. The study itself says so, and the table moved the rating anyway. |
| S4 greece-rome | **Partly** | Fair that "insolent Greece" appears only in Jonson, and that the argument is about Jonson's own words. But "the trope was common" does answer "same words means same man". Fix: report P2 prominently in #49; let the audit set the rating. |
| S5 follow-ups one-sided | **Accept** | Fair point about which results got a second look. I'd adopt its standing rule: any result within one coding decision of a threshold gets a registered replication, whichever side it favours. That puts dedications, greece-rome, terence and pseudonyms in the queue. |
| S6 pseudonyms | **Partly** | The rule-of-three point is right: with n = 367, finding no allonym can't rule out a real rate. But the argument needs a pen name that hides a real author, so "a third of books were anonymous" isn't the claim either. The audit should settle the rating. |
| S7 latin-sources Juvenal | **Partly** | The "work = author" scoring is principled for a single-work author: Juvenal means the *Satires*. But the dates are a fair point: all the Juvenal evidence is from 1612 onwards. Fix: report the date problem in #16. Don't rescore. |
| S8 failed controls quoted | **Accept** | #18 "25th", #63 "11th", #67 "about 1587", #53. The registrations said "reported but not used", and the argument pages use them. Remove or flag each. Matches A16. |
| S12 dedications subscriptions | **Partly** | "Devoted" in a subscription is a formula, and the register itself excluded "humble servant". Fix: report the 18% body-text figure alongside, and include #33 in the replication queue. |
| S13 paper-trail table asymmetry | **Accept for future design** | Doesn't change the outcome. Note it in the report. |
| S14 printed mentions vs pen name | **Accept** | Matches A10. #7's text should say the paper-trail studies test a different question from Price's. |
| S15 paper-trail-2 corrections | **Partly** | Fair: the corrections came from Shakespeare's own misses. A career window that ends at the last printed work would be a fair counterpart. Note this in the report. My §7 sentence ("middle of the field") states the result accurately, and I'll keep it. |
| S16 single coder | **Accept** | The fix is the same as paper-trail-2's: independent blind recodes of the decisive items. |
| S17 "common" threshold | **Accept** | Counting passages by independent authors is better than counting names in one list. Goes into the replication designs. |
| S18 pseudonyms false initials | **Accept** | An unregistered coding choice that decides between two ratings should go the conservative way, or the rating should stay unchanged. Report it as the register's own rule from now on. |
| S19 birth-year | **Accept** | Limit the claim to "this measure". |
| S20 dedications strata | **Partly** | The household/kin point is fair for stratifying the replication. That #33's second limb is untested is true, and should be stated. |
| S21 legal genre | **Partly** | A real confound. A by-genre comparison belongs in any replication. |
| S22 promus short patterns | **Accept** | Report it. Patterns as short as "as is" and "o the" test nothing. |
| S23 Phase I only | **Partly** | True limitation, of unknown direction. It already appears in most reports. Phase II isn't on hand. |
| S24 codes committed late | **Accept** | True of the seven early studies. The remedy is S16's recode. |
| S25 dialect | **Partly** | The control was hard to pass. Its main harm is S8, which is accepted. |
| S26 hyphenation pope | **Accept** | Drop or soften the "pope" sentence. |
| S27 elegies by fame | **Partly** | Good idea for a registered follow-up. It doesn't affect the current result. |
| S28 ever-living coding | **Accept** | Report it. Falls under S2. |
| S29 #53 | **Accept** | Use the study's own sentence. |

## Argument-specific complaints

| # | Verdict | Reason / facts |
|---|---|---|
| A1, A2, A3 | **Accept** | See the structural section. A2's point about the strong form (correct, technical use of law, not frequency) also matches S11. |
| A4 convergence | **Accept** | This is Price's and the SAC's central form of the case, and it's missing. Part of its list is wrong: Susanna *could* sign (✗ "illiterate children"). State it in Price's form and refute it on the merits, including how the gaps compare with the other playwrights' records. |
| A5 #40 dating | **Partly** | Stritmatter and Kositsky did reply to Reedy (K). Equivocation was public before 1606: Southwell's trial was in 1595 (K). Report both. The Fletcher/Wilkins collaborations still support a low rating. The audit decides. |
| A6 #25 | **Accept** | The refutation should concede that no lifetime document says the Stratford man *wrote* the works. The fellows' bequest is an interlineation (K). Steevens attributed the Heminges and Condell epistles to Jonson (K). |
| A7 Westminster | **Accept** | Percival Golding's "lieth buried at Westminster" (K). Add it, with Waugh as the proponent. |
| A8 Swan of Avon | **Accept** | Add it. Soften "places" in #56, #64 and #71. Leland's *Cygnea Cantio* and Hampton Court as "Avon" (? to check). |
| A9 holographs / Hand D | **Accept** | *John a Kent*, *The Captives*, *Believe as You List* and the Trinity *Game at Chess* holograph are all real (K). "Almost none" should name them. The circularity between Hand D and the signatures in #2 is real. |
| A10 Price's criterion | **Accept** | Same as S14. |
| A11 #23 Greene | **Partly** | The plagiarism reading has a respectable history, including Malone (K, roughly). The audit decides. Carry the hedges through #32 and #68 (A36). |
| A12 #15 Jonson | **Accept** | It can't both "make no claim" and "confirm". Put the traditional reading first. |
| A13 #16 | **Accept** | "Nothing … beyond the schoolroom" isn't what the study showed, and the "assumes the conclusion" charge is unfair. |
| A14 #34 | **Partly** | Accept the rating point (same as S2). Reject the jab at Foster's Elegy retraction: it's irrelevant to his reading of this word. |
| A15 #46 Oxford's poems | **Accept** | The date confound applies there too, and the Oxfordian reply on Meres should be given. |
| A16 | **Accept** | Same as S8. |
| A17 Troilus epistle | **Accept** | "Grand possessors" (K). Add it. |
| A18 early dates | **Accept** | Nashe's 1589 "whole Hamlets" (K), Chiljan and *Famous Victories*/Jiménez. Add them as one or two arguments. |
| A19 Hall / Drayton | **Accept** | Hall calls Drayton "an excellent poet" (K). Thomas Greene published verse in 1603 (K). The "no occasion" sentence is too strong. |
| A20 #37 Polonius | **Accept** | The late printing cuts both ways. Add the Reynaldo parallel: Burghley had Thomas watched in Paris (K). |
| A21 #59 Sogliardo | **Accept** | "A boar without a head, rampant" (K). "Nothing … mentions a nobleman" has to go. |
| A22 sources | **Accept** | Seventeen Nir sources is lopsided. Look for the strongest published form of each argument. |
| A23 partisan sources | **Partly** | Fair where McCrea, Shapiro or Nelson is the *only* support for a specific factual claim. Citing them for the orthodox position is fine. Fix the specific cases. |
| A24 framing | **Partly** | Change the front.txt wording to "mainstream scholarship and this register's own studies". Add a "Reply" paragraph only where a published counter-reply exists. That costs little and is fair. |
| A25 #19 Italy | **Partly** | Give Roe's answers on Milan and engage with the named identifications. The Vasari point (that it needs Italian) is fair. |
| A26 Droeshout | **Reject** (revised on checking) | Mary Edmond argued for the elder Droeshout, but Schlueter's archival evidence (Shakespeare Survey 60, 2007) found the elder in London when the portrait's engraver was in Madrid, and supports the younger. The critic had Schlueter backwards. #29 stands. |
| A27 Dugdale sketch | **Accept** | The 1634 sketch survives (K). Say what it shows, and source the dating of the inscription. |
| A28 #5 comparators | **Accept** | Use the same set of writers as Price, or as paper-trail. |
| A29 #13 vs #14 | **Accept** | The ratings are inconsistent with each other; the audit settles it. |
| A30 #39 Geneva Bible | **Accept** | State Stritmatter's statistical claim, and give a sourced critique. |
| A31 #35 lameness | **Partly** | Address Oxford's letters. The "Will" pun does fit a pen name, as the critic says. |
| A32 #26 Folio exclusions | **Accept** | *Pericles* and *Two Noble Kinsmen* undercut it. |
| A33 #52 verge | **Accept** | The verge and coroner argument (Farey) should be stated and answered. |
| A34 #38 "naked" | **Accept, minor** | Give the gloss ("destitute") and answer it. |
| A35 #62 satire | **Accept** | "Did not write personal satire" → "wrote little". |
| A36 hedges | **Accept** | Carry the hedges through. "Early work may survive". |

## Rejected outright

None of the 65 complaints is rejected outright. The parts I reject:
- **A14's ad hominem** about Foster's retraction of the Elegy attribution.
- **A4's "illiterate children"**: Susanna could sign.
- **S7's call to rescore Juvenal**.
- **S1's claim that Thorpe is an X**.
- **S15's charge that the §7 sentence softens the result**.

## Proposed order of work

1. **Commit both critiques and this file** to the repository, under reviews/, as the record.
2. **Text fixes that need no new evidence**, each recorded as a revision of its argument:
   - from the studies list: S8/A16, S19, S26, S29;
   - from the arguments list: A6, A9, A12, A13, A15, A20, A21, A26, A27, A30, A32, A33, A34, A35, A36.
   The facts marked K need a source first.
3. **New arguments**: A4, A7, A8, A17 and A18, numbered 73 onwards.
4. **The registered rating audit**, as described in the structural section.
5. **Registered replications**, each with an independent blind coder: dedications, greece-rome, terence and pseudonyms (S5), then ever-living (S2) and legal accuracy (S11).

## Done, 2026-12-20/21

Steps 1 and 2. Each argument was recorded as its own revision, citing the complaint.

- **Text fixes without outside facts:** #15, #16, #18, #26, #27, #32, #46, #53, #56, #62, #63, #64, #67, #71.
- **Fixes checked against a source first:**
  - #59: the headless boar, from Jonson's _Workes_ (1616) in the corpus.
  - #25: the interlineation in the will.
  - #1 and #2: the surviving author-written playbooks; Greg 1931 and Werstine 2013 added to sources.txt.
  - #30: Dugdale's sketch, whose date is disputed (1634 or about 1649).
  - #37, #38, #39, #52.
- **A26 reversed** on checking (above). #29 unchanged.
- **Not yet done:** A19 (#11) and A28 (#5). Both need a comparison drawn from sources, and wait for step 4.

Step 3. Five arguments added, each in its proponents' form with a refutation, and recorded as new:
- §73: the gaps taken together (A4), rated _moderate_.
- §74: Westminster (A7), rated _weak_.
- §75: the Swan of Avon (A8), rated _weak_.
- §76: the Troilus epistle (A17), rated _weak_.
- §77: early dates (A18), rated _weak_.

These ratings are the analyst's, made before the rating audit, and the audit will cover them like the rest.

Step 4: the rating audit (research/rating-audit), registered 2026-12-21.
- The scale was revised before any rating.
- Two independent raters, Claude Opus 5.5 and Claude Fable 5.1, rated blind.
- Where they differed, the higher rating was adopted.
- Result: 32 ratings rose, 44 stayed and 1 fell (#7, moderate to weak).
- Each change was recorded as its own revision.

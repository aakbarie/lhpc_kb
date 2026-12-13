# Who else does this, and what they add

A survey of products that help health plans and providers work with
regulatory guidance such as the DHCS All Plan Letters, made in December
2026 from the vendors' public pages. None was used hands-on, and prices
are quote-only throughout, so this records what each says it does, not
how well.

## Closest to APL Search

| Product | Who it is for | What it says it does |
| --- | --- | --- |
| Clearpol Insights Pro | Plans | Tracks DHCS and DMHC APLs by name; alerts; requirement extraction; chat with citations; a free app tier |
| Readily | Plans (Kern Health Systems and L.A. Care are named customers) | Policy management with regulatory requirement extraction, mapping requirements to a plan's own policies, and gap analysis |
| Plans' own APL pages (L.A. Care, Alliance, Blue Shield Promise) | Their network providers | Lists of APLs with status and short summaries, one plan at a time |

## Broader regulatory and policy platforms

- **Regulatory change management:** Regology, youCompli, Wolters Kluwer
  MediRegs (redlines and as-of views, federal sources), FiscalNote and
  LexisNexis, Compliance.ai, Ascent, Norm Ai.
- **Policy management for plans and providers:** MedHOK, PowerDMS,
  PolicyStat, MCN, Lucidoc, Healthicity.
- **Payer policy lookup for providers:** Policy Reporter, Find-A-Code,
  AAPC Codify, Optum and MCG criteria, Availity.
- **AI assistants over payer policy:** Calvient PolicyBot, Doximity
  PayerProof, AArete.

## The layers they add on top of search

| Layer | What it is | Feasible here |
| --- | --- | --- |
| Alerts | A digest when DHCS issues or supersedes a letter | Yes: the manifest refresh already finds new letters; an RSS feed or email digest is small |
| Redlines | What changed between a letter and the one it replaced | Yes: the supersession graph names both letters; a page-aligned diff is the work |
| Requirement extraction | Each "must" and "shall", with its deadline and who owns it | Yes, by rule first: the sentences are formulaic; a model can be optional, as with answers |
| Applicability | Which provider types and programs a letter applies to | Yes: tags from the program map and the letters' own "applies to" language |
| Policy mapping and gap analysis | Linking each requirement to the plan policy that implements it | Later: needs the plan policy corpora (see policy-graph.md, which already mines APL citations from plan documents) |
| Task tracking and audit trail | Assigning and evidencing implementation | Out of scope for a search tool |
| Cited Q&A | A written answer with citations | Done: optional, any provider, citations checked |
| API and export | Results as CSV or JSON for other systems | Yes: search_letters() already returns a data frame |

## Where the gap is

- **Providers, across plans.** The products above sell to plans. A
  provider contracted with several Medi-Cal plans has no one place to ask
  what DHCS requires, which letter is in force, and how each plan
  implements it.
- **Currency as a first-class answer.** "Is this letter still in effect"
  and "what applied in 2019" are answered by the supersession graph here.
  The as-of views the survey found are for federal sources.
- **Medi-Cal in payer-policy tools.** The provider-facing policy tools
  centre on Medicare and commercial payers.
- **Price.** Every APL product found is sold by quote. A tool that runs on
  a laptop or a small server, on public letters, with no per-seat cost, is
  a different offer.

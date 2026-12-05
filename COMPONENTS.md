# Model components by variant

`FVS --variant=xx` selects one of 24 defaults. Each default binds one
implementation for every dispatched routine, so two variants that share an
implementation run the same code with their own species order and
coefficients. This page shows which equations each default uses for the
named components, which donors a run may substitute, and when a
substitution is a defensible research choice.

For a particular run, `--component-config=FILE` prints the startup report.
It lists every component, the variant that supplies it and the species
mapping. An empty file reports the defaults.
[Component configuration](MODERNIZATION_PLAN.md#conditional-follow-on-a-configurable-components-stage-b)

The tables between `BEGIN GENERATED` and `END GENERATED` markers are
produced from the Fortran sources by
`python3 -B tests/parity/component_tables.py --write`. Without `--write`,
the same script fails if any table no longer matches the code. Edit the
text around the tables by hand.

## Components of each default

Each cell names the routine that the default runs. A suffix usually names
the variant where the code originated. `_VBASE`, `_BASE`, `_VIE`, `_LS`,
`_ESTB` and `_STRP` mark code shared by several variants. Shared code
selects coefficients, and sometimes equation branches, by the variant's
own code and species index.

- **Height-diameter** is the inventory equation that dubs missing heights
  and estimates diameters of regeneration from height. FVS uses it when the
  default does not calibrate its Wykoff equation for a species (see the
  `NOHTDREG` keyword). "None" means the default dubs heights only with its
  calibrated Wykoff equations.
- **Mortality** names the kernel inside the shared `MORTS` routine, with
  the variant's mortality adjustment routine where it has one. `MORSDI`
  is the stand-density-index method, `MORPRG` the Prognosis method and
  `MORPAC` the Pacific Northwest method. `MORBC` and `MORON` are the
  Canadian methods. Kernels contain further variant-specific branches.
- **Establishment** is the full establishment model (`ESTAB_ESTB`), the
  partial model for planting and sprouting (`ESTAB_STRP`), or the Lake
  States or Alaska model.
- **Fire tables** and **snag tables** come from the species rows that
  the fire model's variant initializer (`FMVINIT_`) sets. The snag column
  also names the snag-fall routine.
- **Diameter growth** names the equation family inside the shared `DGF`
  routine. Each family holds its variants' original equations and
  coefficients.

Volume is not listed. Volume equations are selected through keywords and
NVEL, as before. Each component also uses supporting routines, such as
small-tree growth and crown-ratio constants. The last table lists every
dispatched routine.

<!-- BEGIN GENERATED: defaults -->
| Variant | Bark ratio | Crown width | Height-diameter | Crown ratio | Mortality | Establishment | Fire tables | Snag tables and fall | Diameter growth | Height growth |
|---|---|---|---|---|---|---|---|---|---|---|
| AK | `BRATIO_AK` | `CWCALC_VIE` | `HTDBH_PN` | `CROWN_AK` | `MORTS_AK` | `ESTAB_AK` | `FMVINIT_AK` | `FMVINIT_AK` + `FMSFALL_PN` | `DGFAK` | `HTGF_AK` |
| BC | `BRATIO_VBASE` | `CWCALC_VIE` | none | `CROWN_BC` | `MORBC` | `ESTAB_STRP` | `FMVINIT_BC` | `FMVINIT_BC` + `FMSFALL_BASE` | `DGFBC` | `HTGF_BC` |
| BM | `BRATIO_BM` | `CWCALC_VIE` | `HTDBH_BM` | `CROWN_BM` | `MORSDI` | `ESTAB_STRP` | `FMVINIT_BM` | `FMVINIT_BM` + `FMSFALL_PN` | `DGFBM` | `HTGF_BM` |
| CA | `BRATIO_CA` | `CWCALC_VIE` | `HTDBH_CA` | `CROWN_CA` | `MORSDI` + `VARMRT_CA` | `ESTAB_STRP` | `FMVINIT_CA` | `FMVINIT_CA` + `FMSFALL_BASE` | `DGFPAC` | `HTGF_CA` |
| CI | `BRATIO_CI` | `CWCALC_VIE` | none | `CROWN_CI` | `MORPRG` | `ESTAB_ESTB` | `FMVINIT_CI` | `FMVINIT_CI` + `FMSFALL_BASE` | `DGFCI` | `HTGF_CI` |
| CR | `BRATIO_CR` | `CWCALC_VIE` | none | `CROWN_CR` | `MORSDI` + `VARMRT_CR` | `ESTAB_STRP` | `FMVINIT_CR` | `FMVINIT_CR` + `FMSFALL_VUT` | `DGFCR` | `HTGF_CR` |
| CS | `BRATIO_KT` | `CWCALC_LS` | `HTDBH_CS` | `CROWN_CS` | `MORSDI` + `VARMRT_VBASE` | `ESTAB_LS` | `FMVINIT_CS` | `FMVINIT_CS` + `FMSFALL_BASE` | `DGFCLS` | `HTGF_LS` |
| EC | `BRATIO_EC` | `CWCALC_VIE` | `HTDBH_EC` | `CROWN_EC` | `MORSDI` + `VARMRT_EC` | `ESTAB_STRP` | `FMVINIT_EC` | `FMVINIT_EC` + `FMSFALL_PN` | `DGFEC` | `HTGF_EC` |
| EM | `BRATIO_VBASE` | `CWCALC_VIE` | none | `CROWN_EM` | `MORSDI` | `ESTAB_ESTB` | `FMVINIT_EM` | `FMVINIT_EM` + `FMSFALL_EM` | `DGFIE` | `HTGF_EM` |
| IE | `BRATIO_VBASE` | `CWCALC_VIE` | none | `CROWN_IE` | `MORPRG` | `ESTAB_ESTB` | `FMVINIT_IE` | `FMVINIT_IE` + `FMSFALL_BASE` | `DGFIE` | `HTGF_IE` |
| KT | `BRATIO_KT` | `CWCALC_VIE` | none | `CROWN_KT` | `MORPRG` | `ESTAB_ESTB` | `FMVINIT_KT` | `FMVINIT_KT` + `FMSFALL_BASE` | `DGFKT` | `HTGF_KT` |
| LS | `BRATIO_LS` | `CWCALC_LS` | `HTDBH_LS` | `CROWN_LS` | `MORSDI` + `VARMRT_VBASE` | `ESTAB_LS` | `FMVINIT_LS` | `FMVINIT_LS` + `FMSFALL_LS` | `DGFCLS` | `HTGF_LS` |
| NC | `BRATIO_NC` | `CWCALC_VIE` | `HTDBH_NC` | `CROWN_NC` | `MORSDI` | `ESTAB_STRP` | `FMVINIT_NC` | `FMVINIT_NC` + `FMSFALL_BASE` | `DGFNC` | `HTGF_NC` |
| NE | `BRATIO_KT` | `CWCALC_LS` | `HTDBH_NE` | `CROWN_NE` | `MORSDI` + `VARMRT_VBASE` | `ESTAB_LS` | `FMVINIT_NE` | `FMVINIT_NE` + `FMSFALL_NE` | `DGFNE` | `HTGF_LS` |
| OC | `BRATIO_CA` | `CWCALC_VIE` | `HTDBH_CA` | `CROWN_CA` | `MORSDI` + `VARMRT_CA` | `ESTAB_STRP` | `FMVINIT_CA` | `FMVINIT_CA` + `FMSFALL_BASE` | `DGFPAC` | `HTGF_OC` |
| ON | `BRATIO_ON` | `CWCALC_LS` | `HTDBH_LS` | `CROWN_ON` | `MORON` + `VARMRT_ON` | `ESTAB_STRP` | `FMVINIT_LS` | `FMVINIT_LS` + `FMSFALL_LS` | `DGFON` | `HTGF_ON` |
| OP | `BRATIO_PN` | `CWCALC_VIE` | `HTDBH_PN` | `CROWN_PN` | `MORPAC` | `ESTAB_STRP` | `FMVINIT_BASE` | `FMVINIT_BASE` + `FMSFALL_PN` | `DGFPAC` | `HTGF_OP` |
| PN | `BRATIO_PN` | `CWCALC_VIE` | `HTDBH_PN` | `CROWN_PN` | `MORPAC` | `ESTAB_STRP` | `FMVINIT_BASE` | `FMVINIT_BASE` + `FMSFALL_PN` | `DGFPAC` | `HTGF_WC` |
| SN | `BRATIO_SN` | `CWCALC_LS` | `HTDBH_SN` | `CROWN_SN` | `MORSDI` + `VARMRT_SN` | `ESTAB_STRP` | `FMVINIT_SN` | `FMVINIT_SN` + `FMSFALL_BASE` | `DGFSN` | `HTGF_SN` |
| SO | `BRATIO_SO` | `CWCALC_VIE` | `HTDBH_SO` | `CROWN_SO` | `MORSDI` | `ESTAB_STRP` | `FMVINIT_SO` | `FMVINIT_SO` + `FMSFALL_SO` | `DGFSO` | `HTGF_SO` |
| TT | `BRATIO_TT` | `CWCALC_VIE` | none | `CROWN_TT` | `MORSDI` | `ESTAB_STRP` | `FMVINIT_TT` | `FMVINIT_TT` + `FMSFALL_VUT` | `DGFTU` | `HTGF_TT` |
| UT | `BRATIO_UT` | `CWCALC_VIE` | none | `CROWN_UT` | `MORSDI` | `ESTAB_STRP` | `FMVINIT_UT` | `FMVINIT_UT` + `FMSFALL_VUT` | `DGFTU` | `HTGF_UT` |
| WC | `BRATIO_WC` | `CWCALC_VIE` | `HTDBH_WC` | `CROWN_PN` | `MORPAC` | `ESTAB_STRP` | `FMVINIT_BASE` | `FMVINIT_BASE` + `FMSFALL_PN` | `DGFPAC` | `HTGF_WC` |
| WS | `BRATIO_WS` | `CWCALC_VIE` | `HTDBH_WS` | `CROWN_WS` | `MORSDI` + `VARMRT_WS` | `ESTAB_STRP` | `FMVINIT_WS` | `FMVINIT_WS` + `FMSFALL_BASE` | `DGFWS` | `HTGF_WS` |
<!-- END GENERATED: defaults -->

## Selecting donors

Put `component=XX` lines in the component configuration file to take a
component from donor variant `XX`, for example `crown-width=BM`. The base
variant keeps its species order, dimensions, keywords and every other
component. FVS maps each base species to a donor species through FIA and
PLANTS codes and the donor's own surrogate rules. Inspect the mapping with
`FVS --species-crosswalk=BASE,DONOR`. For an unmapped row, add
`component-surrogate=BASE_INDEX:DONOR_CODE` or a donor index after the
colon. The BM, PN, SO and WC height-diameter equations select coefficients
by forest, so they also need `height-diameter-location=FOREST_CODE`, using
one of the codes listed below. Donor runs cannot use `--stoppoint` or
`--restart`.

Only qualified components accept a donor. A donor qualifies when its
equation or table row depends only on the mapped species, the caller's
arguments and a stated location, and a direct check matches it with the
donor's own result. Crown ratio, mortality, establishment, diameter growth
and height growth process the whole tree list. They read the base's species
groups, stand arrays and habitat codes, so none of them accepts a donor.
[Qualification](MODERNIZATION_PLAN.md#conditional-follow-on-a-configurable-components-stage-b)

<!-- BEGIN GENERATED: donors -->
| Component | Qualified donors | Location input | Bases without donors |
|---|---|---|---|
| `bark-ratio` | BM, KT |  | none |
| `crown-width` | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN |  | none |
| `height-diameter` | BM, CA, NC, PN, SO, WC, WS | BM: 604, 607, 614, 616, 619; PN: 609, 612, 800, 708, 709, 712; SO: 601, 602, 620, 505, 506, 509, 511, 701, 514, 799, 702; WC: 603, 605, 606, 610, 615, 618, 708, 709, 710, 711, 613 | BC, CI, CR, EM, IE, KT, TT, UT |
| `crown` | none | | all |
| `mortality` | none | | all |
| `establishment` | none | | all |
| `fire` | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |  | CS, LS, NE, ON, SN |
| `snags` | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |  | CS, LS, NE, ON, SN |
| `diameter-growth` | none | | all |
| `height-growth` | none | | all |
<!-- END GENERATED: donors -->

The donors that each base accepts. A listed donor may still need
surrogate lines for base species that the crosswalk leaves unmapped.

<!-- BEGIN GENERATED: bases -->
| Base | `bark-ratio` | `height-diameter` | `crown-width` | `fire` | `snags` |
|---|---|---|---|---|---|
| AK | BM, KT | BM, CA, NC, PN, SO, WC, WS | BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| BC | BM, KT | none | AK, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| BM | KT | CA, NC, PN, SO, WC, WS | AK, BC, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| CA | BM, KT | BM, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| CI | BM, KT | none | AK, BC, BM, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| CR | BM, KT | none | AK, BC, BM, CI, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, EC, EM, IE, KT, NC, TT, UT, WS |
| CS | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, LS, NE, ON, SN | none | none |
| EC | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EM, IE, KT, NC, TT, UT, WS |
| EM | BM, KT | none | AK, BC, BM, CI, CR, EC, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, IE, KT, NC, TT, UT, WS |
| IE | BM, KT | none | AK, BC, BM, CI, CR, EC, EM, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, KT, NC, TT, UT, WS |
| KT | BM | none | AK, BC, BM, CI, CR, EC, EM, IE, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, NC, TT, UT, WS |
| LS | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, NE, ON, SN | none | none |
| NC | BM, KT | BM, CA, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, TT, UT, WS |
| NE | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, ON, SN | none | none |
| OC | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| ON | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, SN | none | none |
| OP | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| PN | BM, KT | BM, CA, NC, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| SN | BM, KT | BM, CA, NC, PN, SO, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON | none | none |
| SO | BM, KT | BM, CA, NC, PN, WC, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| TT | BM, KT | none | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, UT, WS |
| UT | BM, KT | none | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, WS |
| WC | BM, KT | BM, CA, NC, PN, SO, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT, WS |
| WS | BM, KT | BM, CA, NC, PN, SO, WC | AK, BC, BM, CI, CR, EC, EM, IE, KT, OP, PN, TT, UT, WC, CS, LS, NE, ON, SN | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT | AK, BC, BM, CI, CR, EC, EM, IE, KT, NC, TT, UT |
<!-- END GENERATED: bases -->

## When an override is defensible

A donor component is a research comparison, not a calibrated model. Treat
the default run as the reference and report both.

- **Keep the configuration with the results.** Save the configuration
  file and the startup report, which records every donor and species
  mapping.
- **Choose donors from similar forests.** A donor fitted to nearby forests
  with similar species and site conditions is easier to justify than a
  distant one. For a forest-specific height-diameter donor, name the
  donor forest closest to the stand in climate and composition. The stand's
  own forest code does not choose it.
- **Check the species mapping.** Rows matched by both FIA and PLANTS
  codes are the same taxon. Rows resolved by surrogate rules or by a named
  surrogate substitute another species' equation. Check how much of the
  stand's basal area or trees uses such rows.
- **Stay within the donor's data.** Donor equations were fitted to the
  donor's inventory and size range. Diameters, heights and locations
  outside that range extrapolate.
- **Follow the effects through the model.** Bark ratio sets inside-bark
  diameters for growth and volume. Height-diameter changes dubbed heights
  and regeneration diameters, which then enter growth and volume. Crown
  width sets canopy cover and crown profiles. In CS, LS, NE, ON and SN it
  also sets the open-grown crown competition factor used by growth.
- **Remember what is not replaced.** The base's fire and snag equations
  interpret the donor's table rows, so a fire or snag donor changes values
  but not equation forms. Western crown-width donors apply Region 6 forest
  factors from the stand's own national forest code, and none elsewhere.
- **Allow for self-calibration.** FVS calibrates some equations, such as
  diameter growth and the Wykoff height-diameter equation, to the input
  data. Bark ratio, crown width and the fire and snag tables are not
  calibrated, so any donor bias passes straight into the results.

An override is not a way to correct a default thought to be wrong, or to
tune a projection toward observations without independent validation.

## Changing a default

Changing the implementation a default binds, or the coefficients and table
values it uses, changes the model for every user of that variant. Make
such a change separately from Stage B work and document it as a model
change: state the evidence, the affected variants and species, and the
expected effect on projections. The regression suite compares every
default with fixed references, so the change must also re-establish those
references and record why their results differ.

## Implementations and source files

<!-- BEGIN GENERATED: implementations -->
| Implementation | Variants | Source |
|---|---|---|
| `BRATIO_AK` | AK | [ak/bratio_ak_mod.f90](ak/bratio_ak_mod.f90) |
| `BRATIO_BM` | BM | [bm/bratio_bm_mod.f90](bm/bratio_bm_mod.f90) |
| `BRATIO_CA` | CA, OC | [ca/bratio_ca_mod.f90](ca/bratio_ca_mod.f90) |
| `BRATIO_CI` | CI | [ci/bratio_ci_mod.f90](ci/bratio_ci_mod.f90) |
| `BRATIO_CR` | CR | [cr/bratio_cr_mod.f90](cr/bratio_cr_mod.f90) |
| `BRATIO_EC` | EC | [ec/bratio_ec_mod.f90](ec/bratio_ec_mod.f90) |
| `BRATIO_KT` | CS, KT, NE | [kt/bratio_kt_mod.f90](kt/bratio_kt_mod.f90) |
| `BRATIO_LS` | LS | [ls/bratio_ls_mod.f90](ls/bratio_ls_mod.f90) |
| `BRATIO_NC` | NC | [nc/bratio_nc_mod.f90](nc/bratio_nc_mod.f90) |
| `BRATIO_ON` | ON | [canada/on/bratio_on_mod.f90](canada/on/bratio_on_mod.f90) |
| `BRATIO_PN` | OP, PN | [pn/bratio_pn_mod.f90](pn/bratio_pn_mod.f90) |
| `BRATIO_SN` | SN | [sn/bratio_sn_mod.f90](sn/bratio_sn_mod.f90) |
| `BRATIO_SO` | SO | [so/bratio_so_mod.f90](so/bratio_so_mod.f90) |
| `BRATIO_TT` | TT | [tt/bratio_tt_mod.f90](tt/bratio_tt_mod.f90) |
| `BRATIO_UT` | UT | [ut/bratio_ut_mod.f90](ut/bratio_ut_mod.f90) |
| `BRATIO_VBASE` | BC, EM, IE | [vbase/bratio_vbase_mod.f90](vbase/bratio_vbase_mod.f90) |
| `BRATIO_WC` | WC | [wc/bratio_wc_mod.f90](wc/bratio_wc_mod.f90) |
| `BRATIO_WS` | WS | [ws/bratio_ws_mod.f90](ws/bratio_ws_mod.f90) |
| `CROWN_AK` | AK | [ak/crown_ak_mod.f90](ak/crown_ak_mod.f90) |
| `CROWN_BC` | BC | [canada/bc/crown_bc_mod.f90](canada/bc/crown_bc_mod.f90) |
| `CROWN_BM` | BM | [bm/crown_bm_mod.f90](bm/crown_bm_mod.f90) |
| `CROWN_CA` | CA, OC | [vbase/crown_ca_mod.f90](vbase/crown_ca_mod.f90) |
| `CROWN_CI` | CI | [ci/crown_ci_mod.f90](ci/crown_ci_mod.f90) |
| `CROWN_CR` | CR | [cr/crown_cr_mod.f90](cr/crown_cr_mod.f90) |
| `CROWN_CS` | CS | [cs/crown_cs_mod.f90](cs/crown_cs_mod.f90) |
| `CROWN_EC` | EC | [ec/crown_ec_mod.f90](ec/crown_ec_mod.f90) |
| `CROWN_EM` | EM | [em/crown_em_mod.f90](em/crown_em_mod.f90) |
| `CROWN_IE` | IE | [ie/crown_ie_mod.f90](ie/crown_ie_mod.f90) |
| `CROWN_KT` | KT | [kt/crown_kt_mod.f90](kt/crown_kt_mod.f90) |
| `CROWN_LS` | LS | [ls/crown_ls_mod.f90](ls/crown_ls_mod.f90) |
| `CROWN_NC` | NC | [nc/crown_nc_mod.f90](nc/crown_nc_mod.f90) |
| `CROWN_NE` | NE | [ne/crown_ne_mod.f90](ne/crown_ne_mod.f90) |
| `CROWN_ON` | ON | [canada/on/crown_on_mod.f90](canada/on/crown_on_mod.f90) |
| `CROWN_PN` | OP, PN, WC | [vbase/crown_pn_mod.f90](vbase/crown_pn_mod.f90) |
| `CROWN_SN` | SN | [sn/crown_sn_mod.f90](sn/crown_sn_mod.f90) |
| `CROWN_SO` | SO | [so/crown_so_mod.f90](so/crown_so_mod.f90) |
| `CROWN_TT` | TT | [tt/crown_tt_mod.f90](tt/crown_tt_mod.f90) |
| `CROWN_UT` | UT | [ut/crown_ut_mod.f90](ut/crown_ut_mod.f90) |
| `CROWN_WS` | WS | [ws/crown_ws_mod.f90](ws/crown_ws_mod.f90) |
| `CWCALC_LS` | CS, LS, NE, ON, SN | [vbase/cwcalc_ls_mod.f90](vbase/cwcalc_ls_mod.f90) |
| `CWCALC_VIE` | AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS | [vie/cwcalc_vie_mod.f90](vie/cwcalc_vie_mod.f90) |
| `DGFAK` | AK | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFBC` | BC | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFBM` | BM | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFCI` | CI | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFCLS` | CS, LS | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFCR` | CR | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFEC` | EC | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFIE` | EM, IE | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFKT` | KT | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFNC` | NC | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFNE` | NE | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFON` | ON | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFPAC` | CA, OC, OP, PN, WC | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFSN` | SN | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFSO` | SO | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFTU` | TT, UT | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `DGFWS` | WS | [vbase/dgf_mod.f90](vbase/dgf_mod.f90) |
| `ESTAB_AK` | AK | [ak/estab_ak_mod.f90](ak/estab_ak_mod.f90) |
| `ESTAB_ESTB` | CI, EM, IE, KT | [estb/estab_estb_mod.f90](estb/estab_estb_mod.f90) |
| `ESTAB_LS` | CS, LS, NE | [ls/estab_ls_mod.f90](ls/estab_ls_mod.f90) |
| `ESTAB_STRP` | BC, BM, CA, CR, EC, NC, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS | [strp/estab_strp_mod.f90](strp/estab_strp_mod.f90) |
| `FMSFALL_BASE` | BC, CA, CI, CS, IE, KT, NC, OC, SN, WS | [fire/base/fmsfall_base_mod.f90](fire/base/fmsfall_base_mod.f90) |
| `FMSFALL_EM` | EM | [fire/em/fmsfall_em_mod.f90](fire/em/fmsfall_em_mod.f90) |
| `FMSFALL_LS` | LS, ON | [fire/ls/fmsfall_ls_mod.f90](fire/ls/fmsfall_ls_mod.f90) |
| `FMSFALL_NE` | NE | [fire/ne/fmsfall_ne_mod.f90](fire/ne/fmsfall_ne_mod.f90) |
| `FMSFALL_PN` | AK, BM, EC, OP, PN, WC | [fire/pn/fmsfall_pn_mod.f90](fire/pn/fmsfall_pn_mod.f90) |
| `FMSFALL_SO` | SO | [fire/so/fmsfall_so_mod.f90](fire/so/fmsfall_so_mod.f90) |
| `FMSFALL_VUT` | CR, TT, UT | [fire/vut/fmsfall_vut_mod.f90](fire/vut/fmsfall_vut_mod.f90) |
| `FMVINIT_AK` | AK | [fire/ak/fmvinit_ak_mod.f90](fire/ak/fmvinit_ak_mod.f90) |
| `FMVINIT_BASE` | OP, PN, WC | [fire/base/fmvinit_base_mod.f90](fire/base/fmvinit_base_mod.f90) |
| `FMVINIT_BC` | BC | [canada/fire/bc/fmvinit_bc_mod.f90](canada/fire/bc/fmvinit_bc_mod.f90) |
| `FMVINIT_BM` | BM | [fire/bm/fmvinit_bm_mod.f90](fire/bm/fmvinit_bm_mod.f90) |
| `FMVINIT_CA` | CA, OC | [fire/ca/fmvinit_ca_mod.f90](fire/ca/fmvinit_ca_mod.f90) |
| `FMVINIT_CI` | CI | [fire/ci/fmvinit_ci_mod.f90](fire/ci/fmvinit_ci_mod.f90) |
| `FMVINIT_CR` | CR | [fire/cr/fmvinit_cr_mod.f90](fire/cr/fmvinit_cr_mod.f90) |
| `FMVINIT_CS` | CS | [fire/cs/fmvinit_cs_mod.f90](fire/cs/fmvinit_cs_mod.f90) |
| `FMVINIT_EC` | EC | [fire/ec/fmvinit_ec_mod.f90](fire/ec/fmvinit_ec_mod.f90) |
| `FMVINIT_EM` | EM | [fire/em/fmvinit_em_mod.f90](fire/em/fmvinit_em_mod.f90) |
| `FMVINIT_IE` | IE | [fire/ie/fmvinit_ie_mod.f90](fire/ie/fmvinit_ie_mod.f90) |
| `FMVINIT_KT` | KT | [fire/kt/fmvinit_kt_mod.f90](fire/kt/fmvinit_kt_mod.f90) |
| `FMVINIT_LS` | LS, ON | [fire/ls/fmvinit_ls_mod.f90](fire/ls/fmvinit_ls_mod.f90) |
| `FMVINIT_NC` | NC | [fire/nc/fmvinit_nc_mod.f90](fire/nc/fmvinit_nc_mod.f90) |
| `FMVINIT_NE` | NE | [fire/ne/fmvinit_ne_mod.f90](fire/ne/fmvinit_ne_mod.f90) |
| `FMVINIT_SN` | SN | [fire/sn/fmvinit_sn_mod.f90](fire/sn/fmvinit_sn_mod.f90) |
| `FMVINIT_SO` | SO | [fire/so/fmvinit_so_mod.f90](fire/so/fmvinit_so_mod.f90) |
| `FMVINIT_TT` | TT | [fire/tt/fmvinit_tt_mod.f90](fire/tt/fmvinit_tt_mod.f90) |
| `FMVINIT_UT` | UT | [fire/ut/fmvinit_ut_mod.f90](fire/ut/fmvinit_ut_mod.f90) |
| `FMVINIT_WS` | WS | [fire/ws/fmvinit_ws_mod.f90](fire/ws/fmvinit_ws_mod.f90) |
| `HTDBH_BM` | BM | [bm/htdbh_bm_mod.f90](bm/htdbh_bm_mod.f90) |
| `HTDBH_CA` | CA, OC | [ca/htdbh_ca_mod.f90](ca/htdbh_ca_mod.f90) |
| `HTDBH_CS` | CS | [cs/htdbh_cs_mod.f90](cs/htdbh_cs_mod.f90) |
| `HTDBH_EC` | EC | [ec/htdbh_ec_mod.f90](ec/htdbh_ec_mod.f90) |
| `HTDBH_LS` | LS, ON | [vbase/htdbh_ls_mod.f90](vbase/htdbh_ls_mod.f90) |
| `HTDBH_NC` | NC | [nc/htdbh_nc_mod.f90](nc/htdbh_nc_mod.f90) |
| `HTDBH_NE` | NE | [ne/htdbh_ne_mod.f90](ne/htdbh_ne_mod.f90) |
| `HTDBH_PN` | AK, OP, PN | [pn/htdbh_pn_mod.f90](pn/htdbh_pn_mod.f90) |
| `HTDBH_SN` | SN | [sn/htdbh_sn_mod.f90](sn/htdbh_sn_mod.f90) |
| `HTDBH_SO` | SO | [so/htdbh_so_mod.f90](so/htdbh_so_mod.f90) |
| `HTDBH_WC` | WC | [wc/htdbh_wc_mod.f90](wc/htdbh_wc_mod.f90) |
| `HTDBH_WS` | WS | [ws/htdbh_ws_mod.f90](ws/htdbh_ws_mod.f90) |
| `HTGF_AK` | AK | [ak/htgf_ak_mod.f90](ak/htgf_ak_mod.f90) |
| `HTGF_BC` | BC | [canada/bc/htgf_bc_mod.f90](canada/bc/htgf_bc_mod.f90) |
| `HTGF_BM` | BM | [bm/htgf_bm_mod.f90](bm/htgf_bm_mod.f90) |
| `HTGF_CA` | CA | [ca/htgf_ca_mod.f90](ca/htgf_ca_mod.f90) |
| `HTGF_CI` | CI | [ci/htgf_ci_mod.f90](ci/htgf_ci_mod.f90) |
| `HTGF_CR` | CR | [cr/htgf_cr_mod.f90](cr/htgf_cr_mod.f90) |
| `HTGF_EC` | EC | [ec/htgf_ec_mod.f90](ec/htgf_ec_mod.f90) |
| `HTGF_EM` | EM | [em/htgf_em_mod.f90](em/htgf_em_mod.f90) |
| `HTGF_IE` | IE | [ie/htgf_ie_mod.f90](ie/htgf_ie_mod.f90) |
| `HTGF_KT` | KT | [kt/htgf_kt_mod.f90](kt/htgf_kt_mod.f90) |
| `HTGF_LS` | CS, LS, NE | [vbase/htgf_ls_mod.f90](vbase/htgf_ls_mod.f90) |
| `HTGF_NC` | NC | [nc/htgf_nc_mod.f90](nc/htgf_nc_mod.f90) |
| `HTGF_OC` | OC | [oc/htgf_oc_mod.f90](oc/htgf_oc_mod.f90) |
| `HTGF_ON` | ON | [canada/on/htgf_on_mod.f90](canada/on/htgf_on_mod.f90) |
| `HTGF_OP` | OP | [op/htgf_op_mod.f90](op/htgf_op_mod.f90) |
| `HTGF_SN` | SN | [sn/htgf_sn_mod.f90](sn/htgf_sn_mod.f90) |
| `HTGF_SO` | SO | [so/htgf_so_mod.f90](so/htgf_so_mod.f90) |
| `HTGF_TT` | TT | [tt/htgf_tt_mod.f90](tt/htgf_tt_mod.f90) |
| `HTGF_UT` | UT | [ut/htgf_ut_mod.f90](ut/htgf_ut_mod.f90) |
| `HTGF_WC` | PN, WC | [wc/htgf_wc_mod.f90](wc/htgf_wc_mod.f90) |
| `HTGF_WS` | WS | [ws/htgf_ws_mod.f90](ws/htgf_ws_mod.f90) |
| `MORBC` | BC | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `MORON` | ON | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `MORPAC` | OP, PN, WC | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `MORPRG` | CI, IE, KT | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `MORSDI` | BM, CA, CR, CS, EC, EM, LS, NC, NE, OC, SN, SO, TT, UT, WS | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `MORTS_AK` | AK | [ak/morts_ak_mod.f90](ak/morts_ak_mod.f90) |
| `MORTS_VBASE` | BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS | [vbase/morts_vbase_mod.f90](vbase/morts_vbase_mod.f90) |
| `VARMRT_CA` | CA, OC | [ca/varmrt_ca_mod.f90](ca/varmrt_ca_mod.f90) |
| `VARMRT_CR` | CR | [cr/varmrt_cr_mod.f90](cr/varmrt_cr_mod.f90) |
| `VARMRT_EC` | EC | [ec/varmrt_ec_mod.f90](ec/varmrt_ec_mod.f90) |
| `VARMRT_ON` | ON | [canada/on/varmrt_on_mod.f90](canada/on/varmrt_on_mod.f90) |
| `VARMRT_SN` | SN | [sn/varmrt_sn_mod.f90](sn/varmrt_sn_mod.f90) |
| `VARMRT_VBASE` | CS, LS, NE | [vbase/varmrt_vbase_mod.f90](vbase/varmrt_vbase_mod.f90) |
| `VARMRT_WS` | WS | [ws/varmrt_ws_mod.f90](ws/varmrt_ws_mod.f90) |
<!-- END GENERATED: implementations -->

## All dispatched routines

Every routine that differs between defaults is dispatched, and its
implementation is chosen when the variant is selected. Routines marked
`unbound` are not called by that variant.

<details>
<summary>Implementations of each dispatched routine</summary>

<!-- BEGIN GENERATED: families -->
| Family | Implementation: variants |
|---|---|
| `ASSPTN` | `ASSPTN_VESTB`: AK, CI, EM, IE, KT; `ASSPTN_VSTRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `AUTSTK` | `AUTSTK_CR`: CR; `AUTSTK_CS`: CS; `AUTSTK_IE`: AK, BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC, WS; `AUTSTK_LS`: LS; `AUTSTK_NE`: NE; `AUTSTK_ON`: ON |
| `BADIST` | `BADIST_CR`: CR, EM, IE, TT, UT; `BADIST_NE`: NE; `unbound`: AK, BC, BM, CA, CI, CS, EC, KT, LS, NC, OC, ON, OP, PN, SN, SO, WC, WS |
| `BALMOD_ARGS3` | `BALMOD_NE`: NE; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `BALMOD_ARGS6` | `BALMOD_CS`: CS; `BALMOD_LS`: LS; `BALMOD_ON`: ON; `unbound`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `BFVOL` | `BFVOL_BM`: BM; `BFVOL_EM`: EM; `BFVOL_IE`: IE; `BFVOL_LS`: CS, LS, NE, ON, SN; `BFVOL_NC`: NC; `BFVOL_SO`: SO; `BFVOL_UT`: TT, UT; `BFVOL_VBASE`: CI, EC, KT, WS; `BFVOL_WC`: AK, CA, CR, OC, OP, PN, WC; `unbound`: BC |
| `BRATIO` | `BRATIO_AK`: AK; `BRATIO_BM`: BM; `BRATIO_CA`: CA, OC; `BRATIO_CI`: CI; `BRATIO_CR`: CR; `BRATIO_EC`: EC; `BRATIO_KT`: CS, KT, NE; `BRATIO_LS`: LS; `BRATIO_NC`: NC; `BRATIO_ON`: ON; `BRATIO_PN`: OP, PN; `BRATIO_SN`: SN; `BRATIO_SO`: SO; `BRATIO_TT`: TT; `BRATIO_UT`: UT; `BRATIO_VBASE`: BC, EM, IE; `BRATIO_WC`: WC; `BRATIO_WS`: WS |
| `CCFCAL` | `CCFCAL_AK`: AK; `CCFCAL_BC`: BC; `CCFCAL_BM`: BM; `CCFCAL_CA`: CA, OC; `CCFCAL_CI`: CI; `CCFCAL_CR`: CR; `CCFCAL_EC`: EC; `CCFCAL_EM`: EM; `CCFCAL_IE`: IE; `CCFCAL_KT`: KT; `CCFCAL_LS`: CS, LS, NE, ON, SN; `CCFCAL_NC`: NC; `CCFCAL_PN`: OP, PN; `CCFCAL_SO`: SO; `CCFCAL_TT`: TT; `CCFCAL_UT`: UT; `CCFCAL_WC`: WC; `CCFCAL_WS`: WS |
| `CFTOPK` | `CFTOPK_IE`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `CFTOPK_KT`: KT |
| `CFVOL` | `CFVOL_BC`: BC; `CFVOL_IE`: AK, BM, CA, CI, CR, EC, EM, IE, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CFVOL_KT`: KT; `CFVOL_LS`: CS, LS, NE, ON, SN |
| `CLACTV` | `CLACTV_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLACTV_STUB`: AK, CS, LS, NE, ON, SN |
| `CLAUESTB` | `CLAUESTB_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLAUESTB_STUB`: AK, CS, LS, NE, ON, SN |
| `CLGET` | `CLGET_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLGET_STUB`: AK, CS, LS, NE, ON, SN |
| `CLGMULT` | `CLGMULT_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLGMULT_STUB`: AK, CS, LS, NE, ON, SN |
| `CLIN` | `CLIN_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLIN_STUB`: AK, CS, LS, NE, ON, SN |
| `CLINIT` | `CLINIT_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLINIT_STUB`: AK, CS, LS, NE, ON, SN |
| `CLKEY` | `CLKEY_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLKEY_STUB`: AK, CS, LS, NE, ON, SN |
| `CLMAXDEN` | `CLMAXDEN_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLMAXDEN_STUB`: AK, CS, LS, NE, ON, SN |
| `CLMORTS` | `CLMORTS_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLMORTS_STUB`: AK, CS, LS, NE, ON, SN |
| `CLPUT` | `CLPUT_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLPUT_STUB`: AK, CS, LS, NE, ON, SN |
| `CLSETACTV` | `CLSETACTV_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLSETACTV_STUB`: AK, CS, LS, NE, ON, SN |
| `CLSPVIAB` | `CLSPVIAB_BASE`: BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CLSPVIAB_STUB`: AK, CS, LS, NE, ON, SN |
| `CLSSTK` | `CLSSTK_CR`: CR; `CLSSTK_CS`: CS; `CLSSTK_IE`: AK, BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC, WS; `CLSSTK_LS`: LS; `CLSSTK_NE`: NE; `CLSSTK_ON`: ON |
| `CRCONS` | `CRCONS_AK`: AK; `CRCONS_BC`: BC; `CRCONS_BM`: BM; `CRCONS_CA`: CA, OC; `CRCONS_CI`: CI; `CRCONS_CR`: CR; `CRCONS_CS`: CS; `CRCONS_EC`: EC; `CRCONS_EM`: EM; `CRCONS_IE`: IE; `CRCONS_KT`: KT; `CRCONS_LS`: LS; `CRCONS_NC`: NC; `CRCONS_NE`: NE; `CRCONS_ON`: ON; `CRCONS_PN`: OP, PN, WC; `CRCONS_SN`: SN; `CRCONS_SO`: SO; `CRCONS_TT`: TT; `CRCONS_UT`: UT; `CRCONS_WS`: WS |
| `CROWN` | `CROWN_AK`: AK; `CROWN_BC`: BC; `CROWN_BM`: BM; `CROWN_CA`: CA, OC; `CROWN_CI`: CI; `CROWN_CR`: CR; `CROWN_CS`: CS; `CROWN_EC`: EC; `CROWN_EM`: EM; `CROWN_IE`: IE; `CROWN_KT`: KT; `CROWN_LS`: LS; `CROWN_NC`: NC; `CROWN_NE`: NE; `CROWN_ON`: ON; `CROWN_PN`: OP, PN, WC; `CROWN_SN`: SN; `CROWN_SO`: SO; `CROWN_TT`: TT; `CROWN_UT`: UT; `CROWN_WS`: WS |
| `CUTSTK` | `CUTSTK_CR`: CR; `CUTSTK_CS`: CS; `CUTSTK_IE`: AK, BC, BM, CA, CI, EC, EM, IE, KT, NC, OC, OP, PN, SN, SO, TT, UT, WC, WS; `CUTSTK_LS`: LS; `CUTSTK_NE`: NE; `CUTSTK_ON`: ON |
| `CVBROW` | `CVBROW_STUB`: BC, CS, LS, NE, ON, SN; `CVBROW_VCOVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS |
| `CVCNOP` | `CVCNOP_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVCNOP_STUB`: BC, CS, LS, NE, ON, SN |
| `CVGET` | `CVGET_PG`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVGET_STUB`: BC, CS, LS, NE, ON, SN |
| `CVGO` | `CVGO_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVGO_STUB`: BC, CS, LS, NE, ON, SN |
| `CVIN` | `CVIN_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVIN_STUB`: BC, CS, LS, NE, ON, SN |
| `CVINIT` | `CVINIT_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVINIT_STUB`: BC, CS, LS, NE, ON, SN |
| `CVKEY` | `CVKEY_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVKEY_STUB`: BC, CS, LS, NE, ON, SN |
| `CVOUT` | `CVOUT_COVR`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVOUT_STUB`: BC, CS, LS, NE, ON, SN |
| `CVPUT` | `CVPUT_PG`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `CVPUT_STUB`: BC, CS, LS, NE, ON, SN |
| `CWCALC` | `CWCALC_LS`: CS, LS, NE, ON, SN; `CWCALC_VIE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS |
| `DBSFMPF` | `DBSFMPF_METRIC`: BC, ON; `DBSFMPF_VDBSQLITE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `DBSSTANDIN` | `DBSSTANDIN_METRIC`: BC, ON; `DBSSTANDIN_VDBSQLITE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `DBSSUMRY2` | `DBSSUMRY2_METRIC`: BC, ON; `DBSSUMRY2_VDBSQLITE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `DBSSUMRY_ARGS28` | `DBSSUMRY_METRIC`: BC, ON; `unbound`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `DBSSUMRY_ARGS30` | `DBSSUMRY_VDBSQLITE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: BC, ON |
| `DGBND` | `DGBND_IE`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, SO, TT, UT; `DGBND_ON`: ON; `DGBND_SN`: SN; `DGBND_WC`: OP, PN, WC; `DGBND_WS`: WS |
| `DISPLY` | `DISPLY_METRIC`: BC, ON; `DISPLY_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `DUBSCR_ARGS2` | `DUBSCR_SN`: SN; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SO, TT, UT, WC, WS |
| `DUBSCR_ARGS5` | `DUBSCR_KT`: KT; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `DUBSCR_ARGS6` | `DUBSCR_AK`: AK; `DUBSCR_BM`: BM; `DUBSCR_CR`: CR; `DUBSCR_EC`: EC; `DUBSCR_EM`: EM; `DUBSCR_SO`: SO; `DUBSCR_TT`: TT; `DUBSCR_UT`: UT; `unbound`: BC, CA, CI, CS, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, WC, WS |
| `DUBSCR_ARGS8` | `DUBSCR_CA`: CA, OC; `DUBSCR_CI`: CI; `DUBSCR_IE`: IE; `DUBSCR_NC`: NC; `DUBSCR_WC`: OP, PN, WC; `DUBSCR_WS`: WS; `unbound`: AK, BC, BM, CR, CS, EC, EM, KT, LS, NE, ON, SN, SO, TT, UT |
| `DUBSCR_ARGS8_BC` | `DUBSCR_BC`: BC; `unbound`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `DUNN` | `DUNN_IE`: AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS, NE, OP, PN, SN, TT, UT, WC; `DUNN_ON`: ON; `DUNN_SO`: SO; `DUNN_VBASE`: CA, NC, OC; `DUNN_WS`: WS |
| `ECCALC` | `ECCALC_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECCALC_STUB`: BC, ON |
| `ECHARV` | `ECHARV_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECHARV_STUB`: BC, ON |
| `ECIN` | `ECIN_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECIN_STUB`: BC, ON |
| `ECINIT` | `ECINIT_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECINIT_STUB`: BC, ON |
| `ECKEY` | `ECKEY_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECKEY_STUB`: BC, ON |
| `ECNGET` | `ECNGET_PG`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECNGET_STUB`: BC, ON |
| `ECNPUT` | `ECNPUT_PG`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECNPUT_STUB`: BC, ON |
| `ECOCLS` | `ECOCLS_BM`: BM; `ECOCLS_CA`: CA, OC; `ECOCLS_EC`: EC; `ECOCLS_NC`: NC; `ECOCLS_PN`: OP, PN; `ECOCLS_SO`: SO; `ECOCLS_WC`: WC; `unbound`: AK, BC, CI, CR, CS, EM, IE, KT, LS, NE, ON, SN, TT, UT, WS |
| `ECSETP` | `ECSETP_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECSETP_STUB`: BC, ON |
| `ECSTATUS` | `ECSTATUS_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECSTATUS_STUB`: BC, ON |
| `ECVOL` | `ECVOL_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `ECVOL_STUB`: BC, ON |
| `ESADVH_ARGS7` | `ESADVH_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESADVH_ARGS9` | `ESADVH_CI`: CI; `ESADVH_EM`: EM; `ESADVH_IE`: IE; `ESADVH_KT`: KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESASID` | `ESASID_VESTB`: AK, CI, EM, IE, KT; `ESASID_VSTRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESDLAY` | `ESDLAY_AK`: AK; `ESDLAY_EM`: EM; `ESDLAY_VBASE`: CI, IE, KT; `unbound`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESEZCR` | `ESEZCR_CI`: CI; `ESEZCR_ESTB`: AK, EM, IE, KT; `ESEZCR_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESFIXH` | `ESFIXH_CI`: CI; `ESFIXH_IE`: IE; `unbound`: AK, BC, BM, CA, CR, CS, EC, EM, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESGENT` | `ESGENT_AK`: AK; `ESGENT_ESTB`: CI, EM, IE, KT; `ESGENT_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESIN` | `ESIN_ESTB`: AK, CI, EM, IE, KT; `ESIN_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESINIT` | `ESINIT_CI`: CI; `ESINIT_ESTB`: AK, EM, IE, KT; `ESINIT_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESKEY` | `ESKEY_ESTB`: AK, CI, EM, IE, KT; `ESKEY_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESMSGS` | `ESMSGS_ESTB`: AK, CI, EM, IE, KT; `ESMSGS_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESNOAU` | `ESNOAU_ESTB`: AK, CI, EM, IE, KT; `ESNOAU_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESNSPE_ARGS5` | `ESNSPE_ESTB`: CI, EM, IE, KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESNSPE_ARGS5_AK` | `ESNSPE_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESNUTR` | `ESNUTR_ESTB`: AK, CI, EM, IE, KT; `ESNUTR_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESOUT` | `ESOUT_ESTB`: AK, CI, EM, IE, KT; `ESOUT_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPADV_ARGS0` | `ESPADV_CI`: CI; `ESPADV_EM`: EM; `ESPADV_IE`: IE; `ESPADV_KT`: KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPADV_ARGS1` | `ESPADV_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPREP_ARGS3` | `ESPREP_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPREP_ARGS4` | `ESPREP_ESTB`: CI, EM, IE, KT; `ESPREP_STRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: AK |
| `ESPSUB_ARGS0` | `ESPSUB_EM`: EM; `ESPSUB_ESTB`: CI, IE, KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPSUB_ARGS1` | `ESPSUB_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPXCS_ARGS0` | `ESPXCS_EM`: EM; `ESPXCS_ESTB`: CI, IE, KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESPXCS_ARGS1` | `ESPXCS_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESSPRT_ARGS4` | `ESSPRT_VSTRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: AK, CI, EM, IE, KT |
| `ESSPRT_ARGS5` | `ESSPRT_VESTB`: AK, CI, EM, IE, KT; `unbound`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESSUBH_ARGS11` | `ESSUBH_CS`: CS; `ESSUBH_LS`: LS; `ESSUBH_NE`: NE; `unbound`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESSUBH_ARGS7` | `ESSUBH_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESSUBH_ARGS9` | `ESSUBH_BM`: BM; `ESSUBH_CA`: CA, OC; `ESSUBH_CI`: CI; `ESSUBH_CR`: CR; `ESSUBH_EC`: EC; `ESSUBH_EM`: EM; `ESSUBH_IE`: IE; `ESSUBH_KT`: KT; `ESSUBH_NC`: NC; `ESSUBH_SN`: SN; `ESSUBH_SO`: SO; `ESSUBH_STRP`: BC, ON; `ESSUBH_TT`: TT; `ESSUBH_UT`: UT; `ESSUBH_WC`: OP, PN, WC; `ESSUBH_WS`: WS; `unbound`: AK, CS, LS, NE |
| `ESTAB` | `ESTAB_AK`: AK; `ESTAB_ESTB`: CI, EM, IE, KT; `ESTAB_LS`: CS, LS, NE; `ESTAB_STRP`: BC, BM, CA, CR, EC, NC, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESTIME_ARGS0` | `ESTIME_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESTIME_ARGS2` | `ESTIME_ESTB`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: AK |
| `ESTOCK_ARGS5` | `ESTOCK_ESTB`: CI, EM, IE, KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESTOCK_ARGS6` | `ESTOCK_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESTPP_ARGS2` | `ESTPP_ESTB`: CI, EM, IE, KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESTPP_ARGS5` | `ESTPP_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESUCKR` | `ESUCKR_ESTB`: AK, CI, EM, IE, KT; `ESUCKR_METRIC`: BC, ON; `ESUCKR_STRP`: BM, CA, CR, CS, EC, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESXCSH_ARGS5` | `ESXCSH_AK`: AK; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `ESXCSH_ARGS6` | `ESXCSH_CI`: CI; `ESXCSH_EM`: EM; `ESXCSH_IE`: IE; `ESXCSH_KT`: KT; `unbound`: AK, BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `FFERT` | `FFERT_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FFERT_STUB`: BC, ON |
| `FFIN` | `FFIN_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FFIN_STUB`: BC, ON |
| `FINDAG` | `FINDAG_AK`: AK; `FINDAG_BM`: BM; `FINDAG_CA`: CA, OC; `FINDAG_CI`: CI; `FINDAG_CR`: CR; `FINDAG_CS`: CS, LS; `FINDAG_EC`: EC; `FINDAG_EM`: EM; `FINDAG_IE`: BC, IE; `FINDAG_KT`: KT; `FINDAG_NC`: NC; `FINDAG_NE`: NE; `FINDAG_ON`: ON; `FINDAG_SN`: SN; `FINDAG_SO`: SO; `FINDAG_TT`: TT; `FINDAG_UT`: UT; `FINDAG_WC`: OP, PN, WC; `FINDAG_WS`: WS |
| `FMCANC` | `FMCANC_BC`: BC, ON; `FMCANC_STUB`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMCBA` | `FMCBA_AK`: AK; `FMCBA_BASE`: BC, IE, KT; `FMCBA_BM`: BM; `FMCBA_CA`: CA, OC; `FMCBA_CI`: CI; `FMCBA_CR`: CR; `FMCBA_CS`: CS; `FMCBA_EC`: EC; `FMCBA_EM`: EM; `FMCBA_LS`: LS, ON; `FMCBA_NC`: NC; `FMCBA_NE`: NE; `FMCBA_PN`: OP, PN; `FMCBA_SN`: SN; `FMCBA_SO`: SO; `FMCBA_TT`: TT; `FMCBA_UT`: UT; `FMCBA_WC`: WC; `FMCBA_WS`: WS |
| `FMCFIM` | `FMCFIM_BC`: BC, ON; `FMCFIM_STUB`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMCFMD` | `FMCFMD_AK`: AK, NE; `FMCFMD_BASE`: OP, PN, WC; `FMCFMD_BM`: BM; `FMCFMD_CA`: CA, OC; `FMCFMD_CI`: CI; `FMCFMD_CS`: CS, SN; `FMCFMD_EC`: EC; `FMCFMD_EM`: EM; `FMCFMD_IE`: BC, IE, KT; `FMCFMD_LS`: LS, ON; `FMCFMD_NC`: NC; `FMCFMD_SO`: SO; `FMCFMD_VUT`: CR, TT, UT; `FMCFMD_WS`: WS |
| `FMCONS` | `FMCONS_BC`: BC, ON; `FMCONS_IE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, TT, UT, WC, WS; `FMCONS_SO`: SO |
| `FMCROW` | `FMCROW_AK`: AK; `FMCROW_BASE`: KT, NC; `FMCROW_BC`: BC; `FMCROW_BM`: BM; `FMCROW_CA`: CA, OC; `FMCROW_CI`: CI; `FMCROW_CR`: CR; `FMCROW_EC`: EC; `FMCROW_EM`: EM; `FMCROW_IE`: IE; `FMCROW_OP`: OP; `FMCROW_PN`: PN, WC; `FMCROW_SN`: SN; `FMCROW_SO`: SO; `FMCROW_TT`: TT; `FMCROW_UT`: UT; `FMCROW_VBASE`: CS, LS, NE, ON; `FMCROW_WS`: WS |
| `FMCROWW` | `FMCROWW_BASE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `FMCROWW_BC`: BC; `unbound`: CS, LS, NE, ON, SN |
| `FMFOUT` | `FMFOUT_METRIC`: BC, ON; `FMFOUT_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMIN` | `FMIN_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FMIN_METRIC`: BC, ON |
| `FMKEY` | `FMKEY_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FMKEY_METRIC`: BC, ON |
| `FMKEYDMP` | `FMKEYDMP_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FMKEYDMP_METRIC`: BC, ON |
| `FMKEYRDR` | `FMKEYRDR_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FMKEYRDR_METRIC`: BC, ON |
| `FMPOFL` | `FMPOFL_METRIC`: BC, ON; `FMPOFL_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMPOFL_FMPTRH` | `FMPOFL_FMPTRH_METRIC`: BC, ON; `FMPOFL_FMPTRH_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMPOFL_NPROB` | `FMPOFL_NPROB_METRIC`: BC, ON; `FMPOFL_NPROB_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `FMSFALL` | `FMSFALL_BASE`: BC, CA, CI, CS, IE, KT, NC, OC, SN, WS; `FMSFALL_EM`: EM; `FMSFALL_LS`: LS, ON; `FMSFALL_NE`: NE; `FMSFALL_PN`: AK, BM, EC, OP, PN, WC; `FMSFALL_SO`: SO; `FMSFALL_VUT`: CR, TT, UT |
| `FMSOUT` | `FMSOUT_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `FMSOUT_METRIC`: BC, ON |
| `FMSVL2` | `FMSVL2_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `FMSVL2_BC`: BC |
| `FMSVOL` | `FMSVOL_BASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS; `FMSVOL_BC`: BC |
| `FMVINIT` | `FMVINIT_AK`: AK; `FMVINIT_BASE`: OP, PN, WC; `FMVINIT_BC`: BC; `FMVINIT_BM`: BM; `FMVINIT_CA`: CA, OC; `FMVINIT_CI`: CI; `FMVINIT_CR`: CR; `FMVINIT_CS`: CS; `FMVINIT_EC`: EC; `FMVINIT_EM`: EM; `FMVINIT_IE`: IE; `FMVINIT_KT`: KT; `FMVINIT_LS`: LS, ON; `FMVINIT_NC`: NC; `FMVINIT_NE`: NE; `FMVINIT_SN`: SN; `FMVINIT_SO`: SO; `FMVINIT_TT`: TT; `FMVINIT_UT`: UT; `FMVINIT_WS`: WS |
| `FNDAG_ARGS5` | `FNDAG_UT`: TT, UT; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, WC, WS |
| `FNDAG_ARGS7` | `FNDAG_CR`: CR; `unbound`: AK, BC, BM, CA, CI, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `FORKOD` | `FORKOD_AK`: AK; `FORKOD_BC`: BC; `FORKOD_BM`: BM; `FORKOD_CA`: CA, OC; `FORKOD_CI`: CI; `FORKOD_CR`: CR; `FORKOD_CS`: CS; `FORKOD_EC`: EC; `FORKOD_EM`: EM; `FORKOD_IE`: IE; `FORKOD_KT`: KT; `FORKOD_LS`: LS; `FORKOD_NC`: NC; `FORKOD_NE`: NE; `FORKOD_ON`: ON; `FORKOD_PN`: OP, PN; `FORKOD_SN`: SN; `FORKOD_SO`: SO; `FORKOD_TT`: TT; `FORKOD_UT`: UT; `FORKOD_WC`: WC; `FORKOD_WS`: WS |
| `FORMCL` | `FORMCL_BASE`: AK, CI, CR, CS, EM, KT, LS, NE, ON, SN, TT, UT, WS; `FORMCL_FVS_BM`: BM; `FORMCL_FVS_CA`: CA, OC; `FORMCL_FVS_EC`: EC; `FORMCL_FVS_PN`: OP, PN; `FORMCL_FVS_SO`: SO; `FORMCL_FVS_WC`: WC; `FORMCL_IE`: IE; `FORMCL_NC`: NC; `unbound`: BC |
| `FVSSTD` | `FVSSTD_METRIC`: BC, ON; `FVSSTD_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `GETDUNN` | `GETDUNN_VBASE`: CA, NC, OC; `GETDUNN_WS`: WS; `unbound`: AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS, NE, ON, OP, PN, SN, SO, TT, UT, WC |
| `GETEQN_LEN10` | `GETEQN_ON`: ON; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `GETEQN_LEN11` | `GETEQN_VVOLUME`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: BC, ON |
| `GETISPRETENDACTIVE` | `GETISPRETENDACTIVE_ECON`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `GETISPRETENDACTIVE_STUB`: BC, ON |
| `GETORGV` | `GETORGV_ORGANON`: OC, OP; `GETORGV_STUB`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC, WS |
| `GRINIT` | `GRINIT_AK`: AK; `GRINIT_BC`: BC; `GRINIT_BM`: BM; `GRINIT_CA`: CA; `GRINIT_CI`: CI; `GRINIT_CR`: CR; `GRINIT_EC`: EC; `GRINIT_EM`: EM; `GRINIT_IE`: IE; `GRINIT_KT`: KT; `GRINIT_LS`: CS, LS, NE; `GRINIT_NC`: NC; `GRINIT_OC`: OC; `GRINIT_ON`: ON; `GRINIT_OP`: OP; `GRINIT_SN`: SN; `GRINIT_SO`: SO; `GRINIT_TT`: TT; `GRINIT_UT`: UT; `GRINIT_VBASE`: PN, WC; `GRINIT_WS`: WS |
| `HABTYP_LEN10` | `HABTYP_AK`: AK, CS, NE, ON; `HABTYP_BM`: BM; `HABTYP_CA`: CA, OC; `HABTYP_CI`: CI; `HABTYP_CR`: CR; `HABTYP_EC`: EC; `HABTYP_EM`: EM; `HABTYP_IE`: IE; `HABTYP_KT`: KT; `HABTYP_LS`: LS; `HABTYP_NC`: NC; `HABTYP_PN`: OP, PN; `HABTYP_SN`: SN; `HABTYP_SO`: SO; `HABTYP_UT`: TT, UT; `HABTYP_WC`: WC; `HABTYP_WS`: WS; `unbound`: BC |
| `HABTYP_LEN20` | `HABTYP_BC`: BC; `unbound`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `HTCALC_ARGS11` | `HTCALC_LS`: CS, LS, NE; `unbound`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `HTCALC_ARGS14` | `HTCALC_ON`: ON; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `HTCALC_ARGS6` | `HTCALC_BM`: BM; `HTCALC_EC`: EC; `HTCALC_NC`: NC; `HTCALC_PN`: OP, PN; `HTCALC_WC`: WC; `unbound`: AK, BC, CA, CI, CR, CS, EM, IE, KT, LS, NE, OC, ON, SN, SO, TT, UT, WS |
| `HTCALC_ARGS7` | `HTCALC_CA`: CA, OC; `HTCALC_SO`: SO; `HTCALC_WS`: WS; `unbound`: AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, OP, PN, SN, TT, UT, WC |
| `HTCALC_ARGS8` | `HTCALC_AK`: AK; `HTCALC_SN`: SN; `unbound`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SO, TT, UT, WC, WS |
| `HTCONS` | `HTCONS_AK`: AK; `HTCONS_BC`: BC; `HTCONS_BM`: BM; `HTCONS_CA`: CA; `HTCONS_CI`: CI; `HTCONS_CR`: CR; `HTCONS_EC`: EC; `HTCONS_EM`: EM; `HTCONS_IE`: IE; `HTCONS_KT`: KT; `HTCONS_LS`: CS, LS, NE; `HTCONS_NC`: NC; `HTCONS_OC`: OC; `HTCONS_ON`: ON; `HTCONS_OP`: OP; `HTCONS_SN`: SN; `HTCONS_SO`: SO; `HTCONS_TT`: TT; `HTCONS_UT`: UT; `HTCONS_WC`: PN, WC; `HTCONS_WS`: WS |
| `HTDBH` | `HTDBH_BM`: BM; `HTDBH_CA`: CA, OC; `HTDBH_CS`: CS; `HTDBH_EC`: EC; `HTDBH_LS`: LS, ON; `HTDBH_NC`: NC; `HTDBH_NE`: NE; `HTDBH_PN`: AK, OP, PN; `HTDBH_SN`: SN; `HTDBH_SO`: SO; `HTDBH_STUB`: BC, CI, CR, EM, IE, TT, UT; `HTDBH_WC`: WC; `HTDBH_WS`: WS; `unbound`: KT |
| `HTGF` | `HTGF_AK`: AK; `HTGF_BC`: BC; `HTGF_BM`: BM; `HTGF_CA`: CA; `HTGF_CI`: CI; `HTGF_CR`: CR; `HTGF_EC`: EC; `HTGF_EM`: EM; `HTGF_IE`: IE; `HTGF_KT`: KT; `HTGF_LS`: CS, LS, NE; `HTGF_NC`: NC; `HTGF_OC`: OC; `HTGF_ON`: ON; `HTGF_OP`: OP; `HTGF_SN`: SN; `HTGF_SO`: SO; `HTGF_TT`: TT; `HTGF_UT`: UT; `HTGF_WC`: PN, WC; `HTGF_WS`: WS |
| `INITRE` | `INITRE_BC`: BC; `INITRE_ON`: ON; `INITRE_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `LOGS_ARGS10` | `LOGS_NC`: CS, LS, NC, SN; `unbound`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NE, OC, ON, OP, PN, SO, TT, UT, WC, WS |
| `LOGS_ARGS7` | `LOGS_AK`: AK; `LOGS_EM`: BM, EC, EM, TT; `LOGS_KT`: KT; `LOGS_UT`: UT; `LOGS_VBASE`: CA, CI, CR, IE, NE, OC, OP, PN, SO, WC; `LOGS_WS`: WS; `unbound`: BC, CS, LS, NC, ON, SN |
| `MAICAL` | `MAICAL_AK`: AK; `MAICAL_BM`: BM, TT; `MAICAL_CR`: CR; `MAICAL_EM`: EM; `MAICAL_IE`: IE; `MAICAL_KT`: CA, CI, CS, EC, KT, LS, NC, NE, OC, ON, OP, PN, SN, WC, WS; `MAICAL_SO`: SO; `MAICAL_UT`: UT; `unbound`: BC |
| `MISACT` | `MISACT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISACT_STUB`: CS, LS, NE, ON, SN |
| `MISCNT` | `MISCNT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISCNT_STUB`: CS, LS, NE, ON, SN |
| `MISCPF` | `MISCPF_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISCPF_STUB`: CS, LS, NE, ON, SN |
| `MISDAM` | `MISDAM_BC`: BC; `MISDAM_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISDAM_STUB`: CS, LS, NE, ON, SN |
| `MISDGF` | `MISDGF_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISDGF_STUB`: CS, LS, NE, ON, SN |
| `MISGET` | `MISGET_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISGET_STUB`: CS, LS, NE, ON, SN |
| `MISHGF` | `MISHGF_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISHGF_STUB`: CS, LS, NE, ON, SN |
| `MISIN` | `MISIN_BC`: BC; `MISIN_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISIN_STUB`: CS, LS, NE, ON, SN |
| `MISIN0` | `MISIN0_BC`: BC; `MISIN0_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISIN0_STUB`: CS, LS, NE, ON, SN |
| `MISINF` | `MISINF_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISINF_STUB`: CS, LS, NE, ON, SN |
| `MISINT` | `MISINT_AK`: AK; `MISINT_BC`: BC; `MISINT_BM`: BM; `MISINT_CA`: CA, OC; `MISINT_CI`: CI; `MISINT_CR`: CR; `MISINT_EC`: EC; `MISINT_EM`: EM; `MISINT_IE`: IE; `MISINT_KT`: KT; `MISINT_NC`: NC; `MISINT_PN`: OP, PN; `MISINT_SO`: SO; `MISINT_STUB`: CS, LS, NE, ON, SN; `MISINT_TT`: TT; `MISINT_UT`: UT; `MISINT_WC`: WC; `MISINT_WS`: WS |
| `MISKEY` | `MISKEY_BC`: BC; `MISKEY_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISKEY_STUB`: CS, LS, NE, ON, SN |
| `MISMRT` | `MISMRT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISMRT_STUB`: CS, LS, NE, ON, SN |
| `MISPRT` | `MISPRT_BC`: BC; `MISPRT_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISPRT_STUB`: CS, LS, NE, ON, SN |
| `MISPUT` | `MISPUT_BC`: BC; `MISPUT_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISPUT_STUB`: CS, LS, NE, ON, SN |
| `MISPUTZ` | `MISPUTZ_BC`: BC; `MISPUTZ_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISPUTZ_STUB`: CS, LS, NE, ON, SN |
| `MISRAN` | `MISRAN_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISRAN_STUB`: CS, LS, NE, ON, SN |
| `MISTOE` | `MISTOE_BC`: BC; `MISTOE_MISTOE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MISTOE_STUB`: CS, LS, NE, ON, SN |
| `MORCON` | `MORCON_AK`: AK; `MORCON_VBASE`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `MORTS` | `MORTS_AK`: AK; `MORTS_VBASE`: BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `MSCHGET` | `MSCHGET_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MSCHGET_STUB`: CS, LS, NE, ON, SN |
| `MSCHPUT` | `MSCHPUT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MSCHPUT_STUB`: CS, LS, NE, ON, SN |
| `MSPPGT` | `MSPPGT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MSPPGT_STUB`: CS, LS, NE, ON, SN |
| `MSPPPT` | `MSPPPT_MISTOE`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `MSPPPT_STUB`: CS, LS, NE, ON, SN |
| `NATCRS` | `NATCRS_VVOLUME`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: BC, ON |
| `NATCRS_ARGS13` | `NATCRS_ON`: ON; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `NBOLT` | `NBOLT_CS`: CS; `NBOLT_LS`: LS; `NBOLT_NE`: NE; `NBOLT_ON`: ON; `NBOLT_SN`: SN; `unbound`: AK, BC, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS |
| `NSPREC` | `NSPREC_VESTB`: AK, CI, EM, IE, KT; `NSPREC_VSTRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `OBFVOL` | `OBFVOL_ON`: ON; `OBFVOL_VVOLUME`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: BC |
| `OCFVOL` | `OCFVOL_ON`: ON; `OCFVOL_VVOLUME`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS; `unbound`: BC |
| `ORGTAB` | `ORGTAB_STUB`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC, WS; `ORGTAB_VORGANON`: OC, OP |
| `ORGTRIP` | `ORGTRIP_ORGANON`: OC, OP; `ORGTRIP_STUB`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC, WS |
| `ORIN` | `ORIN_STUB`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, PN, SN, SO, TT, UT, WC, WS; `ORIN_VORGANON`: OC, OP |
| `PNFGS` | `PNFGS_PN`: OP, PN; `PNFGS_WC`: WC; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, SN, SO, TT, UT, WS |
| `PNWET` | `PNWET_PN`: OP, PN; `PNWET_WC`: WC; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, SN, SO, TT, UT, WS |
| `PVREF1_ARGS3` | `PVREF1_EM`: EM; `PVREF1_KT`: KT; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, IE, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `PVREF1_ARGS6` | `PVREF1_IE`: IE; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `PVREF4_ARGS3` | `PVREF4_CI`: CI; `unbound`: AK, BC, BM, CA, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `PVREF4_ARGS4` | `PVREF4_UT`: TT, UT; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, WC, WS |
| `R6CRWD` | `R6CRWD_BC`: BC; `R6CRWD_VSO`: AK, CA, EC, IE, KT, NC, OC, OP, PN, SO, WC; `unbound`: BM, CI, CR, CS, EM, LS, NE, ON, SN, TT, UT, WS |
| `RCON` | `RCON_EM`: EM; `RCON_IE`: AK, BC, BM, CA, CI, CR, CS, EC, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `RDATV` | `RDATV_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDATV_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDCMPR` | `RDCMPR_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDCMPR_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDDAM` | `RDDAM_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDDAM_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDESCP` | `RDESCP_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDESCP_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDESIN` | `RDESIN_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDESIN_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDESTB` | `RDESTB_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDESTB_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDIN` | `RDIN_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDIN_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDINIT` | `RDINIT_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDINIT_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDKEY` | `RDKEY_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDKEY_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDMN1` | `RDMN1_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDMN1_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDMN2` | `RDMN2_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDMN2_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDPPGT` | `RDPPGT_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDPPGT_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDPPPT` | `RDPPPT_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDPPPT_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDPR` | `RDPR_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDPR_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDPRIN` | `RDPRIN_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDPRIN_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDSTR` | `RDSTR_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDSTR_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDTDEL` | `RDTDEL_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDTDEL_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDTREG` | `RDTREG_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDTREG_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDTRES` | `RDTRES_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDTRES_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDTRIP` | `RDTRIP_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDTRIP_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `RDTRP` | `RDTRP_RD`: BC, BM, CI, CR, EC, EM, IE, KT, NC, PN, SO, TT, UT, WC, WS; `RDTRP_STUB`: AK, CA, CS, LS, NE, OC, ON, OP, SN |
| `SICHG_ARGS3` | `SICHG_BM`: BM; `SICHG_CA`: CA, OC; `SICHG_EC`: EC; `SICHG_PN`: OP, PN; `SICHG_SO`: SO; `SICHG_WC`: WC; `SICHG_WS`: WS; `unbound`: AK, BC, CI, CR, CS, EM, IE, KT, LS, NC, NE, ON, SN, TT, UT |
| `SICHG_ARGS4` | `SICHG_NC`: NC; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SITSET` | `SITSET_AK`: AK; `SITSET_BC`: BC; `SITSET_BM`: BM; `SITSET_CA`: CA; `SITSET_CI`: CI; `SITSET_CR`: CR; `SITSET_CS`: CS; `SITSET_EC`: EC; `SITSET_EM`: EM; `SITSET_IE`: IE; `SITSET_KT`: KT; `SITSET_LS`: LS; `SITSET_NC`: NC; `SITSET_NE`: NE; `SITSET_OC`: OC; `SITSET_ON`: ON; `SITSET_OP`: OP; `SITSET_PN`: PN; `SITSET_SN`: SN; `SITSET_SO`: SO; `SITSET_TT`: TT; `SITSET_UT`: UT; `SITSET_WC`: WC; `SITSET_WS`: WS |
| `SMDGF` | `SMDGF_EM`: EM; `SMDGF_TT`: TT; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, UT, WC, WS |
| `SMHTGF_ARGS10` | `SMHTGF_WS`: WS; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC |
| `SMHTGF_ARGS11` | `SMHTGF_CA`: CA, OC; `unbound`: AK, BC, BM, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SMHTGF_ARGS5` | `SMHTGF_EM`: EM; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SMHTGF_ARGS7` | `SMHTGF_CI`: CI; `SMHTGF_TT`: TT; `unbound`: AK, BC, BM, CA, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, UT, WC, WS |
| `SMHTGF_ARGS8` | `SMHTGF_BM`: BM; `unbound`: AK, BC, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SMHTGF_ARGS8_EC` | `SMHTGF_EC`: EC; `unbound`: AK, BC, BM, CA, CI, CR, CS, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SMHTGF_ARGS9` | `SMHTGF_SO`: SO; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, TT, UT, WC, WS |
| `SNGCOE` | `SNGCOE_AK`: AK; `SNGCOE_BASE`: BC, IE, KT; `SNGCOE_BM`: BM; `SNGCOE_CA`: CA, OC; `SNGCOE_CI`: CI; `SNGCOE_CR`: CR; `SNGCOE_CS`: CS; `SNGCOE_EC`: EC; `SNGCOE_EM`: EM; `SNGCOE_LS`: LS, ON; `SNGCOE_NC`: NC; `SNGCOE_NE`: NE; `SNGCOE_PN`: OP, PN; `SNGCOE_SN`: SN; `SNGCOE_SO`: SO; `SNGCOE_TT`: TT; `SNGCOE_UT`: UT; `SNGCOE_WC`: WC; `SNGCOE_WS`: WS |
| `SPCTRN` | `SPCTRN_BC`: BC; `SPCTRN_ON`: ON; `SPCTRN_VIE`: AK, BM, CA, CI, CR, EC, EM, IE, KT, NC, OC, OP, PN, SO, TT, UT, WC, WS; `SPCTRN_VLS`: CS, LS, NE, SN |
| `SPRTHT` | `SPRTHT_VESTB`: AK, CI, EM, IE, KT; `SPRTHT_VSTRP`: BC, BM, CA, CR, CS, EC, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `SUMOUT` | `SUMOUT_METRIC`: BC, ON; `SUMOUT_VBASE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `VARMRT_ARGS3` | `VARMRT_CA`: CA, OC; `VARMRT_CR`: CR; `VARMRT_EC`: EC; `VARMRT_SN`: SN; `VARMRT_VBASE`: CS, LS, NE; `VARMRT_WS`: WS; `unbound`: AK, BC, BM, CI, EM, IE, KT, NC, ON, OP, PN, SO, TT, UT, WC |
| `VARMRT_ARGS4` | `VARMRT_ON`: ON; `unbound`: AK, BC, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, OP, PN, SN, SO, TT, UT, WC, WS |
| `VOLEQDEF` | `VOLEQDEF_BC`: BC; `VOLEQDEF_NVEL`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, OC, ON, OP, PN, SN, SO, TT, UT, WC, WS |
| `VOLS` | `VOLS_BC`: BC; `VOLS_IE`: AK, BM, CA, CI, CR, CS, EC, EM, IE, KT, LS, NC, NE, PN, SN, SO, TT, UT, WC, WS; `VOLS_ON`: ON; `VOLS_ORGANON`: OC, OP |
<!-- END GENERATED: families -->

</details>

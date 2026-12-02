strvalidator
============

strvalidator is a package developed for validation and process control of methods
and instruments in a forensic genetic laboratory. The graphical user
interface STR-validator make it easy to analyse data in accordance with European
Network of Forensic Science Institutes (ENFSI) and Scientific Working Group on DNA
Analysis Methods (SWGDAM) validation guidelines.

In order to assure correct results, most of the core functions are extensively
validated using the 'testthat' package before a new version is released (see
STR-validator webpage for details).

### Guides

- [Manual](inst/doc/MANUAL.md)
- [Tutorial](inst/doc/TUTORIAL.md)

### Saving and sharing projects

**Save As** creates a `.strv.json` project with a description and typed tables.
The format preserves allele strings, missing values, and the STR-validator kit
and audit trail metadata. GUI preferences and local save paths stay with the
current session. Use **Export** for rendered plots. STR-validator asks before
saving without any unsupported objects. Projects are limited to 64 MiB and
approximately two million JSON values, including table metadata.
Tibbles and data tables with supported columns reopen as plain R data frames.

To convert a legacy `.RData` or `.rda` file from a source you trust, use **Open**,
confirm the trust prompt, and choose **Save As**. The new file can be saved in
the same folder alongside the original. Use the data-only format for exchange
between labs.

### Checking sizing precision coverage

In **Precision → Calculate**, select the slimmed peak dataset. To check coverage
against your study design, import two tables into the Workspace and select them
under **Expected observations**.

| Table | What to include |
| --- | --- |
| Plate plan | One row per planned test well with `Run.Name` and `Cap`. Use the same injection names and capillary numbers as the peak export. |
| Verified profile | One row per distinct `Marker` and `Allele` in the test material. List a homozygous allele once. Import allele labels as text to preserve microvariants such as `9.3`. |

With one true ladder and 23 wells holding the same pseudo-ladder, list the 23
test wells and enter the pseudo-ladder profile once. For different reference
profiles on the same plate, add a matching `Profile.ID` column to both tables.
The results distinguish a missing allele from a reported peak whose size cannot
be used, for example when two peaks share the same allele label in one well.

Leave both tables unselected to estimate the count from the highest usable
capillary count for each allele across comparable injections. The output shows
how far each injection falls below that suggestion and leaves study completeness
unknown. Plan-based coverage follows the study-design guidance in [ENFSI §5.1](https://enfsi.eu/wp-content/uploads/2024/02/ENFSI-Validation-Guideline-04012024.pdf#page=4)
and helps document capillary coverage for [SWGDAM §§4.2–4.3](https://www.swgdam.org/_files/ugd/c380e4_d26decb4e4d44c4cb51e3ed45f9b9eea.pdf#page=8).
The ENFSI sizing window uses a separate comparison against the measured allelic
ladder. See the **Calculate Precision** help for a worked R example.

STR-validator is a product of the PhD work performed by Oskar Hansson (thesis
available at the STR-validator website), which was partly funded by the European
Union seventh Framework Programme (FP7/2007-2013) under grant agreement 
no 285487 (EUROFORGEN-NoE).

Please cite STR-validator as:
Hansson O, Gill P, Egeland T (2014). "STR-validator: An open source platform for
validation and process control" Forensic Science International: Genetics, 13,
154-166. doi: 10.1016/j.fsigen.2014.07.009

Contributions to the strvalidator package or user community is more than welcome.
Contact the developer to:
- improve existing functionality or add new
- translate course material, manuals, or tutorial
- collaborate to implement new functions
- add tests to validate functions

Created and maintained by:
Oskar Hansson, Forensic Genetics (Oslo University Hospital, Norway)
    
More information can be found at:
https://sites.google.com/site/forensicapps/strvalidator

Info and user community at Facebook:
https://www.facebook.com/pages/STR-validator/240891279451450?ref=tn_tnmn
https://www.facebook.com/groups/strvalidator/

The source code is hosted at GitHub:
https://github.com/OskarHansson/strvalidator

Please report bugs to:
https://github.com/OskarHansson/strvalidator/issues

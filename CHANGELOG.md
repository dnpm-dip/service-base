# Changelog

## [1.5.8](https://github.com/dnpm-dip/service-base/compare/v1.5.7...v1.5.8) (2026-12-10)


### Bug Fixes

* Added new Consent profile version 1.1.0 to validation ([#73](https://github.com/dnpm-dip/service-base/issues/73)) ([bc7d196](https://github.com/dnpm-dip/service-base/commit/bc7d19620ed1551b68620691e4f9783846fe1061))
* Corrected Consent.permitResearchUSe check to ensure permitted provisions are not replaced by None subsequently ([#75](https://github.com/dnpm-dip/service-base/issues/75)) ([1280dfa](https://github.com/dnpm-dip/service-base/commit/1280dfabfa8ce4cd200f4163def031777d19f005))

## [1.5.7](https://github.com/dnpm-dip/service-base/compare/v1.5.6...v1.5.7) (2026-11-20)


### Bug Fixes

* Added validation that careplan dates be distinct (2 or more boards on the same day would seem unrealistic/inconsistent) ([#70](https://github.com/dnpm-dip/service-base/issues/70)) ([3c03c23](https://github.com/dnpm-dip/service-base/commit/3c03c23efe3ff52ec47d2aafacef99a6eeb78e64))
* Fixed Orchestrator error handling to correctly report all errors ([#69](https://github.com/dnpm-dip/service-base/issues/69)) ([4030b46](https://github.com/dnpm-dip/service-base/commit/4030b46cb5b7d86dbd88ec8428c1c55904c16c90))

## [1.5.6](https://github.com/dnpm-dip/service-base/compare/v1.5.5...v1.5.6) (2026-11-18)


### Bug Fixes

* Added MVHService.submissionReportHistory ([#66](https://github.com/dnpm-dip/service-base/issues/66)) ([d84b9cd](https://github.com/dnpm-dip/service-base/commit/d84b9cd5ae62f96b20d17b62b37f5334a27fb05a))
* Added validation to enforce that CarePlan.boardType be defined ([#67](https://github.com/dnpm-dip/service-base/issues/67)) ([459455f](https://github.com/dnpm-dip/service-base/commit/459455f4d49ccbd970b8d86e72b83ec8860bf076))

## [1.5.5](https://github.com/dnpm-dip/service-base/compare/v1.5.4...v1.5.5) (2026-11-06)


### Bug Fixes

* Added support to validate sequences with position/index info ([#64](https://github.com/dnpm-dip/service-base/issues/64)) ([e459382](https://github.com/dnpm-dip/service-base/commit/e459382a4c2706e7f06ec4fa0afb0a4f5fb00970))
* Corrected path for Broad-consent validation https://github.com/dnpm-dip/service-base/pull/64#discussion_r4491652332 ([e459382](https://github.com/dnpm-dip/service-base/commit/e459382a4c2706e7f06ec4fa0afb0a4f5fb00970))

## [1.5.4](https://github.com/dnpm-dip/service-base/compare/v1.5.3...v1.5.4) (2026-10-21)


### Bug Fixes

* bump dependencies ([ded1b1d](https://github.com/dnpm-dip/service-base/commit/ded1b1d5f5de3d88376e6a44b04c2d70f0de6889))

## [1.5.3](https://github.com/dnpm-dip/service-base/compare/v1.5.2...v1.5.3) (2026-10-20)


### Bug Fixes

* Aapted Query result handling to avoid discarding results when a single failure occurs ([8cf38d8](https://github.com/dnpm-dip/service-base/commit/8cf38d812fc9700eba1bfbaf0bde43220d9d88d3))
* Added function to delete single submissions by TAN ([#60](https://github.com/dnpm-dip/service-base/issues/60)) ([817843d](https://github.com/dnpm-dip/service-base/commit/817843d5162979f98fa5eede5b0064aaea1d4e5b))
* Fixed bug in Query.Update processing ([#62](https://github.com/dnpm-dip/service-base/issues/62)) ([8cf38d8](https://github.com/dnpm-dip/service-base/commit/8cf38d812fc9700eba1bfbaf0bde43220d9d88d3))
* Remove Query-Mode 'custom' as required ([#59](https://github.com/dnpm-dip/service-base/issues/59)) ([7753c2f](https://github.com/dnpm-dip/service-base/commit/7753c2fbad0da7a622a7586aef6b365035922447))

## [1.5.2](https://github.com/dnpm-dip/service-base/compare/v1.5.1...v1.5.2) (2026-09-28)


### Bug Fixes

* Added warning-level validation of Consent version ([#56](https://github.com/dnpm-dip/service-base/issues/56)) ([590d2ca](https://github.com/dnpm-dip/service-base/commit/590d2cab96e7f76f394c5e0ec8c09b191a1a2736))

## [1.5.1](https://github.com/dnpm-dip/service-base/compare/v1.5.0...v1.5.1) (2026-09-14)


### Bug Fixes

* mii consent version validation ([#54](https://github.com/dnpm-dip/service-base/issues/54)) ([01ee4e2](https://github.com/dnpm-dip/service-base/commit/01ee4e24a5be91b69306ec38825f49c65153c9b8))

## [1.5.0](https://github.com/dnpm-dip/service-base/compare/v1.4.0...v1.5.0) (2026-08-11)


### Features

* Added event logging of DeletionEvents to be accessible by CDN ([#51](https://github.com/dnpm-dip/service-base/issues/51)) ([128bfc0](https://github.com/dnpm-dip/service-base/commit/128bfc076f9380772281d679c16943a44fc61360))
* Query service restructuring ([#50](https://github.com/dnpm-dip/service-base/issues/50)) ([236d880](https://github.com/dnpm-dip/service-base/commit/236d88027f03a08636e5c2108e6ca81b2a3c4ee2))


### Bug Fixes

* Made check whether an initial submission exists more robust; Adapted validation accordingly to ensure at most 1 open EpisodeOfCare occurs ([#48](https://github.com/dnpm-dip/service-base/issues/48)) ([4885c1f](https://github.com/dnpm-dip/service-base/commit/4885c1f0235ddee4c7b74fe9b7369103e4f9ab26))
* MII consent version extraction ([#52](https://github.com/dnpm-dip/service-base/issues/52)) ([ce12c0f](https://github.com/dnpm-dip/service-base/commit/ce12c0f19e5dd0213be840882d0dca927bf39b92))

## [1.4.0](https://github.com/dnpm-dip/service-base/compare/v1.3.1...v1.4.0) (2026-06-01)


### Features

* flag to selectively save validation outcome  ([#44](https://github.com/dnpm-dip/service-base/issues/44)) ([d4c14bb](https://github.com/dnpm-dip/service-base/commit/d4c14bbac16f05d90c675bdba68c84677e259813))


### Bug Fixes

* Fixed resolution of MVH report/submission files by Patient ID to ensure full match of the ID ([#47](https://github.com/dnpm-dip/service-base/issues/47)) ([83bc139](https://github.com/dnpm-dip/service-base/commit/83bc1399834fb5bcef67d76086dcc65f63809488))
* Removed conditional application of extended validations ([#46](https://github.com/dnpm-dip/service-base/issues/46)) ([171a7b8](https://github.com/dnpm-dip/service-base/commit/171a7b86466323a18fcb892717da2fd760fb087f))

## [1.3.1](https://github.com/dnpm-dip/service-base/compare/v1.3.0...v1.3.1) (2026-05-11)


### Bug Fixes

* Corrected signature of 'criteria matcher' in query/InMemLocalDB ([6f661e8](https://github.com/dnpm-dip/service-base/commit/6f661e80cd5c3ea9d084bb07171e19fe45273710))

## [1.3.0](https://github.com/dnpm-dip/service-base/compare/v1.2.3...v1.3.0) (2026-05-08)


### Features

* add validation warning for future invalid values ([#40](https://github.com/dnpm-dip/service-base/issues/40)) ([9e92224](https://github.com/dnpm-dip/service-base/commit/9e92224c927d05c69c88c80932835d89ef093916))
* Added 'diagnosticExtent' to Submission.Report in order for it to contain all info necessary for quarter report compilation ([#30](https://github.com/dnpm-dip/service-base/issues/30)) ([d772a43](https://github.com/dnpm-dip/service-base/commit/d772a43d8fc64682b08324bb1e05e82e0ab5cb64))
* Added flag to allow (de)activating federated queries on BaseQue… ([#36](https://github.com/dnpm-dip/service-base/issues/36)) ([69d1bad](https://github.com/dnpm-dip/service-base/commit/69d1badb351966aa083a31cb5008b6fd00dc4378))
* Added info on consent revocation to Submission.Report  ([#31](https://github.com/dnpm-dip/service-base/issues/31)) ([a79d6f6](https://github.com/dnpm-dip/service-base/commit/a79d6f684386195588380f63982ca66af4c01c65))
* Added Patient-ID als filter criterion for Submission.Report ([41f2a93](https://github.com/dnpm-dip/service-base/commit/41f2a93b6ca857a33a481f277ebc5edddfb3f628))
* DataCount adaptations ([#39](https://github.com/dnpm-dip/service-base/issues/39)) ([2bf8483](https://github.com/dnpm-dip/service-base/commit/2bf84834e7b8c78a7cd00eecab527545962ea092))
* submission type check ([#26](https://github.com/dnpm-dip/service-base/issues/26)) ([ed2d8ea](https://github.com/dnpm-dip/service-base/commit/ed2d8ea5c07075624fca0cf7e77048706681209e))


### Bug Fixes

* Adapted queries by Submission.Filter to be executed on cached SubmissionHeaders (light-weight data object containing only the data necessary for filtering) ([1d49e52](https://github.com/dnpm-dip/service-base/commit/1d49e52ba5cfca443243df21bec174825ee43aae))
* Adapted regex for protein change validation ([#41](https://github.com/dnpm-dip/service-base/issues/41)) ([c37e50f](https://github.com/dnpm-dip/service-base/commit/c37e50fb8ff524a3f592678b09cec245e73ca4a4))
* Added a dedicated access method for Submission by TAN ([#35](https://github.com/dnpm-dip/service-base/issues/35)) ([89d5174](https://github.com/dnpm-dip/service-base/commit/89d51747d72bc9646b78196b8e0fb442ba8583f2))
* Added warning-level validation rule for CarePlan.boardType to be defined ([#37](https://github.com/dnpm-dip/service-base/issues/37)) ([eba124e](https://github.com/dnpm-dip/service-base/commit/eba124ee9bddcd235c169f239226e060eeed4ff1))
* bump backend-core to 1.2.1 ([eaaf0ce](https://github.com/dnpm-dip/service-base/commit/eaaf0ced5e5f5b8dc3ae2abd822b0e6762bb2e58))
* Bump check for presence of either Broad Consent or reason why missing to 'error'-level issue ([01ee922](https://github.com/dnpm-dip/service-base/commit/01ee922baea9b05218aeb897bcd1c5abdb4cc460))
* bump core to 1.2.2 ([f935773](https://github.com/dnpm-dip/service-base/commit/f93577392f6ce328defae347354a5a66fe62265c))
* handle multiple mv inclusions ([#33](https://github.com/dnpm-dip/service-base/issues/33)) ([ee0ac2e](https://github.com/dnpm-dip/service-base/commit/ee0ac2e2b90fab84a7fe64cdf5b03729e4b2a81c))
* qc specs 2026 06 01 ([#29](https://github.com/dnpm-dip/service-base/issues/29)) ([7cce0c7](https://github.com/dnpm-dip/service-base/commit/7cce0c7f6b59e70d061152775219cc8c0f155c9d))
* Removed obsolete validation on base PatientRecordValidator, so that check for presence of either NGS-Reports or noSequencingPerformedReason is correctly applied only to MV submissions ([baf9875](https://github.com/dnpm-dip/service-base/commit/baf9875f1f53a62238adaddb83b68e7aa37c44b4))

## [1.2.3](https://github.com/dnpm-dip/service-base/compare/v1.2.2...v1.2.3) (2025-12-15)


### Bug Fixes

* Fixed tolerantDataUploadReads in validation service repository ([67102e3](https://github.com/dnpm-dip/service-base/commit/67102e30dca81f0011a9c44207498fcf14aa70a8))

## [1.2.2](https://github.com/dnpm-dip/service-base/compare/v1.2.1...v1.2.2) (2025-12-15)


### Bug Fixes

* Added tolerant Reads to repository implementation for validation service ([cabec72](https://github.com/dnpm-dip/service-base/commit/cabec72d6c13b163d6b88fb4e9cee61d08452e6e))

## [1.2.1](https://github.com/dnpm-dip/service-base/compare/v1.2.0...v1.2.1) (2025-12-15)


### Bug Fixes

* protein change validation ([#16](https://github.com/dnpm-dip/service-base/issues/16)) ([e9d3e5b](https://github.com/dnpm-dip/service-base/commit/e9d3e5b12eb0c4b854d3f3eea3c1bbe3f884f6d7))
* Removed all BC-related adaptations (temporarily, until BC handling specs are officially finalized), to allow creating a release with other fixes ([90e03de](https://github.com/dnpm-dip/service-base/commit/90e03de2002a68b0d1cf40f168b75b88c9515b06))

## [1.2.0](https://github.com/dnpm-dip/service-base/compare/v1.1.2...v1.2.0) (2025-11-19)


### Features

* Adapted Broad Consent validation rules ([8f99fd4](https://github.com/dnpm-dip/service-base/commit/8f99fd48f9d87964dc89f3cd40b4fb6afccf614e))
* Added attribute 'sequenceTypes' to SubmissionReport ([d5e9f7d](https://github.com/dnpm-dip/service-base/commit/d5e9f7d09d69c5d53090cd46124ea769234c8528))
* Added flag to allow BroadConsent deidentification ([8845b00](https://github.com/dnpm-dip/service-base/commit/8845b00ed03ca2749f8d2b35a9f59964e2fc7de7))
* Reworked deidentification logic for PatientRecord transferred to Query module ([da47cc4](https://github.com/dnpm-dip/service-base/commit/da47cc4b381e899c57f484a2c9630e36f3948318))


### Bug Fixes

* Adapted Query execution to be always local as workaround to be in line with current data protection concept ([cfbc965](https://github.com/dnpm-dip/service-base/commit/cfbc9650702dcd52f59a76d624270eb4c2002090))
* Added logic to remove Patient.address in PatientRecord passed to QueryService, as this is only relevant for MVGenomSeq and too identifying ([cfbc965](https://github.com/dnpm-dip/service-base/commit/cfbc9650702dcd52f59a76d624270eb4c2002090))
* Final work on refactored Consent handling, with tests ([00e9958](https://github.com/dnpm-dip/service-base/commit/00e9958ec2b4655e82d798b09398c0905eb133bf))

## [1.1.2](https://github.com/dnpm-dip/service-base/compare/v1.1.1...v1.1.2) (2025-10-15)


### Bug Fixes

* Removed erroneous broad consent validation ([0ab39c4](https://github.com/dnpm-dip/service-base/commit/0ab39c414950581e2c93ef724848e7ba7724375c))

## [1.1.1](https://github.com/dnpm-dip/service-base/compare/v1.1.0...v1.1.1) (2025-10-13)


### Bug Fixes

* Added validation for broad consent resource, to ensure all expected provisions are there ([b6d5287](https://github.com/dnpm-dip/service-base/commit/b6d52875279c6c463a3dfe169d1954c841cdd6a2))
* Fixed bug in filename creation ([6bee022](https://github.com/dnpm-dip/service-base/commit/6bee02235a0c07cb6fccb6f3ab077d0b18f89b22))
* Fixed JSON representation of Map with Enum.Value key as JsObject ([a0c1084](https://github.com/dnpm-dip/service-base/commit/a0c1084f853941dc69c5e4de64821286b294d2b4))

## [1.1.0](https://github.com/dnpm-dip/service-base/compare/v1.0.5...v1.1.0) (2025-10-10)


### Features

* Added new field Submission.Metadata.reasonResearchConsentMissing in non-breaking fashion ([84a493a](https://github.com/dnpm-dip/service-base/commit/84a493a39c12161e2b00e39230e44b156f34b8b0))
* Finished preliminary implementation of (quarterly) reporting for MVH ([84a493a](https://github.com/dnpm-dip/service-base/commit/84a493a39c12161e2b00e39230e44b156f34b8b0))
* Further elaboration of MVH quarterly reporting ([bccd5ac](https://github.com/dnpm-dip/service-base/commit/bccd5ac2c1e41f793007e2c2e05939a59dd52fae))
* Preliminary work on adapting consent handling to new requirements ([0809840](https://github.com/dnpm-dip/service-base/commit/08098404807c7be7eb6e2789442b04971cc3e086))


### Bug Fixes

* Added migration logic from old to new MVH submission and report file naming pattern ([84a493a](https://github.com/dnpm-dip/service-base/commit/84a493a39c12161e2b00e39230e44b156f34b8b0))

## [1.0.5](https://github.com/dnpm-dip/service-base/compare/v1.0.4...v1.0.5) (2025-09-08)


### Bug Fixes

* Fixed bug throwing exceptions when deleting submissions for non-model-project patients ([50bf91b](https://github.com/dnpm-dip/service-base/commit/50bf91b80357eec04e44be80da3676820cf8e5dc))

## [1.0.4](https://github.com/dnpm-dip/service-base/compare/v1.0.3...v1.0.4) (2025-08-21)


### Bug Fixes

* Made projection method for provision type on Consent wrapper object safe, i.e. avoid JSON look-up exception in case of missing elements ([d1a7614](https://github.com/dnpm-dip/service-base/commit/d1a76144839ea6fd797f6e6e1fd05aa7ab991bf4))

## [1.0.3](https://github.com/dnpm-dip/service-base/compare/v1.0.2...v1.0.3) (2025-08-19)


### Bug Fixes

* inlude '0' digit in Hex-Regex ([#4](https://github.com/dnpm-dip/service-base/issues/4)) ([fd82264](https://github.com/dnpm-dip/service-base/commit/fd82264602bff5e5aae0db42596eec53f67b36d8))

## [1.0.2](https://github.com/dnpm-dip/service-base/compare/v1.0.1...v1.0.2) (2025-08-19)


### Bug Fixes

* Added validation for TAN in MVH metadata ([94431ea](https://github.com/dnpm-dip/service-base/commit/94431ea3b76a5e6deaadeb4f398b7ba5db60fe9e))

## [1.0.1](https://github.com/dnpm-dip/service-base/compare/v1.0.0...v1.0.1) (2025-08-11)


### Bug Fixes

* Adapted validation rule to check that MVH inclusion conference date may not be before date of sequencing consent (but possibly on the same day) ([64b4248](https://github.com/dnpm-dip/service-base/commit/64b4248c927e8cb27c4420002bea81aa4f523ba4))

## 1.0.0 (2025-08-06)


### ⚠ BREAKING CHANGES

* Fixed 'missing implementation' issue in mean and median functions

### fix\

* Fixed 'missing implementation' issue in mean and median functions ([8d3ebb7](https://github.com/dnpm-dip/service-base/commit/8d3ebb75c447456729bbad4a59c07c783c02f9ec))


### Features

* Adaptations/Improvements for MVH ([3ae02a7](https://github.com/dnpm-dip/service-base/commit/3ae02a7caa0f91da988142b86864a8e363e93498))
* Adapted Orchestrator; bit of refactoring of MVH data structures ([5489123](https://github.com/dnpm-dip/service-base/commit/5489123047daf355bb24d6bd4435e5662be0eb62))
* Added defaultFilter method to ResultSet (but kept the default filter on Query to keep the API non-breaking for now) ([c7677df](https://github.com/dnpm-dip/service-base/commit/c7677dfe59a05b0ba9991beadd2ef4395f304f1f))
* Added missing attributes to Submission.Report; Adapaed Orchestrator to only forward submissions to MVH service when validation passed ([a0091ce](https://github.com/dnpm-dip/service-base/commit/a0091ce844daf632e27e3539c08058b56f29bc90))
* Added MVH-specific extensions methods for PatientRecord; Adapted Validator using those extension methods ([0de9dff](https://github.com/dnpm-dip/service-base/commit/0de9dffd8559a01056a80d9d1aad3b7cb261770b))
* Added new MVH submission type 'test' ([59b9974](https://github.com/dnpm-dip/service-base/commit/59b9974a4e5c782b0117bc1c844266e7345a7752))
* Added service status info; Moved Entry, Distribution up from 'query' sub-package ([72eb031](https://github.com/dnpm-dip/service-base/commit/72eb03151e201cb2083999906c1c4cf6ac54b782))
* Added some validators for use in derived components ([292d5f8](https://github.com/dnpm-dip/service-base/commit/292d5f8b5ed05edc2dad6fd4706f2121572cc588))
* Added Submission.Report.sequencingType, since the issue reported on BfArM repo that this shouldn't pertain to the clinical data report has been ignored so far; Removed payload from successful upload command response ([e91e40f](https://github.com/dnpm-dip/service-base/commit/e91e40f3c087250ae282d790b737fafff865825b))
* Added ValidationInfo.createdAt and sorting in decreasing order of issue number; Added persistent store for prepared queries ([40779ed](https://github.com/dnpm-dip/service-base/commit/40779ed08b576cd00970b0ee296d1e4083be5013))
* Added validators for MVH Metadata and DataUpload; Adaptations to impacted components ([9e0b071](https://github.com/dnpm-dip/service-base/commit/9e0b071d6de156a8e41544481763bccf27e46482))
* Improvements to base validators; Upgrade of scalatest version ([6eec179](https://github.com/dnpm-dip/service-base/commit/6eec1791547a36b721f69456d347fddd33023e9a))
* Refactored ConnectionStatus usage; (minor) refactoring of Submission to remove status history ([047041b](https://github.com/dnpm-dip/service-base/commit/047041b8269e0cefa3c5241126eed9b67aa52b45))
* Refactored PatientFilter: moved predicate method to extension method for cleaner separation of PatientFilter as DTO and as predicate function ([b658bb6](https://github.com/dnpm-dip/service-base/commit/b658bb6042a21e4b38ea044417b3d5f46ab60b43))
* Refactoring to MVH specs ([901ccbb](https://github.com/dnpm-dip/service-base/commit/901ccbbd955908bf5af3ff8751f16a6c08380f14))
* Work on modelling MVH metadata, esp. consent ([abb9463](https://github.com/dnpm-dip/service-base/commit/abb94630b0f29130005a0d17c41770bdffe4a245))
* Work on MVH Submission.Report handling ([88bee8d](https://github.com/dnpm-dip/service-base/commit/88bee8d70943a2a1b4478fddfd8d0be4b18791a3))
* Worked on Submission.Report generation, with corresponding adaptations to Orchestrator; Added regex validation rules for Study-Ids ([0aba98d](https://github.com/dnpm-dip/service-base/commit/0aba98dee0d32a3de7b6cbf8e0b8b8a32bc0a2b6))


### Bug Fixes

* Adaptation to refactored PatientRecord base ([aafc258](https://github.com/dnpm-dip/service-base/commit/aafc258f3c8127e2596603a347114bb10d01afb4))
* Adapted base PatientRecord validator to refactored base CarePlan ([5d0962c](https://github.com/dnpm-dip/service-base/commit/5d0962c7a23dc375e9f6f510696d9db82649efcb))
* Adapted BaseMVHService and Extensions to use new implicit conversions for Code[NGSReport.Type.Value]; Increased severity level of missing sequencing consent to 'fatal' ([9942aa9](https://github.com/dnpm-dip/service-base/commit/9942aa9c1a9300f67af258a2d8c1ad5aa699ea83))
* Adapted Patient validator to optional address ([e862fe6](https://github.com/dnpm-dip/service-base/commit/e862fe64790ffe55e15365b9c32d73d935d2e774))
* Adapted scalac linting and fixed many reported errors (mostly unused imports) ([2822ee5](https://github.com/dnpm-dip/service-base/commit/2822ee578d0f1e58fedd3aae05c1724d149a334b))
* Adapted validation check that either a sequencing report requested in the MVH context or that the reason for non-sequencing must exist (be defined) ([0cce6e6](https://github.com/dnpm-dip/service-base/commit/0cce6e6b6484e720868959114a54454aa20b8046))
* Adapted validation to check that sequencing reports containing variant findings occur, not just that (possibly empty) reports occur when MVH sequencing was not rejected ([925b638](https://github.com/dnpm-dip/service-base/commit/925b638cfc80efb445404ee3e18b986ff396bb3f))
* Added check to ensure that TANs haven't been used already ([99d4889](https://github.com/dnpm-dip/service-base/commit/99d4889f1dd001102022ef3fbe39725c5b8a92c8))
* Added fallback value for Study-ID validation patterns; Removed check for presence of therapyLine on Therapy base validator ([a31d81a](https://github.com/dnpm-dip/service-base/commit/a31d81addfed001b1ced7e4480fa3d543eb0d736))
* Added more logging output for better error diagnosis in repository components backed by file-system ([f8cc870](https://github.com/dnpm-dip/service-base/commit/f8cc87043642b4143ca07e122e8b9772b86016e0))
* code clean-up ([1d14a0e](https://github.com/dnpm-dip/service-base/commit/1d14a0ec83a3577d017dd5922a4c9a493f627b71))
* Fixed bug due to erroneous pattern match in Orchestrator ([3c674bf](https://github.com/dnpm-dip/service-base/commit/3c674bffc6b4f1864bfe27a9a042b06f00286757))
* Fixed bug in Issue.Path parsing that led to artifact empty entries and thus double slashes upon subsequent String serialization of the path ([c2b6b16](https://github.com/dnpm-dip/service-base/commit/c2b6b16496d439290dfdcd43b69e811cba6e8754))
* Fixed bug in JSON Schemea generation for Submission.Type ([e7193a3](https://github.com/dnpm-dip/service-base/commit/e7193a3635a15204c6edefff24e40ebb1f59c933))
* Fixed bug in Path parsing ([ea48f81](https://github.com/dnpm-dip/service-base/commit/ea48f815735c495abe55bec573a8553c863c2639))
* Fixed bug in pattern matching on save result ([abc7ea5](https://github.com/dnpm-dip/service-base/commit/abc7ea5a077b92066d668b7059e5a3bc163138c2))
* Fixes/improvements to base validators ([d37c431](https://github.com/dnpm-dip/service-base/commit/d37c4316fb701e0faa3ea0a244ae6ce535edd415))
* Made Path parsing test more robust ([6fe81ed](https://github.com/dnpm-dip/service-base/commit/6fe81ed5117b377a702c9abdd01452c112fa9643))

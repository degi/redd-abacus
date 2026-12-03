---
layout: home
title: REDD-Abacus 2 Documentation
---

REDD-Abacus 2 is a Shiny application for analyzing land-cover change, greenhouse-gas emissions, projections, and economic trade-offs.

- **Application & source code:** [https://github.com/degi/redd-abacus](https://github.com/degi/redd-abacus) — launch in R with `shiny::runGitHub("redd-abacus", "degi")` or follow the [local setup instructions]({{ '/manual/#running-the-application' | relative_url }}).

## Start here

- [Run the application and follow the step-by-step guide]({{ '/manual/' | relative_url }})
- [Get the app and source code on GitHub](https://github.com/degi/redd-abacus)
- [Learn about REDD-Abacus 2]({{ '/about/' | relative_url }})

## Analysis workflow

The guide follows the application from spatial inputs through emissions, scenarios, and economic analysis:

1. Prepare land-cover maps, legends, and optional zonation layers.
2. Compare land-cover areas and transitions.
3. Configure biomass carbon stocks and annual GHG fluxes.
4. Create and compare projection scenarios.
5. Review NPV values and abatement-cost results.

## Methods and supporting data

- [Modifying projection items & land-cover transitions]({{ '/ref/modifying-projection-items/' | relative_url }})
- [Basic methods for estimating opportunity cost]({{ '/ref/opportunity-cost-basic-methods/' | relative_url }})
- [Methods, calculations, and assumptions]({{ '/background/' | relative_url }})
- [Input formats, units, and glossary]({{ '/appendix/' | relative_url }})
- [Citations and published reference tables]({{ '/references/' | relative_url }})

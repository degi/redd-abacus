---
layout: home
title: REDD-Abacus 2 Documentation
---

REDD-Abacus 2 is a Shiny application for analyzing land-cover change, greenhouse-gas emissions, projections, and economic trade-offs.

- **Online test app:** [https://degi.shinyapps.io/redd-abacus/](https://degi.shinyapps.io/redd-abacus/) — suitable for test-running the app and small tasks; for heavy use, running it as a local app is recommended.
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

## More documentation

- [Projection workflows and scenario modification guide]({{ '/manual-projection/' | relative_url }})
- [Economic Trade-Off workflow and opportunity-cost methods]({{ '/manual-economic-trade-off/' | relative_url }})
- [Input formats, units, and glossary]({{ '/appendix/' | relative_url }})
- [Citations and supporting sources]({{ '/references/' | relative_url }})

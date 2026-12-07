<p align="center">
  <img src="docs/images/banner.svg" alt="StatiX" />
</p>

<h1 align="center">StatiX</h1>

<p align="center">
  <a href="LICENSE"><img src="https://img.shields.io/github/license/GeiserX/statix" alt="License" /></a>
  <a href="https://owndata.club/projects/isp-software/"><img src="https://owndata.club/assets/badge/member.svg" alt="Member of OwnDataClub" /></a>
</p>

<p align="center">ISP network statistics and monitoring dashboard</p>

---

An R/Shiny webapp that shows graphics for an ISP. It includes:

1) Graphics for connected PPPoE users in the entire network
2) Graphics for connected users split by service
3) Graphics for inbound/outbound traffic in the Area Border Routers
4) Graphics for HotSpot users
5) A search tool to find issues of HotSpot users: where the user is located and the stats of the connection.

## Quick start

You need MongoDB on `localhost:27017`, MySQL access to the RADIUS server, and R with `shiny`, `RMongo` (from the CRAN archive), `RMySQL`, `dplyr`, `ggplot2`, `scales`, `stringr` and `rjson`. The Traffic and HotSpot tabs need more; [Getting started](https://geiserx.github.io/statix/getting-started/) lists it. The collector writes `listaMKT.csv` to `/home/tecnico/EstadisticasWEB`, where the app reads it, so clone the repo there or edit `scriptServicioBBDD.R` line 20. Set the RADIUS host and password in the collector. The collector loops forever, so start it in the background, then the web app:

```bash
Rscript scriptServicioBBDD.R &
Rscript -e 'shiny::runApp(".", port = 8081, host = "127.0.0.1")'
```

Open http://127.0.0.1:8081. The `AtStartup*.sh` scripts show which collector feeds which tab.

## Documentation

The docs are at [geiserx.github.io/statix](https://geiserx.github.io/statix/).

- [Getting started](https://geiserx.github.io/statix/getting-started/): what it needs, the archived R packages, the first run, starting at boot
- [Usage](https://geiserx.github.io/statix/usage/): the five tabs and what each chart shows
- [Configuration](https://geiserx.github.io/statix/configuration/): every setting, file by file and line by line
- [How it works](https://geiserx.github.io/statix/how-it-works/): the collectors, what MongoDB stores, the security model
- [Troubleshooting](https://geiserx.github.io/statix/troubleshooting/): blank charts, empty lists, wrong traffic points, and what to put in an issue

## Related projects

- [genieacs-container](https://github.com/GeiserX/genieacs-container): Helm chart and container for GenieACS TR-069
- [router-express](https://github.com/GeiserX/router-express): auto-configures client routers and syncs databases
- [services-isp](https://github.com/GeiserX/services-isp): automates common ISP operational tasks
- [ScriptPoblar](https://github.com/GeiserX/ScriptPoblar): adopts a whole network of devices into CRM Control in parallel

## Support this project

**Disclosure.** The links in the list below are affiliate links: if you sign up through them, the maintainer earns a commission at no extra cost to you.

- [Hostinger VPS](https://www.hostinger.com/vps-hosting?REFERRALCODE=ZETQINFOOMAB): 20% off your first plan with code `ZETQINFOOMAB`, for a VPS for the dashboard, its collectors and MongoDB.
- [Railway](https://railway.com?referralCode=QfZlHJ): $20 of starter credit when you move to a paid plan, to host the Shiny app and its database as managed services.

See every offer and more ways to support GeiserX at [geiserx.github.io/referrals](https://geiserx.github.io/referrals/).

[CashPilot](https://github.com/GeiserX/CashPilot) is a self-hosted dashboard that runs passive-income apps on hardware you already have. What it earns depends on your country, ISP and hardware. Its sign-up links are referral links that also support these projects.

A star on GitHub helps other people find the project. You can also back the work on [GitHub Sponsors](https://github.com/sponsors/geiserx), [Patreon](https://www.patreon.com/geiser) or [Buy Me a Coffee](https://www.buymeacoffee.com/geiser).

## License

[GPL-3.0-or-later](LICENSE)

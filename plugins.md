Google Antigravity has an official Plugin Marketplace, launched October 29, 2026, plus a large community ecosystem on GitHub. Here is what I found as of late November 2026. I read Google's own docs and blog, the marketplace page, and two curated GitHub lists. The marketplace changes often and the community lists are long, so treat this as a thorough snapshot rather than a guaranteed complete inventory.

### Official Google plugins (antigravity-plugins-official)

**Cloud & Data**

- Firebase Bundle: Firestore, Authentication, App Hosting, and Firebase AI Logic, plus security-rules tooling
- Google Cloud Developer: gcloud safety checks, IAM/ADC setup, and the Developer Knowledge MCP server
- Data Agent Kit Starter Pack: BigQuery, dbt, Spark, Dataflow, and related data-engineering skills
- Looker: managed Looker MCP server for models, Looks, dashboards, and LookML
- Google Developer Knowledge: search over official Google developer docs

**AI & Science**

- Gemini API: Interactions API, Live API, and GenAI SDK patterns
- Google Antigravity SDK: skills for building agents with the Python SDK
- Science, with four sub-plugins: Science Overview, Chemistry, Genomics, Scientific Literature, and Structural Biology
- Robotics: MuJoCo simulation, motion planning, and a 3D sidecar
- Google Health Developer: Health API docs and OAuth/webhook guidance
- Elephant-Goldfish Model: spec and design-doc review

**Web & Chrome**

- Chrome DevTools: DevTools MCP server for debugging, performance, and Puppeteer automation
- Modern Web Guidance: current web platform and Manifest V3 best practices

**Mobile & Maps**

- Android CLI: project scaffolding, device testing, and R8 and Play compliance checks
- Dart and Flutter: Dart MCP server plus Flutter skills and an accessibility agent
- Google Maps Platform: Maps, Places, Routes, Geocoding, and related APIs
- Google Home Developer: Matter, Thread, and Google Home API docs

**Google Workspace**

- Gmail, Google Docs, Google Sheets, Google Slides, Google Drive, Google Calendar

### Partner plugins (antigravity-plugins-partners)

- **Observability & incidents:** Datadog, Grafana Cloud, Better Stack, incident.io, Arize AX
- **Infrastructure, data & quality:** Cloudflare, Vercel, Clerk, Neo4j, SonarQube, Scandit SDK, TestMu AI, Spacefast
- **Productivity & knowledge work:** Notion, Linear, ClickUp, Granola, Docusign, Stripe
- **Design & media:** Figma, invideo
- **Search & research:** Tavily, Keenable SELECT
- **Other:** Levels.fyi (compensation data)

Datadog, Figma, Linear, Notion, Stripe, and Vercel are the featured partners on the marketplace front page.

### Community plugins (not in the official marketplace)

These come from two curated GitHub lists, biTQ-m/awesome-antigravity-plugins and wllzhang/awesome-antigravity-tools, and are maintained by third parties.

- **Desktop UI & sidecars:** AGY Floating HUD, Postman Studio, Voice Reader, AGY Powertools, Antigravity Sidecar Studio, Antigravity Doc Preview, Antigravity Pulse, Antigravity Inline Editor
- **Telemetry, quotas & statuslines:** AGY Statusline, AGY Capsule, Antigravity Context Mode, AGY Context Dashboard, AGY Powerline, AGY HUD, Antigravity Desktop Context, Antigravity Dashboard, AGY Context, AGY Usage, AGY Lens, Antigravity Status Monitor, vscode-antigravity-cockpit, Antigravity-Manager
- **Performance & workflow:** AGY Fast, AGY Dart, AGY Fast IO, Antigravity Conversation Renamer MCP, AGYStack, Mission Control for Antigravity, CodeRabbit Antigravity Plugin, AGY GCP Companion
- **Browser & computer use:** Antigravity Flow, Computer Use AGY, Antigravity Cua Driver, Firecrawl Antigravity Plugin, GDM Robotics Plugin (official DeepMind, separate repo)
- **Cross-agent bridges & ACP:** AGY Staff, Antigravity ACP, Antigravity Plugin for Claude Code, AGY Bridge, AGY MCP, NotebookLM via Antigravity, agy-remote-wecom, pi-antigravity-acp-provider

The full community lists run longer than this, so check the two repos for the rest.

### Notes

- To browse the official catalog, open Customizations > Marketplace in the Antigravity App, or run `agy plugin install <name>` in the CLI.
- Plugins can bundle shell hooks, MCP servers, and rules that run automatically. Review anything from the community lists before installing it, especially the unofficial ones.
- The marketplace's own docs page shows only a featured subset, so some plugins above came from the blog and partner pages rather than the front page.

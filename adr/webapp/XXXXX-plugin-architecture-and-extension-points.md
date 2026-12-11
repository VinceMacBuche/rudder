# Plugin architecture: organization, dependencies, wiring, lifecycle and extension points

* Status: proposed
* Deciders: <!-- to fill -->
* Date: 2026-12-11

## Context

Rudder is a complete product on its own. A plugin adds an optional feature on top of it: vulnerabilities, system
updates, security benchmarks, authentication backends, change validation... A plugin can be installed, disabled
(its license expires) or removed at any time, alone or together with any other set of plugins. Neither Rudder nor
the other plugins may break, or behave differently, because of that.

Each plugin is built against one fixed Rudder version (the `A.B.C` part of the plugin version, set by
`main-build.conf`) and must be rebuilt for every Rudder release. A Scala plugin is a jar that `rudder-package` adds
to the webapp classpath: it shares the webapp class loader, and everything public in the webapp is reachable from
it. There is no separate plugin API: the contract is the whole webapp code of that Rudder version.

At boot, `Boot.initPlugins` finds plugins by reflection: every subtype of `RudderPluginModule` in packages
`bootstrap.rudder.plugin` and `com.normation.plugins` is loaded by reading its `MODULE$` field. Then, for each
plugin, `Boot` calls `RudderPluginDef.init` (timed by `BootProgress` under `BootPhase.Plugins`), registers its
`apis`, adds its `basePackage` to Lift, and later folds its menus into the site map. `postPluginInitActions` runs
once all plugins are initialized.

`RudderPluginDef` (`init`, `apis`, `pluginMenuEntry`, `basePackage`, `status`) is the only *declared* contract. In
practice plugins extend Rudder through about twenty registries spread across core services, reached through the
`RudderConfig` singleton, plus the Lift snippet extension mechanism (`ExtendableSnippet`). None of this is
documented, and every plugin wires it its own way. Reading all Scala plugins of `rudder-plugins` and
`rudder-plugins-private` (9.2) shows:

1. **Effects run in the initializer of the plugin `object`.** The body of `XxxConf` registers hooks, scores, roles
   and authorization kinds, reads and writes LDAP, cleans data and starts work, often with `.runNow` (cve: 6,
   system-updates: 4, auth-backends: 10). That code runs when `Boot` reads `MODULE$`, *before* any plugin `init`.
   It is not timed by `BootProgress`, its order is the order of `val` declarations, and a failure happens at
   class-loading time.
2. **The split between the object body and `init` is arbitrary.** cve starts its scheduler in `init` but
   registers everything else in the body; system-updates does everything in the body.
3. **`RudderConfig` is used as a service locator** outside the wiring object: in snippets and comet actors
   (change-validation), in API classes (auth-backends), in `PluginDef` (security-benchmarks, multi-tenants, dsc).
   Several plugins also reach `RudderConfig.rci`, the internal service container (cve, security-benchmarks,
   system-updates).
4. **`PluginDef` and `Conf` reference each other.** `Conf` builds the `PluginDef`, which reads `Conf` back
   (`CveConf.checkCveApi`, `CveConf.bootstrapCheck`); it works only thanks to lazy initialization.
5. **A plugin downcasts a core service to its implementation**:
   `RudderConfig.tenantService.asInstanceOf[InMemoryTenantService].setTenantEnabled(true)` (multi-tenants).
6. **Two plugins bypass the API framework**: branding calls `rudderApi.addModules` directly, and
   node-external-reports appends a `RestHelper` to `LiftRules.statelessDispatch`. The second one escapes the central
   plugin-status and authorization checks of [ADR 28612](28612-dynamic-checking-of-plugin-status-in-menu-and-api.md).
7. **Lift UI extensions rely on unchecked strings.** A plugin extends a core snippet by returning
   `Map[String, NodeSeq => NodeSeq]` keyed by dispatch names, and its transformations select elements of the core
   HTML with CSS selectors (`#nodeDetails`, `#rudder-navbar`, `#user-menu`, `.logo-lg`…). Renaming an id in a core
   template breaks a plugin silently. Nothing prevents composing a key that the core snippet does not expose
   (branding composes `css` and `js` on `Settings`, which exposes only `body` and `mainTabContent`). Some core
   templates also contain placeholders named after a given plugin (`#plugin-cve-container`, `#acl-app`,
   `#tenants-app`).

8. **Dependencies go the wrong way.** The core knows some plugins by name: its templates hold
   `#plugin-cve-container`, `#cve-container`, `#system-update-container`, `#acl-app`, `#tenants-app`, and the
   system-updates score lives in core (`score/SystemUpdateScore.scala`, `DisplayNode`). Plugins also know each
   other: cve and system-updates both define the same parent menu `400-patch-management`, each one choosing its label
   by testing whether the other is installed (`PluginsInfo.plugins.isDefinedAt(PluginName("rudder-plugin-cve"))`)
   and reading the other's rights by name (`parseRight("system_update_read")`). system-updates even declares a class
   in the cve package (`com.normation.plugins.cve.extension.SystemUpdateNodeDetailsExtension`). The right pattern
   exists too: api-authorizations lists the APIs of all plugins by asking the core (`PluginsInfo.pluginApisDef`),
   without knowing any of them.

These are the same problems the core already solved for itself (constructor injection in `RudderConfig`,
`BootstrapChecks`, `BootProgress`, central API checks), not applied to plugins.

## Decision

### 1. General organization: Rudder never depends on plugins, plugins never depend on each other

Dependencies only go one way: **plugins depend on Rudder, never the reverse, and never on each other.**

```
  plugin A      plugin B      plugin C
      \            |            /
       \           |           /      extension points, registries, core APIs
        v          v          v
   +--------------------------------+
   |             Rudder             |   owns every shared concept
   +--------------------------------+
```

- **Rudder does not depend on any plugin.** No plugin name, class, package, right, score id, API path or
  plugin-named HTML anchor appears in core code or templates. Rudder offers generic concepts (a score, a campaign
  type, an authorization kind, an extension slot, a menu section) and plugins fill them. When Rudder must display
  something a plugin provides, it offers a generic slot and the plugin registers into it.
- **A plugin is independent.** It does not import another plugin's code, test whether another plugin is installed,
  or use another plugin's rights, ids or endpoints as strings. It behaves the same whether other plugins are
  installed or not.
- **Plugins interact only through Rudder.** When two plugins must share something (a menu section, a dashboard, a
  right, data), that thing becomes a core concept: Rudder owns it, each plugin registers to it, and a plugin that
  needs to know what others provide asks Rudder through a registry (as api-authorizations does with
  `PluginsInfo.pluginApisDef`). If the needed concept or registry does not exist yet, it is added to the core
  first, with an extension point (section 5).
- **Code shared by several plugins** but meaningless for the core goes to a shared plugin library
  (`plugins-common`, `common-elm`), not into one plugin imported by another.

This is what makes a plugin installable, disablable and removable on its own, and what lets the core change
without coordinating with every plugin release.

### 2. Code layout

- `bootstrap.rudder.plugin` holds only the wiring object `XxxConf extends RudderPluginModule` and the plugin
  `BootstrapChecks` classes.
- Plugin code lives in `com.normation.plugins.<plugin>`, laid out by bounded context like core code
  (`rudder-scala/100`): `api/`, `snippet/`, `extension/` for the web adapters, one sub-package per sub-domain for
  large plugins (`cve/check`, `systemupdates/campaigns`).
- `XxxPluginDef` lives in the plugin package and receives everything it needs by constructor. It never reads
  `XxxConf`.

### 3. `XxxConf` is the composition root, and the only one

- `XxxConf` is to a plugin what `RudderConfig` is to the core: a plain object with `lazy val`s, building traits
  and their implementations, injected by constructor.
- **It is the only place allowed to read `RudderConfig`.** Snippets, APIs, services, extensions and `PluginDef`
  receive their dependencies as constructor parameters.
- A plugin does not use `RudderConfig.rci`. If a service it needs is not exposed by `RudderConfig`, it is added
  there.
- A plugin never downcasts a core service. A missing capability is added to the core trait.

### 4. The object body is pure; every effect runs in `init`

The body of `XxxConf` only *builds* values. Registrations, hooks, roles, authorization kinds, bootstrap checks,
data initialization and background jobs are *described* as one `IOResult[Unit]` and run from `PluginDef.init`,
which is the boot boundary sanctioned by `rudder-scala/302`. Steps run in this order:

1. bootstrap checks (schema, migrations): what follows may depend on them;
2. registrations with core registries (catalog below);
3. start of background work (schedulers, fibers).

```scala
object XxxConf extends RudderPluginModule {
  lazy val pluginStatusService = new CheckRudderPluginEnableImpl(RudderConfig.nodeFactRepository, RudderConfig.instanceIdService)
  lazy val xxxRepository: XxxRepository = new XxxRepositoryImpl(RudderConfig.doobie)
  lazy val onNodeAccepted = new XxxOnNodeAccepted(xxxRepository)

  lazy val initProgram: IOResult[Unit] = for {
    _ <- BootProgress.stepZIO(BootPhase.Plugin("xxx"), "checks")(bootstrapChecks)
    _ <- RudderConfig.nodeFactRepository.registerChangeCallbackAction(onNodeAccepted)
    _ <- xxxScheduler.start
  } yield ()

  override lazy val pluginDef: RudderPluginDef = new XxxPluginDef(pluginStatusService, xxxApi, initProgram)
}

class XxxPluginDef(override val status: PluginStatus, api: XxxApi, initProgram: IOResult[Unit]) extends DefaultPluginDef {
  def init: Unit = initProgram.runNow // the boot boundary
}
```

Moving registrations from the object body to `init` does not change what the core sees: both happen inside
`Boot.initPlugins`, and the registries are consumed by request handling or by `postPluginInitActions`, which runs
after all `init`s. What changes is that plugin initialization is timed, ordered explicitly, and visible in one
place.

### 5. Extension points form a closed catalog

A plugin *uses* core services freely (through constructor injection as above). It *extends* the core only through
the following points. A plugin that needs another one adds it to the core: a trait for the contract, a registration
method on the owning service, and a line in this table.

| Domain | Registration | Contract |
|---|---|---|
| Plugin | discovered by `Boot` | `RudderPluginModule`, `RudderPluginDef` (`init`, `apis`, menus, `basePackage`, `status`) |
| Boot | run from `init` | `BootstrapChecks`, `SequentialImmediateBootStrapChecks` |
| REST API | `RudderPluginDef.apis` only | `PluginLiftApiModuleProvider`, `EndpointSchema`, `LiftApiModule` (ADR 28612) |
| UI | `snippetExtensionRegister.register` | `PluginExtensionPoint[T]` on a core `ExtendableSnippet` (section 6) |
| UI | `Settings.addTab` / `addTabContent`, `TabUtils.addTab` | tab content inside an extension |
| Authorization | `AuthorizationType.addAuthKind` | enumeratum `AuthorizationType` of the plugin |
| Authorization | `RudderRoles.registerBuiltin` | plugin role, or rights added to a built-in role |
| Authorization | `ApiAuthorizationLevelService.overrideLevel` | ACL level for API accounts |
| Authentication | `authenticationProviders.addProvider`, `addSpringAuthenticationProvider` | Spring `AuthenticationProvider` |
| Tenants | `TenantService.setTenantEnabled` | through the `TenantService` trait |
| Nodes | `NodeFactRepository.registerChangeCallbackAction` | `NodeFactChangeEventCallback` |
| Policy generation | `policyGenerationHookService.appendPreGenCodeHook` | `PromiseGenerationHooks` |
| Policy generation | `RuleValGeneratedHookService.addHook` | `RuleValGeneratedHook` |
| Policy generation | `agentRegister.addAgentLogic` | `AgentSpecificGeneration` |
| Properties | `propertyEngineService.addEngine` | `RudderPropertyEngine` |
| Compliance | `ComputeNodeStatusReportService.addHook` | `NodeStatusReportUpdateHook` |
| Score | `ScoreService.registerScore`, `ScoreServiceManager.registerHandler` | `ScoreEventHandler` |
| Campaigns | `MainCampaignService.registerService`, `JsonCampaignSerializer.addJsonTranslater`, `JSONReportsHandler.addHandler` | `CampaignHandler`, `JSONTranslateCampaign`, `JSONReportsHandler` |
| Workflows | `WorkflowLevelService.overrideLevel` | `WorkflowLevelService` |

Core also exposes registries no plugin uses today (`NewNodeManager.appendPostAcceptCodeHook`,
`NodeConfigurationService.addHook`, `UpdateTechniqueLibrary.registerCallback`,
`RudderUserDetailsFile.registerCallback`). They stay available and are added to the table when a plugin starts
using one.

Not allowed: `LiftRules.statelessDispatch`/`dispatch`/`RestHelper`, direct `rudderApi.addModules`, and any other
`LiftRules` mutation, all of which bypass the plugin status and authorization checks.

### 6. Lift UI extensions

A plugin changes a core page only through `PluginExtensionPoint[T]`, whose `guard` disables the transformation
when the plugin is disabled. The extensible core snippets are:

| Core snippet | Kind | Dispatch keys |
|---|---|---|
| `ShowNodeDetailsFromNode` | Secure | `popupDetails`, `popupCompliance`, `popupSystem`, `mainDetails`, `mainCompliance`, `mainSystem` |
| `HomePage` | Secure | `pendingNodes`, `acceptedNodes`, `rules`, `directives`, `groups`, `techniques`, `details`… |
| `VulnPatchDashboard` | Secure | `details` |
| `Groups` | Secure | `head`, `detailsPopup`, `initRightPanel`, `groupHierarchy` |
| `NodeGroupForm` | Secure | `showForm`, `showGroup` |
| `CommonLayout` | Default | `display` |
| `Login` | Default | `display` |
| `UserInformation` | Default | `userCredentials`, `logout` |
| `ApiAccounts` | Default | `render`, `body` |
| `Settings` | Default | `body`, `mainTabContent` |
| `Maintenance` | Default | `body`, `healthCheckTab`, `reportsDatabaseTab`, `hooksTab`, `techniqueTreeTab` |

Rules:

- A plugin composes only keys exposed by the snippet's `mainDispatch`.
- The elements a plugin selects in a core template are part of the contract. A core template marks each of them
  as an extension anchor, and changing one is a breaking change for plugins, to be handled like an API change.
- New anchors are named after the slot (`home-dashboard`), not after a plugin.
- A new plugin screen is a plugin page (menu entry, Lift template, Elm app), not an extension of a core snippet.
- Comet actors, `LiftRules.statefulRewrite` and new `JsRaw` are not used in new plugin code.

## Consequences

- A plugin can be installed, disabled or removed without any change in Rudder or in other plugins, and Rudder can
  evolve without knowing which plugins exist.
- Sharing between plugins costs more up front: the shared concept must first be designed in core, with its
  extension point, before two plugins can use it.
- Reading `XxxConf` tells what a plugin builds; reading its `init` tells what it does to Rudder at boot, in order.
  Plugin initialization time is reported by `BootProgress`, and an initialization failure is reported as such
  instead of as a class-loading error.
- Plugin services are testable with plain constructor injection: no `RudderConfig` is needed outside the wiring
  object.
- The list of extension points becomes a document to maintain: adding one to core means updating this ADR.
- The core takes on small changes: expose in `RudderConfig` the services plugins read from `rci` (today
  `scoreService`, `scoreServiceManager` and `ruleValGeneratedHookService`; plugins also go through `rci` for services
  already exposed, like `propertiesRepository`),
  add the missing method to `TenantService`.
- Existing plugins must be migrated. This is not urgent and can be done plugin by plugin, starting with:
  - node-external-reports: move its `RestHelper` to `RudderPluginDef.apis` (security: it bypasses central checks);
  - branding: declare its API through `apis`;
  - multi-tenants: remove the downcast;
  - cve and system-updates: move the shared "Patches & vulnerabilities" menu section into core, stop testing each
    other's presence and reading each other's rights, and move `SystemUpdateNodeDetailsExtension` back into the
    system-updates package;
  - core: replace the plugin-named anchors of `index.html`, `vuln-patch-dashboard.html` and `apiManagement.html`
    by generic slots, and see whether the system-updates score code still belongs in core;
  - all plugins: move effects from the object body to `init`; stop reading `RudderConfig` outside `Conf`.

### Possible follow-ups (not decided here)

- Change `RudderPluginDef.init: Unit` into `def init(): IOResult[Unit]` and let `Boot` run it, which removes the
  last `.runNow` from plugins.
- Make `ExtendableSnippet` log a warning when a plugin composes a key that the snippet does not expose.
- Replace the dispatch-key strings by a closed type per snippet (enumeration or opaque type), so that a wrong key
  does not compile.

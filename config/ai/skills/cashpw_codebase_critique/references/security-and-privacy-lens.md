# Security and Privacy Lens

Load alongside Critique Rubric only when `codebase-map.md` shows external or
untrusted ingress, auth or RPC access control, user or location PII, persisted
user records, or agent-tooling trust seams. Leave storage isolation, overload
protection, and concurrency correctness to the Data and Distributed Systems
Lens. Report concrete exploit paths, privilege gaps, or privacy policy risks
verified in source, and emit `"None"` when clean.

Fast-skip rule: emit `"None"` immediately for RPC ACL, Datapol, and Wipeout
checks when `codebase-map.md` shows no serving RPCs, `.proto` schemas, or
persisted end-user data.

## Trust Boundaries, Auth, and RPC Access Control

-   **Missing or overbroad RPC ACLs (`RpcSecurityPolicy`)**:
    -   Flag serving RPC handlers, admin methods, or debug endpoints lacking
        explicit `RpcSecurityPolicy` (`creds_policy`) checks or permitting broad
        production groups on sensitive mutations, which widens lateral-movement
        blast radius.
    -   Flag unauthenticated internal reads missing day-1 Read ACLs, which hides
        caller identity and blocks safe eventual turndown.
-   **Confused-deputy, IDOR, and End User Credentials (EUC) gaps**:
    -   Flag handlers trusting caller-supplied user IDs (such as `gaia_id` or
        `user_id` fields in request protos) without verifying them against
        authenticated `EndUserCredentials` (EUC) or peer identity (inbound
        IDOR).
    -   Flag middle-tier services calling privileged backends under their own
        role account without checking end-user authorization or forwarding
        `EndUserCredentials` (EUC), letting a low-privilege caller read or
        mutate another user's data.
-   **Exploit-oriented ingress validation**:
    -   Flag untrusted URLs or hostnames fetched without allowlisting or SSRF
        protections, and unparameterized inputs reaching SQL, F1, or search
        queries (injection).
    -   Flag untrusted external wire payloads parsed without size, count, or
        nesting-depth bounds, exposing resource-exhaustion DoS.
-   **Auth error and existence leakage**:
    -   Flag external-facing endpoints leaking backend credential failures or
        private resource existence through raw downstream `PERMISSION_DENIED` or
        `UNAUTHENTICATED` responses instead of enforcing the boundary contract;
        consult `evaluating-rpc-error-codes`.

## Privacy, Datapol, Location PII, and Data Lifecycle

-   **Missing or inaccurate Datapol proto annotations**:
    -   Flag `.proto` files carrying user identifiers, user content, or location
        data that omit
        `storage/datapol/annotations/proto/semantic_annotations.proto`
        annotations, use legacy `ST_NOT_REQUIRED`, or misclassify sensitive
        fields as `ST_GOOGLE_OPERATIONAL_DATA`; consult `datapol-annotator`.
    -   Automated redaction and log access controls depend on accurate
        field-level or message-level `datapol.semantic_type` annotations, so
        gaps silently widen data exposure.
-   **Location PII and `datapol.location_qualifier` gaps**:
    -   Flag precise user location or route fields (GPS coordinates, waypoints,
        trip geometry, or session tokens more granular than 3 sq km or tied to
        fewer than 1,000 users) missing `ST_LOCATION` with
        `(datapol.location_qualifier) = { precise_location: true }` (or
        `msg_location_qualifier`).
    -   Flag fields that conflate tracked user location with manually entered
        places (`user_place_of_interest`, `non_user_location`) or public points
        of interest (`non_user_location`), skewing retention and policy rules.
-   **PII and location leaks in logs, errors, and metrics**:
    -   Flag raw latitude/longitude pairs, route geometries, addresses, user
        queries, Gaia IDs, or bearer tokens interpolated into `LOG(...)` calls,
        returned error messages, debug dumps, or Monarch/Streamz metric labels,
        which bypasses Datapol redaction and extends retention.
-   **Wipeout, Takeout, and retention blind spots**:
    -   Flag persisted user records, secondary caches, or derived indexes
        lacking owner keys, TTLs, or Wipeout and Takeout integration so deleted
        user data lingers past retention limits.
    -   Verify that offline Wipeout and Takeout readers cover every live schema
        version and secondary copy of persisted user data.
-   **Purpose-limitation and cross-surface drift**:
    -   Flag user or location data copied from a serving path into offline
        analytics, debug traces, or cross-product stores without explicit
        retention bounds or purpose-limited schemas.

## Agent, CLI, and Developer-Tooling Trust Seams

-   **Untrusted external text reaching shells, templates, or agent sinks**:
    -   Flag untrusted text from Buganizer comments, Critique descriptions,
        commit messages, web pages, or prompt inputs interpolated into shell
        command strings (`sh -c`, raw flags) or rendered code and prompt
        templates without strict argv separation, escaping, or untrusted-data
        framing, creating command-injection and prompt-injection surfaces.
    -   Flag untrusted external text written unescaped into Markdown, Buganizer,
        or Critique comment sinks that downstream AI agents read, creating
        indirect prompt-injection surfaces.
-   **Secret or sensitive-data leakage into CitC or corp sinks**:
    -   Flag scripts, CLIs, or agent workflows writing credentials, tokens,
        cookies, downloaded payloads, or private user artifacts inside a CitC
        workspace, because CitC is world-readable across corp and retains
        deleted files permanently in `.snapshot/`.
    -   Flag logs, crash dumps, or error outputs posted to outbound corp sinks
        (`Buganizer`, `Critique`, `Chat`, `G3N`) without redacting tokens,
        credentials, cookies, or sensitive paths.
-   **Unconstrained autonomous mutations and credential scope**:
    -   Flag agent runners or automation CLIs performing destructive writes,
        external posts (Critique comments, Buganizer edits, CL mail or submit),
        or broad network actions without explicit allowlists, dry-run gates, or
        least-privilege credentials.
    -   Flag autonomous workflows using unscoped external searches (e.g., global
        bug or CL title matching) to select mutation targets or deduplicate
        records, letting external text spoof target selection.
-   **Path traversal and symlink escapes**:
    -   Flag local tools accepting task-supplied filenames, archive entries, or
        workspace paths without canonicalizing paths inside the intended root,
        allowing reads or writes to escape workspace boundaries.

## Verification and Silence-First Check

-   Confirm real caller identities, Borg or Boq RPC policy configs, `.proto`
    imports, and data sinks in source before raising a finding, rather than
    flagging hypothetical threats on trusted internal-only utilities.
-   Emit `"None"` when boundaries are clean or no verified security or privacy
    gap exists.

---
name: firefox-tabs
description: Read and close Jason's Firefox tabs. Use when asked about open browser tabs, or to close or tidy them.
---

# Firefox tabs

`firefox-tabs` talks to Firefox's built-in remote control (WebDriver BiDi on
`127.0.0.1:9222`). Run it with the Bash sandbox disabled; it needs that local
port.

    firefox-tabs list          # {"url": ...} per tab, in tab order
    firefox-tabs close URL...  # closes every tab at exactly those URLs
    firefox-tabs dedupe        # keeps the first tab at each URL, closes the rest

Each run opens its own session, and Firefox's tab ids change between sessions,
so name tabs by URL. Closing is permanent: show Jason what will close and wait
for his go-ahead, unless he already asked for exactly that.

## Turning remote control on

Remote control is a preview in Firefox 160 with no button yet, so Jason turns it
on in each Firefox session. When nothing listens on 9222, give him these steps:

1. `about:config`: set `remote.experimental.dynamicstart.enabled` and
   `devtools.chrome.enabled` to `true` (once per profile).
2. Browser Console (⌘⇧J), run:

       await ChromeUtils.importESModule("moz-src:///browser/components/remotecontrol/RemoteControlServers.sys.mjs").RemoteControlServers.start()

   A banner says remote control is on.
3. Each `firefox-tabs` run makes Firefox ask him to allow the connection,
   unless he ticked "remember".

The banner's "Turn off remote control" stops the servers; repeat step 2 to
start them again.

## When it fails

- `Maximum number of active sessions`: a session outlived its connection.
  Ask Jason to click Disconnect on the "An application is now controlling this
  browser session" banner, or turn remote control off and on.
- `session.new: no response`: he hasn't answered the allow prompt within two
  minutes.

This mode leaves Firefox's preferences alone. Starting Firefox with
`--remote-debugging-port` instead turns off Safe Browsing, updates and tab
unloading for automation, so don't suggest it.

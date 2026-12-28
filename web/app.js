// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
"use strict"

// The page is worked out again from the state after each change, and only what differs
// is touched. Names of files and devices come from elsewhere, so everything is put in
// as text. Nothing is ever read as HTML.

const glyphs = {
    bell: "M6 17V11A6 6 0 0 1 18 11V17L20 19H4Z M10 22H14 M12 3V5",
    gear: "M19 8A3 3 0 1 1 13 8A3 3 0 1 1 19 8 M3 8H13 M19 8H21 M11 16A3 3 0 1 1 5 16A3 3 0 1 1 11 16 M3 16H5 M11 16H21",
    left: "M15 6L9 12L15 18",
    leave: "M10 4H4V20H10 M15 8L19 12L15 16 M19 12H9",
    home: "M4 11L12 4L20 11V20H14V14H10V20H4Z",
    both: "M8 3H20V16H8Z M4 8V21H16",
    restore: "M4 12A8 8 0 1 0 7 6 M4 4V9H9 M12 8V12L15 14",
    folder: "M3 5H10L13 8H21V20H3Z",
    plus: "M5 12H19 M12 5V19",
    laptop: "M5 5H19V15H5Z M2 19H22",
    desktop: "M3 4H21V16H3Z M9 20H15 M12 16V20",
    phone: "M7 2H17V22H7Z M11 19H13",
    server: "M4 4H20V10H4Z M4 14H20V20H4Z M7 7H7.5 M7 17H7.5",
    right: "M9 6L15 12L9 18",
    search: "M17 10A7 7 0 1 1 3 10A7 7 0 1 1 17 10 M15 15L21 21",
    filter: "M3 5H21L14 13V20L10 18V13Z",
    trash: "M3 6H21 M9 6V3H15V6 M5 6L6 21H18L19 6 M10 10V17 M14 10V17",
    close: "M6 6L18 18 M6 18L18 6",
    check: "M4 12L10 18L20 6",
    edit: "M4 16L17 3L21 7L8 20L4 21Z M14 6L18 10",
    today: "M16 12A4 4 0 1 1 8 12A4 4 0 1 1 16 12 M12 2V4 M12 20V22 M2 12H4 M20 12H22 M5 5L6 6 M18 18L19 19 M5 19L6 18 M18 6L19 5",
    moon: "M20 15A9 9 0 0 1 9 4A9 9 0 1 0 20 15Z",
    help: "M22 12A10 10 0 1 1 2 12A10 10 0 1 1 22 12 M9 9A3 3 0 1 1 14 11L12 13V14 M12 17V17.5",
    pause: "M8 5V19 M16 5V19",
    play: "M7 4L19 12L7 20Z",
    link: "M10 14L14 10 M8 10L5 13A4.3 4.3 0 0 0 11 19L14 16 M10 8L13 5A4.3 4.3 0 0 1 19 11L16 14",
    text: "M5 3H15L19 7V21H5Z M8 11H16 M8 15H14",
    image: "M3 4H21V20H3Z M3 17L9 11L14 16L17 13L21 17 M16 8.5H16.5",
    refresh: "M20 10A8 8 0 1 0 19 16 M20 4V10H14"
}

// ------------------------------------------------------------ building the page

function h(tag, props, ...children) {
    const node = tag === "svg" || tag === "path" ? document.createElementNS("http://www.w3.org/2000/svg", tag) : document.createElement(tag)
    for (const [key, value] of Object.entries(props || {})) {
        if (value === undefined || value === null || value === false) continue
        if (key.startsWith("on")) node[key] = value
        else node.setAttribute(key, value === true ? "" : value)
    }
    node.append(...children.flat(9).filter(child => child !== null && child !== undefined && child !== false && child !== "").map(child => child instanceof Node ? child : String(child)))
    return node
}
const glyph = (name, extra) => h("svg", {class: "glyph " + (extra || ""), viewBox: "0 0 24 24", "aria-hidden": "true"}, h("path", {d: glyphs[name] || glyphs.desktop}))
const button = (text, onclick, kind, icon, more) => h("button", {type: "button", class: "button " + (kind || ""), onclick, ...more}, icon && glyph(icon), text)
const plain = (text, onclick, label) => h("button", {type: "button", class: "plain", onclick, "aria-label": label}, text)
const kicker = (text, tone) => h("p", {class: "kicker " + (tone || "")}, text)
const quiet = (...text) => h("p", {class: "quiet"}, ...text)
const handlers = ["onclick", "oninput", "onkeydown", "onsubmit"]

// Make the old node like the new one, keeping what a person is typing in and looking at.
function become(old, now) {
    if (old.nodeType !== now.nodeType || old.nodeName !== now.nodeName || old.id !== now.id || old.dataset?.key !== now.dataset?.key) { old.replaceWith(now); return }
    if (old.nodeType === Node.TEXT_NODE) { if (old.data !== now.data) old.data = now.data; return }
    if (old.dataset?.kept !== undefined) return
    for (const {name} of [...old.attributes]) if (!now.hasAttribute(name)) old.removeAttribute(name)
    for (const {name, value} of now.attributes) if (old.getAttribute(name) !== value) old.setAttribute(name, value)
    for (const name of handlers) old[name] = now[name]
    const before = [...old.childNodes], after = [...now.childNodes]
    after.forEach((child, i) => i < before.length ? become(before[i], child) : old.append(child))
    before.slice(after.length).forEach(child => child.remove())
}

// ------------------------------------------------------------ talking to the program

const store = {get: name => { try { return localStorage.getItem(name) } catch { return null } },
               set: (name, value) => { try { value === null ? localStorage.removeItem(name) : localStorage.setItem(name, value) } catch {} }}
let key = store.get("samefold-key")
let state = null, live = false, stream = null

async function send(path, body) {
    const reply = await fetch(path, {method: body ? "POST" : "GET", credentials: "omit",
        headers: {...(key && {Authorization: "Bearer " + key}), ...(body && {"Content-Type": "application/json"})}, body: body && JSON.stringify(body)})
    if (reply.status === 401 && path !== "/log-in") { forget(); throw new Error("Log in again.") }
    return reply
}
async function ask(what, fields) {
    let reply
    try { reply = await (await send("/ask", {do: what, ...fields})).json() } catch (error) { say(key ? "Samefold did not answer." : error.message); return null }
    if (reply.error) { say(reply.error); return null }
    delete reply.id
    return reply
}
function forget() { key = null; store.set("samefold-key", null); stream?.abort(); state = null; told = null; document.title = "Samefold"; pictures.clear(); sheet.close(); draw() }

async function follow() {
    let wait = 500
    while (key) {
        try {
            stream = new AbortController()
            // An empty line comes every 15 seconds, so a long silence means it has gone.
            let quiet = setTimeout(() => stream.abort(), 40000)
            const reply = await fetch("/states", {headers: {Authorization: "Bearer " + key}, credentials: "omit", signal: stream.signal})
            if (reply.status === 401) { forget(); return }
            if (!reply.ok) throw new Error()
            const reader = reply.body.pipeThrough(new TextDecoderStream()).getReader()
            for (let text = "";;) {
                const {value, done} = await reader.read()
                if (done) break
                clearTimeout(quiet); quiet = setTimeout(() => stream.abort(), 40000)
                wait = 500
                text += value
                const lines = text.split("\n")
                text = lines.pop()
                const last = lines.filter(Boolean).pop()
                if (last) { live = true; take(JSON.parse(last).state) }
            }
            clearTimeout(quiet)
        } catch {}
        if (!key) return
        live = false
        draw()
        await new Promise(done => setTimeout(done, wait))
        wait = Math.min(wait * 2, 8000)
    }
}

function take(now) {
    const first = !state
    state = now
    if (view.page === "file") look()
    if (view.page === "rules") readRules()
    if ((view.page === "folder" || view.page === "rules") && !folder(view.id)) go("home")
    if (view.page === "device" && !device(view.id)) go("home")
    draw()
    sheet.refresh()
    tell()
    if (first && !state.folders.length && !state.devices.length) welcome()
}

// Pictures need the key too, so they are fetched and kept while the page is open.
const pictures = {
    held: new Map(),
    get(inFolder, name, hash) {
        const id = [inFolder, name, hash].join("\n")
        if (!this.held.has(id)) {
            this.held.set(id, null)
            content(inFolder, name).then(blob => { this.held.set(id, URL.createObjectURL(blob)); draw() }, () => {})
        }
        return this.held.get(id)
    },
    clear() { for (const url of this.held.values()) if (url) URL.revokeObjectURL(url); this.held.clear() }
}
async function content(inFolder, name) {
    const reply = await send("/content?" + new URLSearchParams({folder: inFolder, name}))
    if (!reply.ok) throw new Error((await reply.json()).error)
    return reply.blob()
}
async function download(inFolder, name) {
    try {
        const url = URL.createObjectURL(await content(inFolder, name))
        h("a", {href: url, download: brief(name)}).click()
        setTimeout(() => URL.revokeObjectURL(url), 60000)
    } catch (error) { say(error.message) }
}

// ------------------------------------------------------------ where we are

const view = {page: "home", id: "", file: "", filter: "all", search: "", detail: null, rules: null, tried: null, trying: ""}
const folder = id => state.folders.find(f => f.id === id)
const device = id => state.devices.find(d => d.id === id)

function go(page, id, file) { location.hash = "/" + [page, id, file].filter(Boolean).map(encodeURIComponent).join("/") }
function arrive() {
    let parts
    try { parts = location.hash.slice(2).split("/").map(decodeURIComponent) } catch { parts = [] }
    const [page, id, file] = parts, known = ["home", "needs", "removed", "list", "folder", "gone", "rules", "device", "file"].includes(page) ? page : "home"
    const from = view.page
    Object.assign(view, {id: id || "", file: file || "", detail: null, rules: null, tried: null, trying: ""})
    if (known === "needs" || known === "removed") { view.page = "home"; view.filter = known }
    else if (known === "gone") { view.page = "folder"; view.filter = "removed" }
    else { view.page = known; if (known !== "file") view.filter = "all" }
    if (known !== "file" && from !== view.page) view.search = ""
    if (!state) return
    if (view.page === "file") look()
    if (view.page === "rules") readRules()
    draw()
    document.querySelector(".page")?.scrollTo(0, 0)
    if (matchMedia("(max-width:860px)").matches) scrollTo(0, 0)
}
async function look() {
    const wanted = [view.id, view.file].join("\n"), reply = await ask("file", {folder: view.id, name: view.file})
    if (view.page !== "file" || wanted !== [view.id, view.file].join("\n")) return
    if (!reply) return go("home")
    view.detail = reply
    draw()
}
async function readRules() {
    const wanted = view.id, reply = await ask("rules", {folder: wanted})
    if (reply && view.page === "rules" && view.id === wanted) { view.rules = reply; draw() }
}
async function leaveOut(inFolder, add, remove) {
    const reply = await ask("leave-out", {folder: inFolder, add, remove})
    if (reply && view.page === "rules" && view.id === inFolder) { view.rules = reply; draw() }
    return reply
}

// ------------------------------------------------------------ words

const thisOne = () => ({laptop: "this laptop", server: "this server", phone: "this phone"})[state.device.kind] ?? "this computer"
const deviceName = id => id === state.device.id ? thisOne() : device(id)?.name ?? "another device"
const capital = text => text.charAt(0).toUpperCase() + text.slice(1)
const many = (count, one, more) => count === 1 ? "1 " + one : count.toLocaleString("en") + " " + more
const brief = name => name === ".samefoldignore" ? "List of files to leave out" : name.split("/").pop()
const isPicture = name => /\.(jpe?g|png|webp|gif)$/i.test(name)
const tilde = path => path.startsWith(state.home) ? "~/" + path.slice(state.home.length) : path
const lower = text => text.replace("Yesterday", "yesterday")
function size(bytes) {
    const units = ["bytes", "KB", "MB", "GB", "TB"]
    let unit = 0
    while (bytes >= 1000 && unit < 4) { bytes /= 1000; ++unit }
    return (unit && bytes < 10 ? bytes.toFixed(1) : Math.round(bytes)) + " " + units[unit]
}
function when(time, short) {
    if (!time) return ""
    const at = new Date(time * 1000), now = new Date(), clock = at.toLocaleTimeString("en-GB", {hour: "2-digit", minute: "2-digit"})
    const day = date => new Date(date.getFullYear(), date.getMonth(), date.getDate()), days = Math.round((day(now) - day(at)) / 86400000)
    return days === 0 ? clock : days === 1 ? "Yesterday" + (short ? "" : " " + clock) : days > 1 && days < 7 ? at.toLocaleDateString("en-GB", {weekday: "long"}) + (short ? "" : " " + clock)
        : at.toLocaleDateString("en-GB", {day: "numeric", month: "long", ...(at.getFullYear() !== now.getFullYear() && {year: "numeric"})})
}
const away = d => d.seen ? "Last here " + lower(when(d.seen)) : "Not connected yet"
const sharedText = (d, f) => !f.devices.includes(d.id) ? "Not shared" : !d.on ? (d.has.includes(f.id) ? "Will catch up when it comes back" : "Will be asked when it comes back")
    : !d.has.includes(f.id) ? (d.met ? "Waiting for " + d.name + " to accept it" : "Comparing") : d.waiting ? "Bringing in changes" : "Has the same files"

const kinds = {received: ["received", "Received from"], "changed-here": ["sent", "Changed on"], "deleted-here": ["removed", "Removed on"], deleted: ["removed", "Removed on"]}
function rows() {
    const both = state.conflicts.map(c => ({folder: c.folder, name: c.name, what: "conflict", text: c.copies > 1 ? c.copies + 1 + " versions" : "Two versions", time: 0}))
    const two = new Set(both.map(c => c.folder + "/" + c.name))
    const all = view.filter === "needs" ? both
        : view.filter === "removed" ? state.removed.map(r => ({folder: r.folder, name: r.name, what: "removed", text: "Removed on " + deviceName(r.by), time: r.time})).sort((a, b) => b.time - a.time)
        : both.concat(state.changes.filter(c => kinds[c.what] && !two.has(c.folder + "/" + c.name))
            .map(c => ({folder: c.folder, name: c.name, what: kinds[c.what][0], text: kinds[c.what][1] + " " + deviceName(c.by), time: c.time})))
    const wanted = view.search.toLowerCase(), inside = view.page === "folder" || view.page === "rules"
    return all.filter(r => (!inside || r.folder === view.id) && r.name.toLowerCase().includes(wanted))
}
const needed = () => state.conflicts.length + state.offers.length + state.folders.reduce((sum, f) => sum + f.held.length + (f.problem ? 1 : 0), 0)
const waiting = () => state.devices.reduce((sum, d) => sum + d.waiting, 0)

// ------------------------------------------------------------ drawing

function draw() {
    const app = document.getElementById("app"), now = h("div", {id: "app"}, !key ? gate() : !state ? h("div", {class: "gate"}, h("img", {src: "/icon.svg", alt: "Samefold"}), quiet("Connecting")) : desk())
    become(app, now)
    const search = document.getElementById("search")
    if (search && search.value !== view.search) search.value = view.search
}

function gate() {
    return h("form", {class: "gate", onsubmit: async event => {
        event.preventDefault()
        const field = event.target.querySelector("[type=password]"), told = event.target.querySelector("[role=alert]")
        let reply
        try { reply = await (await send("/log-in", {password: field.value})).json() } catch { reply = {error: "Samefold did not answer."} }
        if (reply.key) { key = reply.key; store.set("samefold-key", key); draw(); follow() }
        else { told.textContent = reply.error; field.select() }
    }}, h("img", {src: "/icon.svg", alt: ""}), h("h1", {}, "Log in to Samefold"), quiet("This is the password for this computer's Samefold page. It isn't an account."),
        h("input", {type: "text", name: "username", value: "samefold", autocomplete: "username", hidden: true}),
        h("input", {type: "password", "aria-label": "Password", autocomplete: "current-password", autofocus: true, required: true}),
        h("p", {role: "alert", class: "gold", "data-kept": ""}), h("button", {class: "button main"}, "Log in"),
        quiet("Forgotten it? Run ", h("span", {class: "mono"}, "samefold web password"), " in a terminal on that computer."))
}

function desk() {
    const on = state.devices.filter(d => d.on).length, moving = waiting(), listing = view.page === "list" || (view.page === "home" && view.filter !== "all") || (view.page === "folder" && view.filter === "removed")
    const place = (text, icon, current, onclick, end) => h("button", {type: "button", class: "place", "aria-current": String(current), onclick}, glyph(icon), h("span", {class: "grow cut"}, text), end)
    const count = text => h("span", {class: "mono count"}, text)
    const inside = view.page === "folder" || view.page === "rules", list = rows()
    return h("div", {class: "desk " + (listing ? "at-list" : "at-page")},
        h("nav", {class: "rail", "aria-label": "Folders and devices"},
            h("img", {class: "logo", src: "/logo.svg", alt: "Samefold"}),
            button("Add a folder", () => choosePlace(null), "main", "plus"),
            h("div", {class: "places"},
                place("Home", "home", view.page === "home" && view.filter === "all", () => go("home")),
                place("Needs you", "both", view.page === "home" && view.filter === "needs", () => go("needs"), needed() ? count(needed()) : null),
                place("Removed files", "restore", view.page === "home" && view.filter === "removed", () => go("removed")),
                h("h2", {}, "Folders"),
                state.folders.map(f => place(f.name, "folder", inside && view.id === f.id, () => go("folder", f.id), f.problem || f.held.length ? count("!") : null)),
                place("Add a folder", "plus", false, () => choosePlace(null)),
                h("h2", {}, "Devices"),
                state.devices.map(d => place(d.name, d.kind, view.page === "device" && view.id === d.id, () => go("device", d.id), h("span", {class: "dot" + (d.on ? " on" : ""), role: "img", "aria-label": d.on ? "connected" : "not connected"}))),
                place("Add a device", "plus", false, addDevice)),
            h("div", {class: "row self"}, glyph(state.device.kind), h("span", {class: "grow cut quiet"}, state.device.name),
                iconButton("gear", "Settings", settings), iconButton(dark() ? "today" : "moon", dark() ? "Use light colours" : "Use dark colours", () => { store.set("samefold-look", dark() ? "light" : "dark"); setLook(); draw() }),
                iconButton("leave", "Log out", async () => { try { await send("/log-out", {}) } catch {} forget() }))),
        h("section", {class: "panel", "aria-label": "Changes"},
            h("p", {class: "name-of cut"}, view.filter === "needs" ? "Needs you" : view.filter === "removed" ? "Removed files" : inside ? folder(view.id)?.name : "Changes"),
            h("label", {class: "search"}, glyph("search"), h("input", {type: "search", placeholder: "Find a file", "aria-label": "Find a file", id: "search", oninput: event => { view.search = event.target.value; draw() }})),
            list.length ? h("ul", {class: "changes"}, list.map(r => h("li", {}, h("button", {type: "button", class: "change", "aria-current": String(view.page === "file" && view.id === r.folder && view.file === r.name), onclick: () => go("file", r.folder, r.name)},
                    h("span", {class: "row"}, h("span", {class: "grow cut strong"}, r.name === ".samefoldignore" ? brief(r.name) : r.name), r.what === "conflict" ? h("span", {class: "gold"}, glyph("both")) : null),
                    h("span", {class: "quiet cut"}, r.text),
                    h("span", {class: "mono cut " + ({conflict: "gold", removed: "muted"}[r.what] ?? "good")}, [when(r.time), folder(r.folder)?.name].filter(Boolean).join("\u00a0\u00a0"))))))
                : h("p", {class: "empty"}, view.search ? "No file here has that name." : view.filter === "needs" ? "No file has two versions." : view.filter === "removed" ? "No files have been removed." : "Nothing has changed yet.")),
        h("main", {class: "body"},
            h("div", {class: "page", "data-key": [view.page, view.id, view.file].join("/")}, pages[view.page]?.() ?? pages.home()),
            h("div", {class: "foot"},
                h("div", {class: "crumb"}, [["Home", "home", view.page === "home" && view.filter === "all", () => go("home")], ["Changes", "refresh", view.page === "list", () => go("list")], ["Needs you", "both", view.filter === "needs", () => go("needs")]]
                    .map(([text, icon, current, onclick]) => h("button", {type: "button", "aria-current": String(current), onclick}, glyph(icon), text === "Needs you" && needed() ? text + " " + needed() : text))),
                h("span", {class: "dot long" + (live && !state.paused && on ? " on" : "")}),
                h("span", {class: "mono grow words"}, !live ? "Connecting" : state.paused ? "Paused. Changes wait on this device." : moving ? "Bringing in " + many(moving, "change", "changes")
                    : state.devices.length ? on + " of " + many(state.devices.length, "device", "devices") + " connected" : "No other devices yet"),
                h("button", {type: "button", class: "button", onclick: () => ask("pause", {on: !state.paused})}, glyph(state.paused ? "play" : "pause"), h("span", {class: "long"}, state.paused ? "Resume" : "Pause")))))
}
const iconButton = (icon, label, onclick) => h("button", {type: "button", class: "icon", title: label, "aria-label": label, onclick}, glyph(icon))

const attention = (icon, heading, text, ...buttons) => h("div", {class: "card ask"}, glyph(icon, "big"), h("div", {class: "grow"}, h("p", {class: "strong"}, heading), quiet(text)), h("div", {class: "row"}, buttons))
const toggle = (icon, label, detail, on, flip) => h("div", {class: "line" + (on ? "" : " off")}, glyph(icon), h("div", {class: "grow"}, h("p", {class: "strong"}, label), quiet(detail)),
    h("button", {type: "button", role: "switch", class: "switch", "aria-checked": String(on), "aria-label": label, onclick: flip}))
const fact = (label, value) => h("div", {}, quiet(label), value)
const give = (toDevice, inFolder, on) => ask("give", {device: toDevice, folder: inFolder, on})
const folderAttention = f => [
    f.problem ? attention("folder", f.name + " can't be used just now", f.problem + " Nothing has been removed.") : null,
    f.held.map(held => attention("trash", capital(deviceName(held.device)) + " deleted " + many(held.count, "file", "files") + " from " + f.name, "That is most of the folder, so nothing has been deleted here yet.",
        button("Bring them back", () => ask("answer-deletion", {folder: f.id, device: held.device, accept: false})), button("Delete here too", () => ask("answer-deletion", {folder: f.id, device: held.device, accept: true}), "warn")))]

const pages = {
    home() {
        const {folders, devices, conflicts, offers, paused} = state, absent = devices.filter(d => !d.on), on = devices.length - absent.length, moving = waiting()
        const title = paused ? "Nothing is moving for now." : !folders.length ? "No folders are shared yet." : !devices.length ? "Add a device to share with." : moving ? "Bringing in " + many(moving, "change.", "changes.")
            : !on ? "Waiting for your other devices." : devices.some(d => d.on && !d.met) ? "Comparing your files." : folders.some(f => f.problem || f.held.length) ? "Something needs you."
            : conflicts.length ? "Everything is the same, except " + (conflicts.length === 1 ? "one file." : many(conflicts.length, "file.", "files.")) : "Everything is the same."
        const text = paused ? "Changes wait here until you resume." : !folders.length ? "Choose one to share, or take one that another device offers." : !devices.length ? "Your files stay on this device until you do."
            : !on ? "You can keep working. Changes will cross when a device comes back." : absent.length ? absent.map(d => d.name).join(" and ") + " will catch up when " + (absent.length > 1 ? "they come back." : "it comes back.") : "All your devices are connected."
        return [kicker(paused ? "Paused" : "Your files", paused ? "gold" : ""), h("h1", {}, title), h("p", {class: "lead"}, text), h("div", {},
            offers.map(o => attention("folder", capital(deviceName(o.device)) + " would like to share " + o.name, o.have ? "You already have this folder from another device." : "Choose where to keep it on " + thisOne() + "." + (device(o.device)?.on ? "" : " The files will come when " + deviceName(o.device) + " is back."),
                button("No thanks", () => ask("decline", {folder: o.folder})), o.have ? button("Share it", () => ask("accept", {folder: o.folder, device: o.device, path: null}), "warn") : button("Choose a place", () => choosePlace(o), "warn"))),
            folders.map(folderAttention),
            conflicts.slice(0, 3).map(c => attention("both", brief(c.name) + " was changed on two devices", "Both versions are safe. Choose one when you're ready, or leave them.", button("Compare", () => go("file", c.folder, c.name), "warn"))),
            conflicts.length > 3 ? plain("And " + (conflicts.length - 3) + " more", () => go("needs")) : null),
            h("h2", {}, "Devices"), h("div", {class: "tiles"},
                devices.map(d => h("button", {type: "button", class: "card tile", onclick: () => go("device", d.id)}, h("span", {class: "top " + (d.on ? "good" : "muted")}, glyph(d.kind, "big"), h("span", {class: "dot" + (d.on ? " on" : "")})),
                    h("span", {class: "strong cut"}, d.name), h("span", {class: "quiet cut"}, d.on ? d.way : d.seen ? "Away since " + lower(when(d.seen, true)) : "Not connected yet"))),
                h("button", {type: "button", class: "card tile add", onclick: addDevice}, glyph("plus", "big"), "Add a device")),
            h("h2", {}, "Folders"), h("div", {}, folders.map(f => {
                const sharers = devices.filter(d => f.devices.includes(d.id))
                return h("button", {type: "button", class: "line", onclick: () => go("folder", f.id)}, glyph("folder"), h("span", {class: "grow"}, h("span", {class: "strong"}, f.name), quiet(f.looking ? "Looking through it" : many(f.files, "file", "files") + ", " + size(f.bytes))),
                    sharers.length ? sharers.map(d => h("span", {class: d.on ? "good" : "muted", title: d.name}, glyph(d.kind))) : quiet("Only here"), glyph("right"))
            }), h("button", {type: "button", class: "line coral", onclick: () => choosePlace(null)}, glyph("plus"), h("span", {class: "strong"}, "Add a folder")))]
    },
    list() { return pages.home() },
    folder() {
        const f = folder(view.id)
        if (!f) return pages.home()
        return [kicker("Folder"), h("h1", {}, f.name), h("p", {class: "mono lead"}, tilde(f.path)), h("div", {}, folderAttention(f)),
            h("div", {class: "row wrap", style: null}, view.filter === "removed" ? button("Changes", () => go("folder", f.id), "", "refresh") : button("Removed files", () => go("gone", f.id), "", "restore"),
                button("Stop sharing", () => confirm("Stop sharing " + f.name + "?", "Your files stay where they are, here and on your other devices. Changes will no longer cross.", "Stop sharing", () => ask("unshare", {folder: f.id})))),
            h("div", {class: "facts"}, fact("Files", many(f.files, "file", "files")), fact("Size", size(f.bytes)), fact("Kept after removal", "30 days")),
            h("h2", {}, "What crosses"), h("button", {type: "button", class: "line", onclick: () => go("rules", f.id)}, glyph("filter"), h("span", {class: "grow"}, h("span", {class: "strong"}, "Files to leave out"),
                quiet(f.left ? "Leaving out " + many(f.left, "item", "items") + " on " + thisOne() : "Nothing is being left out")), glyph("right")),
            h("h2", {}, "Shared with"), h("div", {}, state.devices.map(d => toggle(d.kind, d.name, sharedText(d, f), f.devices.includes(d.id), () => give(d.id, f.id, !f.devices.includes(d.id))))),
            state.devices.length ? h("p", {class: "lead quiet"}, "Turning a device off stops new changes from reaching it. It keeps the files it already has.") : button("Add a device", addDevice, "", "plus"),
            f.skipped.length ? [h("h2", {}, "Not shared"), h("div", {}, f.skipped.map(s => h("div", {class: "line"}, h("div", {class: "grow"}, h("p", {class: "strong"}, s.name), quiet(capital(s.why) + ".")))))] : null]
    },
    rules() {
        const r = view.rules, id = view.id
        if (!r) return [quiet("Looking through the folder")]
        const add = async () => { const line = view.trying.trim(); if (line && await leaveOut(id, [line], [])) { view.trying = ""; view.tried = null; const field = document.getElementById("rule"); if (field) field.value = ""; draw() } }
        const t = view.tried
        return [kicker(folder(id)?.name ?? ""), h("h1", {}, "Files to leave out"),
            h("p", {class: "lead"}, "Every device that shares this folder uses the same list. Leaving a file out never deletes it: each device keeps the copy it has, and changes to it no longer cross."),
            h("div", {}, r.groups.map(g => toggle("filter", g.name, g.why, g.on, () => leaveOut(id, g.on ? [] : g.lines, g.on ? g.lines : [])))),
            h("h2", {}, "Your own"), h("div", {}, r.lines.map(line => h("div", {class: "row"}, h("span", {class: "mono grow cut"}, line), plain("Remove", () => leaveOut(id, [], [line]), "Remove " + line)))),
            h("form", {class: "row", onsubmit: event => { event.preventDefault(); add() }}, h("input", {type: "text", id: "rule", "aria-label": "A name, an ending such as *.iso, or a folder such as cache/", placeholder: "A name, an ending such as *.iso, or a folder such as cache/", autocapitalize: "none", spellcheck: "false", oninput: event => tryRule(event.target.value)}),
                h("button", {class: "button", disabled: !view.trying.trim()}, "Leave out")),
            h("p", {class: "quiet " + (t && (t.error || t.count > 100) ? "gold" : ""), role: "status"}, !t ? "" : t.error ? t.error : t.keep ? "This will never be left out, whatever the other lines say." : !t.count ? "No shared file matches this yet."
                : "This would leave out " + many(t.count, "file", "files") + ", " + size(t.bytes) + ": " + t.names.join(", ") + (t.count > 3 ? " and more." : ".")),
            h("h2", {}, "Left out on " + thisOne()), r.count ? null : quiet("Nothing in this folder matches the list."),
            h("div", {}, r.left.map(l => h("div", {class: "row"}, h("span", {class: "grow cut"}, l.name), h("span", {class: "mono muted cut"}, l.line)))),
            r.count > r.left.length ? quiet("And " + (r.count - r.left.length).toLocaleString("en") + " more.") : null,
            h("p", {class: "lead quiet"}, "The list is the file .samefoldignore in the folder, so you can also edit it with any text editor.")]
    },
    device() {
        const d = device(view.id)
        if (!d) return pages.home()
        return [kicker(d.on ? "Connected" : "Away", d.on ? "good" : "gold"), h("h1", {}, d.name), h("p", {class: "lead"}, d.on ? "Connected now" : away(d)),
            h("div", {class: "card wire" + (d.on ? " on" : "")}, h("div", {class: "end"}, glyph(state.device.kind), quiet(capital(thisOne()))), h("hr"),
                h("div", {class: d.on ? "good" : "muted"}, h("p", {class: "strong"}, d.on ? d.way : "Not connected"), h("p", {class: "mono muted"}, !d.on ? "Changes will wait" : d.rate > 1000 ? size(d.rate) + "/s" : "Nothing to move")), h("hr"),
                h("div", {class: "end " + (d.on ? "good" : "muted")}, glyph(d.kind), quiet(d.name))),
            h("h2", {}, "Folders you share with it"), state.folders.length ? h("div", {}, state.folders.map(f => toggle("folder", f.name, sharedText(d, f), f.devices.includes(d.id), () => give(d.id, f.id, !f.devices.includes(d.id))))) : quiet("You aren't sharing any folders yet."),
            h("div", {class: "facts"}, fact(d.on ? "Address" : "Last address", d.host || d.address || d.last || "Not known"), fact("Encrypted", "Yes, always")),
            d.trouble ? h("p", {class: "lead quiet"}, "Last try: " + d.trouble) : null,
            h("div", {class: "row wrap lead"}, button("Rename", () => rename(d)), button("Change address", () => changeAddress(d)),
                button("Remove device", () => confirm("Remove " + d.name + "?", "It keeps the files it already has, but nothing new will reach it. To share with it again, you would compare the six digits again.", "Remove device", () => ask("forget", {device: d.id})), "warn"))]
    },
    file() {
        const d = view.detail
        if (!d) return [quiet("Looking")]
        return d.versions.length > 1 ? pages.choice(d) : pages.one(d)
    },
    one(d) {
        const gone = d.there ? null : state.removed.find(r => r.folder === d.folder && r.name === d.name), shown = d.there && isPicture(d.name) && d.size < 4e7 ? pictures.get(d.folder, d.name, d.hash) : null
        const restore = async kept => { if (await ask("restore", {folder: d.folder, name: d.name, file: kept.file, hash: d.hash})) { say(d.there ? "Done. The version it replaced is kept too." : "Restored. It will return on your other devices too."); look() } }
        return [kicker(d.there ? folder(d.folder)?.name ?? "" : "Removed", d.there ? "" : "muted"), h("h1", {}, brief(d.name)),
            h("p", {class: "lead"}, d.there ? size(d.size) + ", last changed on " + deviceName(d.by) + (d.time ? ", " + when(d.time) : "") : "Removed on " + deviceName(gone?.by ?? d.by) + (gone?.time ? ", " + when(gone.time) : "")),
            h("p", {class: "mono muted"}, tilde(d.path)),
            h("div", {class: "row wrap lead"}, d.there ? button("Download", () => download(d.folder, d.name), "main", isPicture(d.name) ? "image" : "text") : d.kept.length ? button("Restore", () => restore(d.kept[0]), "main", "restore") : null,
                d.there && d.leave.length && d.name !== ".samefoldignore" ? button("Leave out", () => chooseLeaving(d)) : null),
            shown ? h("img", {class: "picture", src: shown, alt: ""}) : null,
            h("h2", {}, "Earlier versions"), d.kept.length ? null : quiet(d.there ? "None are kept on " + thisOne() + ". When another device replaces this file, the old version is kept here for 30 days."
                : capital(thisOne()) + " has no copy, because the file was removed here. Your other devices keep one for 30 days, and you can restore it from there."),
            h("div", {}, d.kept.map(k => h("div", {class: "line"}, h("div", {class: "grow"}, h("p", {class: "strong"}, "Set aside " + lower(when(k.time))), quiet(size(k.size) + ", kept until " + new Date((k.time + 30 * 86400) * 1000).toLocaleDateString("en-GB", {day: "numeric", month: "long"}))), plain("Bring back", () => restore(k)))))]
    },
    choice(d) {
        const latest = Math.max(...d.versions.map(v => v.time)), alone = d.versions.filter(v => v.time === latest).length === 1
        const settle = async use => { if (await ask("settle", {folder: d.folder, name: d.name, hash: d.versions[0].name === d.name ? d.versions[0].hash : "", use})) { say(use ? "Done. The other version is kept for 30 days." : "Done. Both are ordinary files now."); look() } }
        return [kicker("Needs you", "gold"), h("h1", {}, "Which version do you want?"),
            h("p", {class: "lead"}, brief(d.name) + " was changed in more than one place while your devices were apart." + (d.versions[0].text ? " The differences are marked." : "")),
            h("div", {class: "versions"}, d.versions.map(v => {
                const shown = !v.text && isPicture(d.name) && v.size < 4e7 ? pictures.get(d.folder, v.name, v.hash) : null
                return h("div", {class: "card version"}, h("div", {class: "row"}, h("span", {class: "coral"}, glyph(v.by === state.device.id ? state.device.kind : device(v.by)?.kind ?? "desktop")), h("span", {class: "strong grow cut"}, capital(deviceName(v.by))),
                    alone && v.time === latest ? h("span", {class: "mono good"}, "Newer") : null), quiet(when(v.time) + ", " + size(v.size)), shown ? h("img", {class: "picture", src: shown, alt: ""}) : null,
                    h("div", {class: "text"}, v.lines.map(l => h("div", {class: l.changed ? "changed" : l.gap ? "muted" : ""}, l.gap ? "\u2026" : l.text))),
                    h("div", {class: "row"}, h("div", {class: "grow"}, button("Use this one", () => settle(v.hash), "main")), button("Download", () => download(d.folder, v.name))))
            })), h("div", {class: "row wrap lead"}, button(d.versions.length > 2 ? "Keep them all" : "Keep both files", () => settle(null), "", "both"), quiet("Whichever you choose, the other version is kept for 30 days."))]
    }
}

let trial
function tryRule(text) {
    view.trying = text; view.tried = null
    draw()
    clearTimeout(trial)
    trial = setTimeout(async () => {
        const line = text.trim(), id = view.id
        if (!line) return
        let reply
        try { reply = await (await send("/ask", {do: "try-rule", folder: id, line})).json() } catch { return }
        if (view.page === "rules" && view.id === id && view.trying.trim() === line) { view.tried = reply; draw() }
    }, 250)
}

// ------------------------------------------------------------ sheets

const sheet = {
    make: null, node: () => document.getElementById("sheet"),
    open(make, closed) {
        this.make = make; this.closed = closed
        const node = this.node()
        node.replaceChildren(...this.parts())
        if (!node.open) node.showModal()
        node.querySelector("input,.button.main")?.focus()
    },
    parts() { const [heading, ...content] = this.make(); return [h("div", {class: "row"}, h("h2", {}, heading), iconButton("close", "Close", () => this.close())), h("div", {class: "stack"}, content)] },
    refresh() { if (this.make && this.node().open) become(this.node(), h("dialog", {id: "sheet", open: true}, this.parts())) },
    close() { const node = this.node(); if (node.open) node.close(); this.ended() },
    ended() { const closed = this.closed; this.make = this.closed = null; closed?.() }
}
const field = (id, label, value, more) => h("input", {type: "text", id, "aria-label": label, placeholder: label, value, autocapitalize: "none", spellcheck: "false", ...more})
const valueOf = id => document.getElementById(id).value.trim()
const formed = (finish, ...parts) => h("form", {class: "stack", onsubmit: event => { event.preventDefault(); finish() }}, parts)

function confirm(heading, text, yes, act) {
    sheet.open(() => [heading, h("p", {class: "muted"}, text), h("div", {class: "two"}, button("Cancel", () => sheet.close()), button(yes, () => { sheet.close(); act() }, "main"))])
}
function rename(which) {
    const finish = async () => { if (await ask("rename", {name: valueOf("called"), device: which.id})) sheet.close() }
    sheet.open(() => ["Rename " + which.name, formed(finish, quiet("Only you see this name."), field("called", "Name", which.name, {maxlength: 40}), h("button", {class: "button main"}, "Rename"))])
}
function settings() {
    const finish = async () => { const name = valueOf("own"); if (!name || name === state.device.name || await ask("rename", {name, device: null})) sheet.close() }
    sheet.open(() => {
        const on = store.get("samefold-tell") === "yes" && canTell() && Notification.permission === "granted"
        return ["Settings for " + thisOne(), formed(finish, quiet("New devices will see this name."), field("own", "Name", state.device.name, {maxlength: 40}),
            h("div", {}, toggle("bell", "Tell me on " + thisOne(), "When a share request, a file with two versions or a large deletion is waiting.", state.tell, () => ask("tell-me", {on: !state.tell})),
                canTell() ? toggle("bell", "Tell me in this browser", Notification.permission === "denied" ? "This browser is set to refuse. Change that in its settings for this page." : "The same, for as long as this page is open.", on, async () => {
                    if (!on && await Notification.requestPermission() !== "granted") { sheet.refresh(); return }
                    store.set("samefold-tell", on ? null : "yes"); told = new Set(state.needs.map(need => need.key)); sheet.refresh()
                }) : quiet("Browsers only show notices for pages on the same computer, so there are none here.")),
            h("button", {class: "button main"}, "Done"))]
    })
}

// ------------------------------------------------------------ telling the person

const canTell = () => "Notification" in window && isSecureContext
let told = null, gathering
function tell() {
    const count = needed()
    document.title = (count ? "(" + count + ") " : "") + "Samefold"
    // What was waiting when the page opened is on the page already.
    if (!told) { told = new Set(state.needs.map(need => need.key)); return }
    clearTimeout(gathering)
    gathering = setTimeout(() => {
        const now = state?.needs ?? [], fresh = now.filter(need => !told.has(need.key))
        told = new Set(now.map(need => need.key))
        if (!fresh.length || document.hasFocus() || store.get("samefold-tell") !== "yes" || !canTell() || Notification.permission !== "granted") return
        const files = fresh.filter(need => need.kind === "versions"), one = files.length === 1 ? files[0] : null
        const notices = fresh.filter(need => need.kind !== "versions").map(need => [need.title, need.text, () => go("home")])
        if (files.length) notices.push(one ? [one.title, one.text, () => go("file", one.folder, one.name)] : [files.length + " files were changed on two devices", "Every version is safe. Open Samefold to choose.", () => go("needs")])
        for (const [title, body, open] of notices) {
            const notice = new Notification(title, {body, icon: "/icon.svg", tag: title})
            notice.onclick = () => { focus(); open(); notice.close() }
        }
    }, 3000)
}

function changeAddress(which) {
    const finish = async () => { if (await ask("set-address", {device: which.id, address: valueOf("at")})) sheet.close() }
    sheet.open(() => ["Where is " + which.name + "?", formed(finish, quiet("Leave this empty to use the last address that worked" + (which.last ? ", " + which.last : "") + "."), field("at", "Name or address, such as 192.168.1.20", which.address), h("button", {class: "button main"}, "Save"))])
}
function chooseLeaving(d) {
    const words = w => w.what === "file" ? "Only " + w.of : w.what === "ending" ? "Every file that ends in " + w.of : "Everything in " + w.of
    sheet.open(() => ["What should be left out?", quiet("On every device. Each one keeps the copies it has, but changes to them no longer cross."),
        d.leave.map(w => h("button", {type: "button", class: "pick", onclick: async () => { sheet.close(); if (await leaveOut(d.folder, [w.line], [])) { say("Left out on every device. Nothing was deleted."); go("rules", d.folder) } }},
            h("span", {class: "grow"}, h("span", {class: "strong"}, words(w)), h("p", {class: "mono muted cut"}, w.line))))])
}

// A browser cannot choose a folder on the computer that Samefold runs on, so show them here.
function choosePlace(offer) {
    let here = null
    const plainName = offer?.name.replace(/\//g, "_")
    const visit = async path => { const reply = await ask("places", {path}); if (reply) { here = reply; document.getElementById("place").value = offer ? tilde(reply.path) + plainName : tilde(reply.path).replace(/(.)\/$/, "$1"); sheet.refresh() } }
    const finish = async () => {
        const path = valueOf("place"), reply = offer ? await ask("accept", {folder: offer.folder, device: offer.device, path}) : await ask("share", {path})
        if (!reply) return
        sheet.close(); go("folder", reply.folder)
        if (!offer && state.devices.length) chooseDevices(reply.folder)
    }
    sheet.open(() => [offer ? "Where should " + offer.name + " go?" : "Add a folder", formed(finish,
        quiet(offer ? "Pick where to put it on " + thisOne() + ". A new folder is made if there isn't one. If it already holds files, both sets are brought together and nothing is replaced." : "Pick a folder on " + thisOne() + ", or type its path."),
        field("place", "Folder", offer ? "~/" + plainName : "~/"),
        here ? h("div", {class: "scroll"}, here.up ? h("button", {type: "button", class: "pick", onclick: () => visit(here.up)}, glyph("left"), "Up one folder") : null,
            here.folders.map(name => h("button", {type: "button", class: "pick", onclick: () => visit(here.path + name)}, glyph("folder"), h("span", {class: "grow cut"}, name), glyph("right"))), here.folders.length ? null : quiet("There are no folders in this one.")) : null,
        h("button", {class: "button main"}, offer ? "Keep it here" : "Share it"))])
    visit("~/")
}
function chooseDevices(id) {
    sheet.open(() => {
        const f = folder(id)
        return ["Who should have " + (f?.name ?? "it") + "?", quiet("Each device is asked where to keep it. One that is off now is asked when it comes back."),
            h("div", {}, f ? state.devices.map(d => toggle(d.kind, d.name, sharedText(d, f), f.devices.includes(d.id), () => give(d.id, id, !f.devices.includes(d.id)))) : null), button("Done", () => sheet.close(), "main")]
    })
}

function addDevice() {
    let nearby = [], picked = []
    const call = where => { if (where) ask("pair", {address: where}) }
    ask("pair", {address: null})
    ask("nearby").then(reply => {
        const known = address => state.devices.some(d => d.last.split(":")[0] === address || d.address.split(":")[0] === address)
        nearby = (reply?.devices || []).filter(d => !known(d.address) && !/^(android|ios)$/i.test(d.system))
        sheet.refresh()
    })
    sheet.open(() => {
        const p = state.pairing, phase = p?.phase ?? "waiting", name = p?.name || "the other device"
        if (phase === "compare" || phase === "agreeing") return ["Do these numbers match?", quiet("Look at " + name + ". It should show the same six digits. This is how you know it's really your device."),
            h("p", {class: "digits"}, p.code.slice(0, 3) + " " + p.code.slice(3)),
            phase === "compare" ? h("div", {class: "two"}, button("They match", () => ask("pair-answer", {match: true}), "main", "check"), button("They're different", () => { ask("pair-answer", {match: false}); sheet.close(); say("Not added. Something may be between the two devices, so try again on a network you trust.") })) : null,
            quiet(phase === "agreeing" ? "Waiting for the answer on " + name + "." : "The other device asks the same question. Both have to agree.")]
        if (phase === "done") return [state.folders.length ? "Which folders?" : capital(name) + " is added", quiet(state.folders.length ? capital(name) + " will only see the folders you choose. You can change this later." : "Share a folder next, or wait for one it offers."),
            h("div", {}, state.folders.map(f => toggle("folder", f.name, many(f.files, "file", "files") + ", " + size(f.bytes), picked.includes(f.id), () => { picked = picked.includes(f.id) ? picked.filter(id => id !== f.id) : picked.concat(f.id); sheet.refresh() }))),
            button("Done", () => { const id = p.id; picked.forEach(f => give(id, f, true)); sheet.close(); go("device", id) }, "main")]
        return ["Add a device", quiet("On the other device, open Samefold and choose \"Add a device\" too. Then pick it here, or pick this one there."),
            phase === "failed" ? h("p", {class: "gold"}, p.problem) : phase === "connecting" ? h("p", {class: "good"}, "Connecting") : null,
            nearby.length ? h("div", {class: "scroll"}, nearby.map(d => h("button", {type: "button", class: "pick", disabled: phase === "connecting", onclick: () => call(d.address)}, glyph("desktop"), h("span", {class: "grow"}, h("span", {class: "strong"}, d.name), quiet("On your Tailscale network")), glyph("right")))) : null,
            quiet(nearby.length ? "Somewhere else? Type its address." : "Type its address:"),
            h("form", {class: "row", onsubmit: event => { event.preventDefault(); call(valueOf("address")) }}, field("address", "Name or address, such as 192.168.1.20"), h("button", {class: "button", disabled: phase === "connecting"}, "Connect"))]
    }, () => ask("pair-stop"))
}

function welcome() {
    const begin = next => { const name = valueOf("named"); if (name) ask("rename", {name}); sheet.close(); next() }
    sheet.open(() => ["Welcome to Samefold", h("p", {class: "muted"}, "Keep folders the same on your own devices. There's no account to make."), quiet("What should your other devices call this one?"), field("named", "Name", state.device.name, {maxlength: 40}),
        h("div", {class: "two"}, button("Share a folder", () => begin(() => choosePlace(null)), "main", "folder"), button("Join a device", () => begin(addDevice), "", "link")),
        h("p", {class: "gold"}, "This is early software. Use it only with files you have another copy of.")])
}

// ------------------------------------------------------------ the rest

let saying
function say(text) {
    const node = document.getElementById("note")
    node.textContent = text
    // Shown again each time, so that it is above any dialog.
    node.hidePopover(); node.showPopover()
    clearTimeout(saying); saying = setTimeout(() => node.hidePopover(), 5200)
}
const dark = () => document.documentElement.dataset.look !== "light"
function setLook() { document.documentElement.dataset.look = store.get("samefold-look") || (matchMedia("(prefers-color-scheme: light)").matches ? "light" : "dark") }
matchMedia("(prefers-color-scheme: light)").addEventListener("change", () => { setLook(); if (state) draw() })
addEventListener("hashchange", arrive)
addEventListener("keydown", event => { if (event.key === "Escape" && !sheet.node().open && view.page !== "home") go("home") })
// This comes late, when another sheet may be open already. That one has not ended.
sheet.node().addEventListener("close", () => { if (!sheet.node().open) sheet.ended() })

setLook()
arrive()
draw()
if (key) follow()

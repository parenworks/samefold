// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls.Basic
import QtQuick.Layouts

ApplicationWindow {
    id: win
    width: 1360; height: 850
    minimumWidth: 420; minimumHeight: 420

    // Tiled beside another window there is no room for three columns. First the changes
    // and the page take turns, and then the left column shrinks to its icons.
    readonly property bool compact: width < 1000
    readonly property bool slim: width < 720
    property bool listing: false
    readonly property bool showList: !compact || (page !== "file" && (listing || filter !== "all"))
    visible: true
    title: needed ? "(" + needed + ") Samefold" : "Samefold"
    color: paper

    property int appearance: 0          // 0 follows the desktop, 1 is light, 2 is dark
    readonly property bool light: appearance === 0 ? theme.light : appearance === 1
    readonly property color paper: light ? "#fffbf9" : "#141017"
    readonly property color rail: light ? "#2a1d2e" : "#0f0b12"
    readonly property color panel: light ? "#f8f0ec" : "#1c1521"
    readonly property color raised: light ? "#ffffff" : "#261d2d"
    readonly property color ink: light ? "#221a24" : "#fff4ee"
    readonly property color muted: light ? "#6a5b6b" : "#b3a5b4"
    readonly property color edge: light ? "#e8d9d1" : "#382d40"
    readonly property color coral: light ? "#b5341f" : "#ff8f73"
    readonly property color good: light ? "#007667" : "#7ee0c4"
    readonly property color gold: light ? "#9a4a0c" : "#ffc383"
    readonly property color chosen: light ? "#ffe3d9" : "#3a2230"
    readonly property string face: manrope.name
    readonly property string display: grotesk.name
    readonly property string mono: plex.name
    palette.text: ink; palette.windowText: ink; palette.buttonText: ink
    font.family: face; font.pixelSize: 15; font.weight: Font.Medium

    FontLoader { id: manrope; source: "fonts/manrope.woff2" }
    FontLoader { id: grotesk; source: "fonts/space-grotesk.woff2" }
    FontLoader { id: plex; source: "fonts/ibm-plex-mono.woff2" }

    // ------------------------------------------------------------ what the service says

    // Each list is only replaced when it differs, so the parts of the window that
    // show it are left alone when something else changes.
    property var own: ({id: "", name: "", kind: "laptop", port: 0})
    property var folders: []
    property var devices: []
    property var offers: []
    property var conflicts: []
    property var removed: []
    property var changes: []
    property var pairing: null
    property bool paused: false
    property bool tell: true
    property bool ready: false
    property string home: ""
    readonly property var shownKeys: ({device: "own", folders: "folders", devices: "devices", offers: "offers", conflicts: "conflicts",
                                       removed: "removed", changes: "changes", pairing: "pairing", paused: "paused", tell: "tell", home: "home"})
    property var texts: ({})
    function take(): void {
        const state = samefold.state
        for (const key in shownKeys) {
            const value = state[key] ?? null, text = JSON.stringify(value)
            if (texts[key] === text) continue
            texts[key] = text
            win[shownKeys[key]] = value
        }
        if (!ready) {
            ready = true
            if (!folders.length && !devices.length) welcome.open()
            else if (asked) visit(asked[0], asked[1])
        }
        if (page === "file" || page === "rules") refreshFile.restart()
        if (wanted) seek.restart()
    }
    Connections { target: samefold; function onStateChanged() { win.take() } }

    function ask(what: string, fields: var, done: var): void {
        samefold.ask(what, fields || {}, reply => {
            if (reply.error) note.say(reply.error)
            else if (done) done(reply)
        })
    }

    // ------------------------------------------------------------ what is shown

    property string page: "home"        // home, folder, rules, device or file
    property string subject: ""         // the ID of the folder or device, or of the file's folder
    property string file: ""
    property string filter: "all"       // all, conflict or removed
    property var detail: null           // everything about the file that is shown
    property var rules: null            // what the folder leaves out
    readonly property var folder: folders.find(f => f.id === subject) ?? null
    readonly property var device: devices.find(d => d.id === subject) ?? null
    readonly property int connected: devices.filter(d => d.on).length
    readonly property int waiting: devices.reduce((sum, d) => sum + d.waiting, 0)
    readonly property int needed: conflicts.length + offers.length + folders.reduce((sum, f) => sum + f.held.length + (f.problem ? 1 : 0), 0)
    readonly property var silent: devices.filter(d => d.on && d.silent)
    readonly property bool settled: connected > 0 && !waiting && !silent.length && devices.every(d => !d.on || d.met)
    onFoldersChanged: if ((page === "folder" || page === "rules") && !folders.some(f => f.id === subject)) go("home", "")
    onDevicesChanged: if (page === "device" && !devices.some(d => d.id === subject)) go("home", "")

    readonly property string scope: page === "folder" || page === "rules" ? subject : ""   // the folder the list is about, or all
    // Files are looked for by the service, which knows them all. The lists sent with the state are only the newest.
    readonly property string wanted: search.text.trim()
    property var found: null
    readonly property bool finding: wanted !== "" && filter !== "conflict"
    readonly property bool known: found?.text === wanted && found.scope === scope
    onWantedChanged: seek.restart()
    onScopeChanged: if (wanted) seek.restart()
    Timer { id: seek; interval: 100
        onTriggered: { const text = win.wanted, scope = win.scope
            if (!text) { win.found = null; return }
            win.ask("find", {text: text, folder: scope || null}, reply => { delete reply.id; reply.text = text; reply.scope = scope
                if (text === win.wanted && scope === win.scope && JSON.stringify(reply) !== JSON.stringify(win.found)) win.found = reply }) } }

    readonly property var rows: {
        const words = {received: ["received", "Received from"], "changed-here": ["sent", "Changed on"], "deleted-here": ["removed", "Removed on"],
                       deleted: ["removed", "Removed on"]}
        const both = conflicts.map(c => ({folder: c.folder, name: c.name, what: "conflict", text: c.copies > 1 ? (c.copies + 1) + " versions" : "Two versions", time: 0}))
        const gone = r => ({folder: r.folder, name: r.name, what: "removed", text: "Removed on " + deviceName(r.by), time: r.time})
        const two = new Map(both.map(c => [c.folder + "/" + c.name, c]))
        if (finding) {
            if (!found) return []   // While typing, what was found last stays until the answer comes.
            return filter === "removed" ? found.removed.map(gone)
                : found.files.map(f => two.get(f.folder + "/" + f.name) ?? {folder: f.folder, name: f.name, what: "here", text: "Last changed on " + deviceName(f.by), time: f.time})
                    .concat(found.removed.map(gone))
        }
        const rest = changes.filter(c => words[c.what] && (c.count || !two.has(c.folder + "/" + c.name)))
            .map(c => ({folder: c.folder, name: c.name, what: words[c.what][0], text: words[c.what][1] + " " + deviceName(c.by), time: c.time, count: c.count ?? 0}))
        const all = filter === "conflict" ? both : filter === "removed" ? removed.map(gone).sort((a, b) => b.time - a.time) : both.concat(rest)
        return all.filter(r => (!scope || r.folder === scope) && r.name.toLowerCase().includes(wanted.toLowerCase()))
    }
    // How many the list leaves out.
    readonly property int more: finding ? (found ? found["removed-count"] - found.removed.length + (filter === "removed" ? 0 : found.count - found.files.length) : 0)
        : filter === "removed" ? folders.reduce((sum, f) => sum + (!scope || f.id === scope ? f.gone ?? 0 : 0), 0) - rows.length : 0
    function openRow(row: var): void {
        if (!row.count) { const kept = filter; openFile(row.folder, row.name); filter = kept }
        else if (row.name) { search.text = row.name + "/"; search.forceActiveFocus() }
        else go("folder", row.folder)
    }
    function rowName(row: var): string { return row.count ? many(row.count, "file", "files") + (row.name ? " in " + row.name : "") : row.name === ".samefoldignore" ? brief(row.name) : row.name }

    function go(where: string, what: string): void {
        page = where; subject = what; file = ""; detail = null; rules = null; listing = false
        filter = "all"
        scroll.ScrollBar.vertical.position = 0
    }
    function list(which: string): void { if (page !== "folder") go("home", ""); filter = which }
    function openFile(inFolder: string, name: string): void {
        page = "file"; subject = inFolder; file = name; detail = null; listing = false
        scroll.ScrollBar.vertical.position = 0
        look()
    }
    function look(): void {
        const wanted = [subject, file].join("/")
        samefold.ask("file", {folder: subject, name: file}, reply => {
            if (page !== "file" || wanted !== [subject, file].join("/")) return
            if (reply.error) { note.say(reply.error); go("home", ""); return }
            delete reply.id
            if (JSON.stringify(reply) !== JSON.stringify(detail)) detail = reply
        })
    }
    Timer { id: refreshFile; interval: 400; onTriggered: win.page === "file" ? win.look() : win.page === "rules" ? win.readRules() : undefined }
    function openRules(inFolder: string): void { go("rules", inFolder); readRules() }
    function takeRules(reply: var): void {
        if (page !== "rules") return
        delete reply.id
        if (JSON.stringify(reply) !== JSON.stringify(rules)) rules = reply
    }
    function readRules(): void {
        const wanted = subject
        ask("rules", {folder: wanted}, reply => { if (subject === wanted) takeRules(reply) })
    }
    function leaveOut(inFolder: string, add: var, remove: var, done: var): void {
        ask("leave-out", {folder: inFolder, add: add, remove: remove}, reply => { if (subject === inFolder) takeRules(reply); if (done) done() })
    }

    // ------------------------------------------------------------ words

    readonly property string thisOne: ({laptop: "this laptop", server: "this server", phone: "this phone"})[own.kind] ?? "this computer"
    function deviceName(id: string): string { return id === own.id ? thisOne : devices.find(d => d.id === id)?.name ?? "another device" }
    function folderName(id: string): string { return folders.find(f => f.id === id)?.name ?? "" }
    function capital(text: string): string { return text.charAt(0).toUpperCase() + text.slice(1) }
    function many(count: int, one: string, more: string): string { return count === 1 ? "1 " + one : count.toLocaleString(Qt.locale(), "f", 0) + " " + more }
    function size(bytes: real): string {
        const units = ["bytes", "KB", "MB", "GB", "TB"]
        let unit = 0
        while (bytes >= 1000 && unit < 4) { bytes /= 1000; ++unit }
        return (unit && bytes < 10 ? bytes.toFixed(1) : Math.round(bytes)) + " " + units[unit]
    }
    function when(time: real): string {
        if (!time) return ""
        const at = new Date(time * 1000), now = new Date(), clock = Qt.formatTime(at, "HH:mm")
        const days = Math.round((new Date(now.getFullYear(), now.getMonth(), now.getDate()) - new Date(at.getFullYear(), at.getMonth(), at.getDate())) / 86400000)
        return days === 0 ? clock : days === 1 ? "Yesterday " + clock : days > 1 && days < 7 ? Qt.formatDate(at, "dddd") + " " + clock
            : Qt.formatDate(at, at.getFullYear() === now.getFullYear() ? "d MMMM" : "d MMMM yyyy")
    }
    function tilde(path: string): string { return home && path.startsWith(home) ? "~/" + path.slice(home.length) : path }
    readonly property string silence: "It's connected, but nothing has come back for a while. It may be reading a large folder, or the network between you may be losing data."
    function way(device: var): string { return device.silent ? "Not answering" : device.way }
    function away(device: var): string { return device.seen ? "Last here " + when(device.seen).replace("Yesterday", "yesterday") : "Not connected yet" }
    function tone(what: string): color { return what === "conflict" ? gold : what === "removed" ? muted : good }
    function isPicture(name: string): bool { return /\.(jpe?g|png|webp|gif|bmp|svg)$/i.test(name) }
    function brief(name: string): string { return name === ".samefoldignore" ? "List of files to leave out" : name.split("/").pop() }

    // ------------------------------------------------------------ things to do

    function share(): void {
        samefold.chooseFolder("Choose a folder to share", path => {
            if (path === undefined) typing.start("", "")
            else if (path) ask("share", {path: path}, reply => added(reply.folder))
        })
    }
    // Asked for by a notice that was clicked, or by starting the app a second time.
    property var asked: null
    function visit(folder: string, name: string): void {
        if (!ready) { asked = [folder, name]; return }
        for (const sheet of [typing, giving, renaming, settings, addressing, asking, leavingOut, help, welcome]) sheet.close()
        if (folder && folders.some(f => f.id === folder)) openFile(folder, name); else go("home", "")
    }
    function added(folder: string): void { go("folder", folder); if (devices.length) giving.start(folder) }
    function openPath(path: string): void { if (!samefold.open(path)) note.say("Samefold doesn't open programs or links. Use \"Show in folder\".") }

    Shortcut { sequences: ["Ctrl+Q", "Ctrl+W"]; onActivated: win.close() }
    Shortcut { sequence: "Ctrl+F"; onActivated: { search.forceActiveFocus(); search.selectAll() } }
    Shortcut { sequence: "Ctrl+N"; enabled: win.ready; onActivated: win.share() }
    Shortcut { sequence: "Ctrl+D"; enabled: win.ready; onActivated: adding.start() }
    Shortcut { sequence: "Ctrl+P"; enabled: win.ready; onActivated: win.ask("pause", {on: !win.paused}) }
    Shortcut { sequence: "F1"; onActivated: help.open() }
    Shortcut { sequence: "Escape"; enabled: win.page !== "home" || win.filter !== "all" || !!search.text; onActivated: { search.clear(); win.go("home", "") } }

    // ------------------------------------------------------------ small parts

    component Kicker: Row {
        property string text
        property color tone: win.coral
        spacing: 9
        Rectangle { width: 18; height: 2; color: parent.tone; anchors.verticalCenter: parent.verticalCenter }
        Caption { text: parent.text; color: parent.tone; font.family: win.mono; font.pixelSize: 12; font.capitalization: Font.AllUppercase; font.letterSpacing: 1.2 }
    }
    component Title: Caption { font.family: win.display; font.pixelSize: 37; font.letterSpacing: -0.8; lineHeight: 1.05 }
    component Heading: Caption { font.family: win.display; font.pixelSize: 21; font.letterSpacing: -0.2 }
    component Quiet: Caption { color: win.muted; font.pixelSize: 14 }
    component Dot: Rectangle { property bool on; property color lit: win.good; width: 8; height: 8; radius: 4; color: on ? lit : "transparent"; border.color: on ? lit : "#8d7f8f"; border.width: 1.5 }
    component Card: Rectangle { color: win.raised; border.color: win.edge; radius: 10 }
    component Primary: ActionButton { fill: win.coral; ink: win.light ? "#ffffff" : "#1b141f"; weight: 700; implicitHeight: 40 }
    component Outline: ActionButton { ink: win.ink; edge: win.edge; implicitHeight: 40 }

    component RailItem: AbstractButton {
        id: item
        property string glyph
        property string count
        property bool current
        property int dot: -1
        property color countTone: "#a99cab"
        Layout.fillWidth: true
        implicitHeight: 42
        hoverEnabled: true
        Accessible.name: text + (count ? ", " + count : "")
        background: Rectangle { radius: 7; color: item.current ? "#4a2b38" : item.hovered ? "#2a1f30" : "transparent"
            border.color: item.visualFocus ? "#ff8f73" : "transparent" }
        ToolTip.visible: win.slim && hovered; ToolTip.text: text; ToolTip.delay: 300
        contentItem: RowLayout {
            spacing: 12
            Glyph { Layout.leftMargin: win.slim ? 0 : 4; Layout.fillWidth: win.slim; name: item.glyph; ink: item.current ? "#ffb8a3" : "#c9bdc9"; size: 19 }
            Caption { visible: !win.slim; Layout.fillWidth: true; text: item.text; color: item.current ? "#ffffff" : "#e6dbe4"; elide: Text.ElideRight; wrapMode: Text.NoWrap }
            Dot { visible: item.dot >= 0 && !win.slim; on: item.dot === 1; lit: "#7ee0c4"; Layout.rightMargin: 4 }
            Caption { visible: !!item.count && !win.slim; text: item.count; color: item.countTone; font.family: win.mono; font.pixelSize: 12; Layout.rightMargin: 4 }
        }
    }
    component RailHeading: Caption { visible: !win.slim; color: "#a99cab"; font.family: win.mono; font.pixelSize: 12; font.capitalization: Font.AllUppercase; font.letterSpacing: 1.3
        Layout.topMargin: 20; Layout.bottomMargin: 4; Layout.leftMargin: 10 }

    component Toggle: AbstractButton {
        id: toggle
        checkable: true
        implicitWidth: 42; implicitHeight: 24
        contentItem: Item {}
        background: Rectangle { radius: 12; color: toggle.checked ? win.coral : "transparent"; border.color: toggle.visualFocus ? win.ink : toggle.checked ? win.coral : win.muted
            Rectangle { y: 4; x: toggle.checked ? 22 : 4; width: 16; height: 16; radius: 8; color: toggle.checked ? win.paper : win.muted
                Behavior on x { NumberAnimation { duration: 110 } } } }
    }

    component Field: TextField {
        id: field
        Layout.fillWidth: true
        implicitWidth: 100      // Otherwise the words inside it decide how wide it is.
        implicitHeight: 42; leftPadding: 13
        color: win.ink; placeholderTextColor: win.muted
        selectionColor: win.coral; selectedTextColor: win.paper
        font.family: win.face; font.pixelSize: 15
        font.variableAxes: ({wght: 500})
        background: Rectangle { radius: 7; color: win.paper; border.color: field.activeFocus ? win.coral : win.edge }
    }

    // ------------------------------------------------------------ window

    RowLayout {
        anchors.fill: parent
        spacing: 0
        enabled: win.ready

        // Folders and devices
        Rectangle {
            Layout.fillHeight: true
            Layout.preferredWidth: win.slim ? 62 : 236
            color: win.rail
            gradient: Gradient { GradientStop { position: 0; color: win.light ? "#3a2433" : "#24151f" } GradientStop { position: 0.45; color: win.rail } }
            ColumnLayout {
                anchors { fill: parent; margins: win.slim ? 9 : 14 }
                spacing: 3
                Image { visible: win.slim; source: "samefold-desktop.svg"; sourceSize.height: 32; Layout.alignment: Qt.AlignHCenter; Layout.topMargin: 8; Layout.bottomMargin: 14 }
                Image { visible: !win.slim; source: "logo.svg"; sourceSize.height: 30; Layout.topMargin: 10; Layout.leftMargin: 6; Layout.bottomMargin: 16 }
                ScrollView {
                    id: places
                    clip: true
                    Layout.fillWidth: true; Layout.fillHeight: true
                    contentWidth: availableWidth
                    ColumnLayout {
                        width: places.availableWidth
                        spacing: 3
                        RailItem { text: "Home"; glyph: "home"; current: win.page === "home" && win.filter === "all" && !win.listing; onClicked: win.go("home", "") }
                        RailItem { visible: win.compact; text: "Changes"; glyph: "lists"; current: win.listing; onClicked: { win.go("home", ""); win.listing = true } }
                        RailItem { text: "Needs you"; glyph: "both"; count: win.needed || ""; countTone: "#ffc383"; current: win.page === "home" && win.filter === "conflict"
                            onClicked: { win.go("home", ""); win.filter = "conflict" } }
                        RailItem { text: "Removed files"; glyph: "restore"; current: win.page === "home" && win.filter === "removed"
                            onClicked: { win.go("home", ""); win.filter = "removed" } }
                        RailHeading { text: "Folders" }
                        Repeater { model: win.folders
                            RailItem { required property var modelData; text: modelData.name; glyph: "folder"; current: (win.page === "folder" || win.page === "rules") && win.subject === modelData.id
                                count: modelData.problem || modelData.held.length ? "!" : ""; countTone: "#ffc383"
                                onClicked: win.go("folder", modelData.id) } }
                        RailItem { text: "Add a folder"; glyph: "plus"; onClicked: win.share() }
                        RailHeading { text: "Devices" }
                        Repeater { model: win.devices
                            RailItem { required property var modelData; text: modelData.name; glyph: modelData.kind; dot: modelData.on && !modelData.silent ? 1 : 0
                                current: win.page === "device" && win.subject === modelData.id
                                Accessible.name: modelData.name + (modelData.silent ? ", not answering" : modelData.on ? ", connected" : ", not connected")
                                onClicked: win.go("device", modelData.id) } }
                        RailItem { text: "Add a device"; glyph: "plus"; onClicked: adding.start() }
                    }
                }
                Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: "#41333f" }
                RowLayout {
                    Layout.topMargin: 6
                    Glyph { visible: !win.slim; name: win.own.kind; ink: "#c9bdc9"; Layout.leftMargin: 8 }
                    Caption { visible: !win.slim; text: win.own.name; color: "#e6dbe4"; font.pixelSize: 14; Layout.fillWidth: true; Layout.leftMargin: 4; elide: Text.ElideRight; wrapMode: Text.NoWrap }
                    ActionButton { glyph: "gear"; ink: "#c9bdc9"; hint: "Settings"; onClicked: settings.start() }
                    ActionButton { glyph: win.light ? "moon" : "today"; ink: "#c9bdc9"; visible: !win.slim; hint: win.light ? "Use dark colours" : "Use light colours"; onClicked: win.appearance = win.light ? 2 : 1 }
                }
            }
        }

        // What changed
        Rectangle {
            visible: win.showList
            Layout.fillHeight: true
            Layout.fillWidth: win.compact
            Layout.preferredWidth: win.compact ? -1 : 316
            color: win.panel
            Rectangle { anchors.right: parent.right; width: 1; height: parent.height; color: win.edge }
            ColumnLayout {
                anchors { fill: parent; margins: 14; topMargin: 20 }
                spacing: 12
                Caption { text: win.filter === "conflict" ? "Needs you" : win.filter === "removed" ? "Removed files" : win.page === "folder" || win.page === "rules" ? win.folder?.name ?? "" : "Changes"
                    font.family: win.display; font.pixelSize: 25; Layout.leftMargin: 5; Layout.fillWidth: true; elide: Text.ElideRight; wrapMode: Text.NoWrap }
                Field {
                    id: search
                    leftPadding: 40
                    placeholderText: "Find a file"
                    Keys.onDownPressed: changed.forceActiveFocus()
                    Glyph { name: "search"; ink: win.muted; x: 12; anchors.verticalCenter: parent.verticalCenter }
                }
                ListView {
                    id: changed
                    Layout.fillWidth: true; Layout.fillHeight: true
                    clip: true
                    spacing: 5
                    model: win.rows
                    activeFocusOnTab: true
                    ScrollBar.vertical: ScrollBar {}
                    // A new list starts at the top. If only its content changed, stay where the reader was.
                    property real kept: 0
                    onContentYChanged: if (moving || flicking) kept = contentY
                    onModelChanged: { currentIndex = -1; Qt.callLater(() => contentY = Math.max(originY, Math.min(kept, contentHeight - height))) }
                    Connections { target: win; function onFilterChanged() { changed.kept = 0 } function onPageChanged() { if (win.page !== "file") changed.kept = 0 } }
                    Keys.onReturnPressed: (currentItem as AbstractButton)?.clicked()
                    footer: Quiet { width: ListView.view.width; visible: win.more > 0; height: visible ? 52 : 0; horizontalAlignment: Text.AlignHCenter; verticalAlignment: Text.AlignVCenter
                        text: "And " + win.many(win.more, "more.", "more.") + (win.finding ? " Type more of the name." : " Type a name to find one.") }
                    delegate: AbstractButton {
                        id: row
                        required property var modelData
                        required property int index
                        readonly property bool current: win.page === "file" && win.file === modelData.name && win.subject === modelData.folder
                        width: ListView.view.width
                        implicitHeight: 90
                        topPadding: 10; bottomPadding: 10
                        hoverEnabled: true
                        Accessible.name: win.rowName(modelData) + ", " + modelData.text
                        onClicked: win.openRow(modelData)
                        background: Rectangle {
                            radius: 7; color: row.current ? win.chosen : row.hovered ? Qt.alpha(win.ink, 0.05) : "transparent"
                            border.color: row.visualFocus || (row.ListView.isCurrentItem && changed.activeFocus) ? win.coral : "transparent"
                            Rectangle { visible: row.current; width: 3; height: parent.height - 24; anchors.verticalCenter: parent.verticalCenter; color: win.coral }
                        }
                        contentItem: ColumnLayout {
                            spacing: 3
                            RowLayout {
                                Layout.leftMargin: 8; Layout.rightMargin: 6
                                Caption { Layout.fillWidth: true; text: win.rowName(row.modelData); weight: 600; elide: Text.ElideMiddle; wrapMode: Text.NoWrap }
                                Glyph { visible: row.modelData.what === "conflict"; name: "both"; ink: win.gold; size: 17 }
                            }
                            Quiet { Layout.leftMargin: 8; Layout.fillWidth: true; text: row.modelData.text; elide: Text.ElideRight; wrapMode: Text.NoWrap }
                            Caption { Layout.leftMargin: 8; Layout.fillWidth: true; text: (row.modelData.time ? win.when(row.modelData.time) + "  " : "") + win.folderName(row.modelData.folder)
                                color: win.tone(row.modelData.what); font.family: win.mono; font.pixelSize: 12; elide: Text.ElideRight; wrapMode: Text.NoWrap }
                        }
                    }
                    Quiet { visible: win.ready && !changed.count; anchors { horizontalCenter: parent.horizontalCenter; top: parent.top; topMargin: 50 } width: 220; horizontalAlignment: Text.AlignHCenter
                        text: win.finding && !win.known ? "" : win.finding && win.found.looking.length ? "Not found so far. Still looking through " + win.found.looking.join(" and ") + "."
                            : win.wanted ? (win.filter === "removed" ? "No removed file has that name." : "No file here has that name.") : win.filter === "conflict" ? "No file has two versions." : win.filter === "removed" ? "No files have been removed." : "Nothing has changed yet." }
                }
            }
        }

        // What it means
        ColumnLayout {
            visible: !win.compact || !win.showList
            Layout.fillWidth: true; Layout.fillHeight: true
            spacing: 0
            ScrollView {
                id: scroll
                Layout.fillWidth: true; Layout.fillHeight: true
                clip: true
                contentWidth: availableWidth
                contentHeight: view.implicitHeight + 100
                Loader {
                    id: view
                    x: win.slim ? 22 : 52; y: win.slim ? 28 : 46
                    width: Math.min(scroll.availableWidth - 2 * x, 820)
                    active: win.ready
                    sourceComponent: win.page === "folder" && win.folder ? folderPage : win.page === "rules" ? (win.rules ? rulesPage : null) : win.page === "device" && win.device ? devicePage
                        : win.page === "file" ? (win.detail ? (win.detail.versions.length > 1 ? conflictPage : filePage) : null) : homePage
                }
            }
            Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge }
            Rectangle {
                Layout.fillWidth: true; implicitHeight: 42; color: win.paper
                RowLayout {
                    anchors { fill: parent; leftMargin: 20; rightMargin: 12 }
                    spacing: 9
                    Dot { Layout.preferredWidth: 8; on: win.ready && samefold.connected && !win.paused && win.connected > 0 }
                    Caption { Layout.fillWidth: true; color: win.muted; font.family: win.mono; font.pixelSize: 12; elide: Text.ElideRight; wrapMode: Text.NoWrap
                        text: !samefold.connected ? "Starting" : win.paused ? "Paused. Your changes wait on this device."
                            : win.waiting ? "Bringing in " + win.many(win.waiting, "change", "changes")
                            : win.devices.length ? win.connected + " of " + win.many(win.devices.length, "device", "devices") + " connected" : "No other devices yet" }
                    ActionButton { glyph: win.paused ? "play" : "pause"; text: win.paused ? "Resume" : "Pause"; ink: win.muted; font.pixelSize: 13; implicitHeight: 30
                        onClicked: win.ask("pause", {on: !win.paused}) }
                    ActionButton { glyph: "help"; ink: win.muted; hint: "Keyboard shortcuts"; implicitHeight: 30; onClicked: help.open() }
                }
            }
        }
    }

    Rectangle {
        anchors.fill: parent
        visible: !win.ready || !!samefold.problem
        color: win.paper
        ColumnLayout {
            anchors.centerIn: parent; width: 460; spacing: 14
            Image { source: "samefold-desktop.svg"; sourceSize.height: 54; Layout.alignment: Qt.AlignHCenter }
            Heading { Layout.fillWidth: true; horizontalAlignment: Text.AlignHCenter; text: samefold.problem || "Starting Samefold" }
            Quiet { visible: !!samefold.problem; Layout.fillWidth: true; horizontalAlignment: Text.AlignHCenter
                text: samefold.stopped ? "Your files are safe. Changes will not cross until it is started again." : "Your files are safe. Samefold keeps trying. To see what is wrong, run \"samefold service\" in a terminal." }
            Primary { visible: samefold.stopped; Layout.alignment: Qt.AlignHCenter; Layout.topMargin: 8; text: "Start Samefold"; glyph: "play"; onClicked: samefold.start() }
        }
    }

    // ------------------------------------------------------------ pages

    component Attention: Card {
        id: attention
        property string glyph: "both"
        property string heading
        property string text
        property string yes
        property string no
        signal accepted()
        signal refused()
        Layout.fillWidth: true
        Layout.topMargin: 12
        implicitHeight: strip.implicitHeight + 32
        border.color: Qt.alpha(win.gold, 0.55)
        color: Qt.tint(win.raised, Qt.alpha(win.gold, 0.08))
        GridLayout {
            id: strip
            anchors { fill: parent; margins: 16; leftMargin: 20 }
            columnSpacing: 16; rowSpacing: 12
            columns: attention.width < 480 ? 2 : 4
            Glyph { name: attention.glyph; ink: win.gold; size: 26 }
            ColumnLayout { spacing: 2
                Caption { Layout.fillWidth: true; text: attention.heading; weight: 600; font.pixelSize: 16 }
                Quiet { Layout.fillWidth: true; text: attention.text } }
            Item { visible: strip.columns === 2 && (!!attention.yes || !!attention.no); implicitWidth: 1; implicitHeight: 1 }
            RowLayout { spacing: 10; visible: !!attention.yes || !!attention.no
                Outline { visible: !!attention.no; text: attention.no; onClicked: attention.refused() }
                Outline { visible: !!attention.yes; text: attention.yes; edge: win.gold; ink: win.gold; onClicked: attention.accepted() } }
        }
    }

    component FolderAttention: ColumnLayout {
        id: about
        required property var modelData
        Layout.fillWidth: true
        spacing: 0
        Attention {
            visible: !!about.modelData.problem
            glyph: "folder"; heading: about.modelData.name + " can't be used just now"; text: about.modelData.problem + " Nothing has been removed."
        }
        Repeater {
            model: about.modelData.held
            Attention {
                required property var modelData
                glyph: "trash"
                heading: win.capital(win.deviceName(modelData.device)) + " deleted " + win.many(modelData.count, "file", "files") + " from " + about.modelData.name
                text: "That is most of the folder, so nothing has been deleted here yet."
                no: "Bring them back"; yes: "Delete here too"
                onRefused: win.ask("answer-deletion", {folder: about.modelData.id, device: modelData.device, accept: false})
                onAccepted: win.ask("answer-deletion", {folder: about.modelData.id, device: modelData.device, accept: true})
            }
        }
    }

    component Connection: AbstractButton {
        id: link
        required property var modelData
        Layout.fillWidth: true
        implicitHeight: 142
        padding: 16
        hoverEnabled: true
        Accessible.name: modelData.name
        onClicked: win.go("device", modelData.id)
        background: Card { border.color: link.hovered || link.visualFocus ? win.coral : win.edge }
        contentItem: ColumnLayout {
            spacing: 4
            RowLayout { Glyph { name: link.modelData.kind; ink: link.modelData.on ? win.good : win.muted; size: 25 } Item { Layout.fillWidth: true } Dot { on: link.modelData.on && !link.modelData.silent } }
            Item { Layout.fillHeight: true }
            Caption { Layout.fillWidth: true; text: link.modelData.name; weight: 600; font.pixelSize: 16; elide: Text.ElideRight; wrapMode: Text.NoWrap }
            Quiet { Layout.fillWidth: true; text: link.modelData.on ? win.way(link.modelData) : link.modelData.seen ? "Away since " + win.when(link.modelData.seen).replace("Yesterday", "yesterday").replace(/ \d\d:\d\d$/, "") : "Not connected yet"; elide: Text.ElideRight; wrapMode: Text.NoWrap }
        }
    }

    Component {
        id: homePage
        ColumnLayout {
            id: homely
            spacing: 0
            readonly property var absent: win.devices.filter(d => !d.on)
            Kicker { text: win.paused ? "Paused" : "Your files"; tone: win.paused ? win.gold : win.coral }
            Title { Layout.topMargin: 12; Layout.fillWidth: true
                text: win.paused ? "Nothing is moving for now."
                    : !win.folders.length ? "No folders are shared yet."
                    : !win.devices.length ? "Add a device to share with."
                    : win.waiting ? "Bringing in " + win.many(win.waiting, "change.", "changes.")
                    : !win.connected ? "Waiting for your other devices."
                    : win.silent.length ? win.silent.map(d => d.name).join(" and ") + (win.silent.length > 1 ? " aren't answering." : " isn't answering.")
                    : !win.settled ? "Comparing your files."
                    : win.folders.some(f => f.problem || f.held.length) ? "Something needs you."
                    : win.conflicts.length ? "Everything is the same, except " + win.many(win.conflicts.length, "file.", "files.").replace("1 file", "one file")
                    : "Everything is the same." }
            Quiet { Layout.topMargin: 10; Layout.fillWidth: true; font.pixelSize: 16
                text: win.paused ? "Changes wait here until you resume."
                    : !win.folders.length ? "Choose one to share, or take one that another device offers."
                    : !win.devices.length ? "Your files stay on this device until you do."
                    : !win.connected ? "You can keep working. Changes will cross when a device comes back."
                    : win.silent.length && !win.waiting ? win.silence
                    : homely.absent.length ? homely.absent.map(d => d.name).join(" and ") + " will catch up when " + (homely.absent.length > 1 ? "they come back." : "it comes back.")
                    : "All your devices are connected." }
            Item { implicitHeight: 16 }
            Repeater { model: win.offers
                Attention { required property var modelData
                    glyph: "folder"; heading: win.capital(win.deviceName(modelData.device)) + " would like to share " + modelData.name
                    text: modelData.have ? "You already have this folder from another device." : "Choose where to keep it on " + win.thisOne + "."
                        + (win.devices.some(d => d.id === modelData.device && !d.on) ? " The files will come when " + win.deviceName(modelData.device) + " is back." : "")
                    no: "No thanks"; yes: modelData.have ? "Share it" : "Choose a place"
                    onRefused: win.ask("decline", {folder: modelData.folder})
                    onAccepted: modelData.have ? win.ask("accept", {folder: modelData.folder, device: modelData.device, path: null}) : typing.start(modelData.name, modelData) } }
            Repeater { model: win.folders; FolderAttention {} }
            Repeater { model: win.conflicts.slice(0, 3)
                Attention { required property var modelData
                    heading: win.brief(modelData.name) + " was changed on two devices"; text: "Both versions are safe. Choose one when you're ready, or leave them."
                    yes: "Compare"; onAccepted: win.openFile(modelData.folder, modelData.name) } }
            ActionButton { visible: win.conflicts.length > 3; Layout.topMargin: 8; text: "And " + (win.conflicts.length - 3) + " more"; ink: win.gold; onClicked: win.filter = "conflict" }
            Heading { text: "Devices"; Layout.topMargin: 26; Layout.bottomMargin: 14 }
            GridLayout {
                columns: Math.min(4, Math.max(2, Math.floor(parent.width / 165))); columnSpacing: 12; rowSpacing: 12; uniformCellWidths: true
                Repeater { model: win.devices; Connection {} }
                AbstractButton {
                    id: another
                    Layout.fillWidth: true; Layout.maximumWidth: win.devices.length ? -1 : 220; implicitHeight: 142; hoverEnabled: true
                    Accessible.name: "Add a device"
                    onClicked: adding.start()
                    background: Rectangle { radius: 10; color: another.hovered ? Qt.alpha(win.coral, 0.08) : "transparent"; border.color: another.hovered || another.visualFocus ? win.coral : win.edge }
                    contentItem: Item { Column { anchors.centerIn: parent; spacing: 10
                        Glyph { name: "plus"; ink: win.coral; size: 24; anchors.horizontalCenter: parent.horizontalCenter }
                        Caption { text: "Add a device"; color: win.coral } } }
                }
            }
            Heading { text: "Folders"; Layout.topMargin: 36; Layout.bottomMargin: 6 }
            Repeater {
                model: win.folders
                AbstractButton {
                    id: line
                    required property var modelData
                    readonly property var sharers: win.devices.filter(d => modelData.devices.includes(d.id))
                    Layout.fillWidth: true; implicitHeight: 64; hoverEnabled: true
                    Accessible.name: modelData.name
                    onClicked: win.go("folder", modelData.id)
                    background: Rectangle { color: line.hovered || line.visualFocus ? Qt.alpha(win.ink, 0.04) : "transparent"; Rectangle { width: parent.width; height: 1; anchors.bottom: parent.bottom; color: win.edge } }
                    contentItem: RowLayout {
                        spacing: 14
                        Glyph { name: "folder"; ink: win.coral; size: 22; Layout.leftMargin: 4 }
                        ColumnLayout { spacing: 1; Caption { text: line.modelData.name; weight: 600 }
                            Quiet { text: line.modelData.looking ? "Looking through it" : win.many(line.modelData.files, "file", "files") + ", " + win.size(line.modelData.bytes) } }
                        Item { Layout.fillWidth: true }
                        Row { spacing: 9; Repeater { model: line.sharers; Glyph { required property var modelData; name: modelData.kind; ink: modelData.on ? win.good : win.muted } } }
                        Quiet { visible: !line.sharers.length; text: "Only here" }
                        Glyph { name: "right"; ink: win.muted; Layout.rightMargin: 4 }
                    }
                }
            }
            AddLine { text: "Add a folder"; onClicked: win.share() }
        }
    }

    component AddLine: AbstractButton {
        id: adder
        Layout.fillWidth: true; implicitHeight: 54; hoverEnabled: true
        Accessible.name: text
        background: Rectangle { color: adder.hovered || adder.visualFocus ? Qt.alpha(win.coral, 0.08) : "transparent" }
        contentItem: RowLayout { spacing: 14; Glyph { name: "plus"; ink: win.coral; size: 22; Layout.leftMargin: 4 } Caption { text: adder.text; color: win.coral; weight: 600; Layout.fillWidth: true } }
    }

    component Fact: ColumnLayout {
        property string label
        property string value
        spacing: 3
        Layout.fillWidth: true
        Quiet { text: parent.label }
        Caption { text: parent.value; font.pixelSize: 17; Layout.fillWidth: true }
    }
    component ShareRow: ColumnLayout {
        id: sharing
        property string glyph
        property string label
        property string detail
        property bool on
        signal flipped()
        Layout.fillWidth: true
        spacing: 0
        RowLayout {
            Layout.minimumHeight: 62; spacing: 14
            Glyph { name: sharing.glyph; ink: sharing.on ? win.coral : win.muted; size: 22; Layout.leftMargin: 4 }
            ColumnLayout { spacing: 1; Caption { Layout.fillWidth: true; text: sharing.label; weight: 600 } Quiet { Layout.fillWidth: true; text: sharing.detail } }
            Toggle { checkable: false; checked: sharing.on; Accessible.name: sharing.label; onClicked: sharing.flipped(); Layout.rightMargin: 4 }
        }
        Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge }
    }
    function sharedText(device: var, folder: var): string {
        return !folder.devices.includes(device.id) ? "Not shared"
            : !device.on ? (device.has.includes(folder.id) ? "Will catch up when it comes back" : "Will be asked when it comes back")
            : device.silent ? "Waiting for it to answer"
            : !device.has.includes(folder.id) ? (device.met ? "Waiting for " + device.name + " to accept it" : "Comparing") : device.waiting ? "Bringing in changes" : "Has the same files"
    }
    function give(device: string, folder: string, on: bool): void { ask("give", {device: device, folder: folder, on: on}) }

    Component {
        id: folderPage
        ColumnLayout {
            spacing: 0
            Kicker { text: "Folder" }
            Title { text: win.folder?.name ?? ""; Layout.topMargin: 12; Layout.fillWidth: true }
            Caption { text: win.tilde(win.folder?.path ?? ""); color: win.muted; font.family: win.mono; font.pixelSize: 14; Layout.topMargin: 8; Layout.fillWidth: true; wrapMode: Text.WrapAnywhere }
            FolderAttention { modelData: win.folder ?? {name: "", problem: "", held: []} }
            Flow { Layout.fillWidth: true; Layout.topMargin: 24; spacing: 10
                Primary { text: "Open folder"; glyph: "folder"; onClicked: win.openPath(win.folder.path) }
                Outline { text: win.filter === "removed" ? "Changes" : "Removed files"; glyph: win.filter === "removed" ? "refresh" : "restore"
                    onClicked: win.filter = win.filter === "removed" ? "all" : "removed" }
                Outline { text: "Stop sharing"; onClicked: asking.start("Stop sharing " + win.folder.name + "?",
                    "Your files stay where they are, here and on your other devices. Changes will no longer cross.", "Stop sharing", "unshare", {folder: win.folder.id}) } }
            GridLayout { Layout.topMargin: 32; columnSpacing: 20; rowSpacing: 14; columns: win.slim ? 2 : 3; uniformCellWidths: true
                Fact { label: "Files"; value: win.many(win.folder?.files ?? 0, "file", "files") } Fact { label: "Size"; value: win.size(win.folder?.bytes ?? 0) } Fact { label: "Kept after removal"; value: "30 days" } }
            AbstractButton {
                id: leaving
                Layout.fillWidth: true; Layout.topMargin: 30; implicitHeight: 66; hoverEnabled: true
                Accessible.name: "Files to leave out"
                onClicked: win.openRules(win.folder.id)
                background: Card { border.color: leaving.hovered || leaving.visualFocus ? win.coral : win.edge }
                contentItem: RowLayout {
                    spacing: 14
                    Glyph { name: "filter"; ink: win.coral; size: 22; Layout.leftMargin: 16 }
                    ColumnLayout { spacing: 1; Caption { text: "Files to leave out"; weight: 600 }
                        Quiet { text: win.folder?.left ? "Leaving out " + win.many(win.folder.left, "item", "items") + " on " + win.thisOne : "Nothing is being left out" } }
                    Item { Layout.fillWidth: true }
                    Glyph { name: "right"; ink: win.muted; Layout.rightMargin: 14 }
                }
            }
            Heading { text: "Shared with"; Layout.topMargin: 38; Layout.bottomMargin: 4 }
            Repeater { model: win.devices
                ShareRow { required property var modelData; glyph: modelData.kind; label: modelData.name; on: win.folder?.devices.includes(modelData.id) ?? false
                    detail: win.folder ? win.sharedText(modelData, win.folder) : ""
                    onFlipped: win.give(modelData.id, win.folder.id, !on) } }
            Quiet { visible: win.devices.length; Layout.topMargin: 16; Layout.fillWidth: true; text: "Turning a device off stops new changes from reaching it. It keeps the files it already has." }
            Outline { visible: !win.devices.length; Layout.topMargin: 10; text: "Add a device"; glyph: "plus"; onClicked: adding.start() }
            Heading { visible: skips.count; text: skips.total + (skips.total === 1 ? " item" : " items") + " can't be shared"; Layout.topMargin: 38; Layout.bottomMargin: 6 }
            Quiet { visible: skips.count; Layout.fillWidth: true; Layout.bottomMargin: 14; text: "Everything else is shared, apart from the files you leave out." }
            Repeater { id: skips; readonly property int total: model.reduce((sum, group) => sum + group.count, 0); model: win.folder?.skipped ?? []
                ColumnLayout { id: group; required property var modelData; Layout.fillWidth: true; Layout.bottomMargin: 14; spacing: 2
                    Caption { Layout.fillWidth: true; text: group.modelData.title; weight: 600 } Quiet { Layout.fillWidth: true; text: group.modelData.why }
                    Repeater { model: group.modelData.names
                        Caption { required property string modelData; Layout.fillWidth: true; text: modelData; color: win.muted; font.family: win.mono; font.pixelSize: 13; elide: Text.ElideMiddle; wrapMode: Text.NoWrap } }
                    Quiet { readonly property int more: group.modelData.count - group.modelData.names.length; visible: more > 0; text: "And " + more + " more" } } }
        }
    }

    Component {
        id: rulesPage
        ColumnLayout {
            id: ruling
            spacing: 0
            readonly property var rules: win.rules ?? {groups: [], lines: [], left: [], count: 0}
            property var tried: null
            function trial(): void {
                const line = more.text.trim(), folder = win.subject
                tried = null
                if (line) samefold.ask("try-rule", {folder: folder, line: line}, reply => { if (more.text.trim() === line) tried = reply })
            }
            function add(): void { if (more.text.trim()) win.leaveOut(win.subject, [more.text.trim()], [], () => { more.clear(); tried = null }) }
            Kicker { text: win.folder?.name ?? "" }
            Title { text: "Files to leave out"; Layout.topMargin: 12; Layout.fillWidth: true }
            Quiet { Layout.topMargin: 10; Layout.fillWidth: true; font.pixelSize: 16
                text: "Every device that shares this folder uses the same list. Leaving a file out never deletes it: each device keeps the copy it has, and changes to it no longer cross." }
            Item { implicitHeight: 16 }
            Repeater { model: ruling.rules.groups
                ShareRow { required property var modelData; glyph: "filter"; label: modelData.name; detail: modelData.why; on: modelData.on
                    onFlipped: win.leaveOut(win.subject, on ? [] : modelData.lines, on ? modelData.lines : [], null) } }
            Heading { text: "Your own"; Layout.topMargin: 34; Layout.bottomMargin: 10 }
            Repeater { model: ruling.rules.lines
                RowLayout { id: own; required property var modelData; Layout.fillWidth: true; Layout.preferredHeight: 42
                    Caption { Layout.fillWidth: true; text: own.modelData; font.family: win.mono; font.pixelSize: 14; elide: Text.ElideMiddle; wrapMode: Text.NoWrap }
                    ActionButton { text: "Remove"; hint: "Remove"; ink: win.coral; Accessible.name: "Remove " + own.modelData; onClicked: win.leaveOut(win.subject, [], [own.modelData], null) } } }
            RowLayout { spacing: 10; Layout.topMargin: 4
                Field { id: more; placeholderText: "A name, an ending such as *.iso, or a folder such as cache/"; font.family: text ? win.mono : win.face
                    onTextEdited: wait.restart(); onAccepted: ruling.add()
                    Timer { id: wait; interval: 250; onTriggered: ruling.trial() } }
                Outline { text: "Leave out"; enabled: !!more.text.trim(); onClicked: ruling.add() } }
            Quiet { Layout.fillWidth: true; Layout.topMargin: 10; visible: !!more.text.trim() && !!ruling.tried; color: ruling.tried?.error || ruling.tried?.count > 100 ? win.gold : win.muted
                text: !ruling.tried ? "" : ruling.tried.error ? ruling.tried.error : ruling.tried.keep ? "This will never be left out, whatever the other lines say."
                    : !ruling.tried.count ? "No shared file matches this yet."
                    : "This would leave out " + win.many(ruling.tried.count, "file", "files") + ", " + win.size(ruling.tried.bytes) + ": " + ruling.tried.names.join(", ") + (ruling.tried.count > 3 ? " and more." : ".") }
            Heading { text: "Left out on " + win.thisOne; Layout.topMargin: 36; Layout.bottomMargin: 8 }
            Quiet { visible: !ruling.rules.count; text: "Nothing in this folder matches the list." }
            Repeater { model: ruling.rules.left
                RowLayout { id: passed; required property var modelData; Layout.fillWidth: true; Layout.preferredHeight: 34; spacing: 16
                    Caption { Layout.fillWidth: true; text: passed.modelData.name; font.pixelSize: 14; elide: Text.ElideMiddle; wrapMode: Text.NoWrap }
                    Caption { text: passed.modelData.line; color: win.muted; font.family: win.mono; font.pixelSize: 12; Layout.maximumWidth: 240; elide: Text.ElideRight; wrapMode: Text.NoWrap } } }
            Quiet { visible: ruling.rules.count > ruling.rules.left.length; Layout.topMargin: 6; text: "And " + win.many(ruling.rules.count - ruling.rules.left.length, "more.", "more.") }
            Quiet { Layout.fillWidth: true; Layout.topMargin: 26; text: "The list is the file .samefoldignore in the folder, so you can also edit it with any text editor." }
        }
    }

    component Wire: Item {
        Layout.fillWidth: true; implicitHeight: 2; clip: true
        Rectangle { visible: win.device?.on ?? false; anchors.fill: parent; color: win.good }
        Row { visible: !(win.device?.on ?? false); spacing: 7; Repeater { model: 60; Rectangle { width: 7; height: 2; color: win.muted } } }
    }

    Component {
        id: devicePage
        ColumnLayout {
            id: other
            spacing: 0
            readonly property var device: win.device ?? {name: "", kind: "laptop", on: false, seen: 0, way: "", rate: 0, address: "", last: "", trouble: "", host: "", silent: false}
            Kicker { text: other.device.silent ? "Not answering" : other.device.on ? "Connected" : "Away"; tone: other.device.on && !other.device.silent ? win.good : win.gold }
            Title { text: other.device.name; Layout.topMargin: 12; Layout.fillWidth: true }
            Quiet { text: other.device.silent ? win.silence : other.device.on ? "Connected now" : win.away(other.device); font.pixelSize: 16; Layout.topMargin: 8; Layout.fillWidth: true }
            Card {
                Layout.fillWidth: true; Layout.topMargin: 28; implicitHeight: 132
                RowLayout {
                    anchors { fill: parent; margins: 24 }
                    spacing: 18
                    Column { spacing: 8; Glyph { name: win.own.kind; ink: win.ink; size: 36; anchors.horizontalCenter: parent.horizontalCenter } Quiet { text: win.capital(win.thisOne) } }
                    Wire {}
                    Column { spacing: 3; Layout.alignment: Qt.AlignVCenter
                        Caption { text: other.device.on ? other.device.way : "Not connected"; anchors.horizontalCenter: parent.horizontalCenter; weight: 600; color: other.device.silent ? win.gold : other.device.on ? win.good : win.muted }
                        Caption { text: !other.device.on ? "Changes will wait" : other.device.silent ? "Nothing arriving" : other.device.rate > 1000 ? win.size(other.device.rate) + "/s" : "Nothing to move"
                            anchors.horizontalCenter: parent.horizontalCenter; color: win.muted; font.family: win.mono; font.pixelSize: 12 } }
                    Wire {}
                    Column { spacing: 8; Glyph { name: other.device.kind; ink: other.device.on ? win.good : win.muted; size: 36; anchors.horizontalCenter: parent.horizontalCenter }
                        Quiet { width: Math.min(implicitWidth, 160); text: other.device.name; elide: Text.ElideRight; wrapMode: Text.NoWrap } }
                }
            }
            Heading { text: "Folders you share with it"; Layout.topMargin: 36; Layout.bottomMargin: 4 }
            Repeater { model: win.folders
                ShareRow { required property var modelData; glyph: "folder"; label: modelData.name; on: win.device ? modelData.devices.includes(win.device.id) : false
                    detail: win.device ? win.sharedText(win.device, modelData) : ""
                    onFlipped: win.give(win.device.id, modelData.id, !on) } }
            Quiet { visible: !win.folders.length; text: "You aren't sharing any folders yet." }
            Heading { text: "Connection"; Layout.topMargin: 36; Layout.bottomMargin: 12 }
            RowLayout { spacing: 20; uniformCellSizes: true
                Fact { label: other.device.on ? "Address" : "Last address"; value: other.device.host || other.device.address || other.device.last || "Not known" }
                Fact { label: "Encrypted"; value: "Yes, always" } }
            Quiet { visible: !!other.device.trouble; Layout.topMargin: 12; Layout.fillWidth: true; text: "Last try: " + other.device.trouble }
            Flow { Layout.fillWidth: true; Layout.topMargin: 26; spacing: 10
                Outline { text: "Rename"; onClicked: renaming.start(win.device) }
                Outline { text: "Change address"; onClicked: addressing.start(win.device) }
                Outline { text: "Remove device"; ink: win.gold; onClicked: asking.start("Remove " + win.device.name + "?",
                    "It keeps the files it already has, but nothing new will reach it. To share with it again, you would compare the six digits again.", "Remove device", "forget", {device: win.device.id}) } }
        }
    }

    Component {
        id: filePage
        ColumnLayout {
            id: filed
            spacing: 0
            readonly property var detail: win.detail ?? {name: "", there: false, by: "", time: 0, size: 0, kept: [], leave: [], path: "", hash: ""}
            readonly property var gone: detail.there ? null : win.removed.find(r => r.folder === win.subject && r.name === win.file) ?? null
            function restore(kept: var): void {
                win.ask("restore", {folder: win.subject, name: win.file, file: kept.file, hash: detail.hash},
                    () => { note.say(detail.there ? "Done. The version it replaced is kept too." : "Restored. It will return on your other devices too."); win.look() })
            }
            Kicker { text: filed.detail.there ? win.folderName(win.subject) : "Removed"; tone: filed.detail.there ? win.coral : win.muted }
            Title { text: win.brief(filed.detail.name); Layout.topMargin: 12; Layout.fillWidth: true; wrapMode: Text.Wrap }
            Quiet { Layout.topMargin: 8; Layout.fillWidth: true; font.pixelSize: 16
                text: filed.detail.there ? win.size(filed.detail.size) + ", last changed on " + win.deviceName(filed.detail.by) + (filed.detail.time ? ", " + win.when(filed.detail.time) : "")
                    : "Removed on " + win.deviceName(filed.gone?.by ?? filed.detail.by) + (filed.gone?.time ? ", " + win.when(filed.gone.time) : "") }
            Caption { visible: filed.detail.name.includes("/"); text: filed.detail.name; color: win.muted; font.family: win.mono; font.pixelSize: 13; Layout.topMargin: 8; Layout.fillWidth: true; wrapMode: Text.WrapAnywhere }
            Flow { Layout.fillWidth: true; Layout.topMargin: 24; spacing: 10; visible: filed.detail.there || filed.detail.kept.length
                Primary { text: filed.detail.there ? "Open file" : "Restore"; glyph: !filed.detail.there ? "restore" : win.isPicture(win.file) ? "image" : "text"
                    onClicked: filed.detail.there ? win.openPath(filed.detail.path) : filed.restore(filed.detail.kept[0]) }
                Outline { text: "Show in folder"; visible: filed.detail.there; onClicked: samefold.showInFolder(filed.detail.path) }
                Outline { text: "Leave out"; visible: filed.detail.there && filed.detail.leave.length && win.file !== ".samefoldignore"; onClicked: leavingOut.start(win.subject, filed.detail.leave) } }
            Image { visible: status === Image.Ready; Layout.topMargin: 28; asynchronous: true; fillMode: Image.PreserveAspectFit
                Layout.maximumWidth: Math.min(filed.width, 520); Layout.maximumHeight: 300; horizontalAlignment: Image.AlignLeft; sourceSize.width: 1040
                source: filed.detail.there && win.isPicture(win.file) && filed.detail.size < 40000000 ? samefold.url(filed.detail.path) : "" }
            Heading { text: "Earlier versions"; Layout.topMargin: 38; Layout.bottomMargin: 6 }
            Quiet { visible: !filed.detail.kept.length; Layout.fillWidth: true; Layout.topMargin: 6
                text: filed.detail.there ? "None are kept on " + win.thisOne + ". When another device replaces this file, the old version is kept here for 30 days."
                    : win.capital(win.thisOne) + " has no copy, because the file was removed here. Your other devices keep one for 30 days, and you can restore it from there." }
            Repeater {
                model: filed.detail.kept
                ColumnLayout { id: old; required property var modelData; required property int index; Layout.fillWidth: true; spacing: 0
                    RowLayout { Layout.preferredHeight: 60
                        ColumnLayout { spacing: 1; Caption { text: "Set aside " + win.when(old.modelData.time).replace("Yesterday", "yesterday"); weight: 600 }
                            Quiet { text: win.size(old.modelData.size) + ", kept until " + Qt.formatDate(new Date((old.modelData.time + 30 * 86400) * 1000), "d MMMM") } }
                        Item { Layout.fillWidth: true }
                        ActionButton { text: "Bring back"; ink: win.coral; onClicked: filed.restore(old.modelData) } }
                    Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge } }
            }
        }
    }

    component Version: Card {
        id: version
        required property var modelData
        property bool newest
        signal use()
        Layout.fillWidth: true; Layout.alignment: Qt.AlignTop
        implicitHeight: inside.implicitHeight + 40
        ColumnLayout {
            id: inside
            anchors { left: parent.left; right: parent.right; top: parent.top; margins: 20 }
            spacing: 6
            RowLayout { spacing: 10
                Glyph { name: version.modelData.by === win.own.id ? win.own.kind : win.devices.find(d => d.id === version.modelData.by)?.kind ?? "desktop"; ink: win.coral; size: 22 }
                Caption { text: win.capital(win.deviceName(version.modelData.by)); weight: 600; font.pixelSize: 17; Layout.fillWidth: true; elide: Text.ElideRight; wrapMode: Text.NoWrap }
                Caption { visible: version.newest; text: "Newer"; color: win.good; font.family: win.mono; font.pixelSize: 12 } }
            Quiet { text: win.when(version.modelData.time) + ", " + win.size(version.modelData.size); Layout.bottomMargin: 10 }
            Image { visible: !version.modelData.text && status === Image.Ready; Layout.fillWidth: true; Layout.preferredHeight: 200; asynchronous: true; fillMode: Image.PreserveAspectFit; sourceSize.width: 700
                source: !version.modelData.text && win.isPicture(win.file) && version.modelData.size < 40000000 ? samefold.url(version.modelData.path) : "" }
            Repeater { model: version.modelData.lines
                Rectangle { id: linebox; required property var modelData; Layout.fillWidth: true; implicitHeight: words.implicitHeight + 10; radius: 4; color: modelData.changed ? Qt.alpha(win.gold, 0.17) : "transparent"
                    Caption { id: words; x: 9; y: 5; width: parent.width - 18; text: linebox.modelData.gap ? "\u2026" : linebox.modelData.text || " "; font.pixelSize: 14; maximumLineCount: 3; elide: Text.ElideRight
                        color: linebox.modelData.gap ? win.muted : win.ink; weight: linebox.modelData.changed ? 650 : 500 } } }
            RowLayout { Layout.topMargin: 14; spacing: 8
                Primary { Layout.fillWidth: true; text: "Use this one"; onClicked: version.use() }
                Outline { text: "Open"; onClicked: win.openPath(version.modelData.path) } }
        }
    }

    Component {
        id: conflictPage
        ColumnLayout {
            id: choosing
            spacing: 0
            readonly property var versions: win.detail?.versions ?? []
            readonly property real latest: Math.max(...versions.map(v => v.time))
            function settle(use: var): void {
                win.ask("settle", {folder: win.subject, name: win.file, hash: versions[0].name === win.file ? versions[0].hash : "", use: use},
                    () => { note.say(use ? "Done. The other version is kept for 30 days." : "Done. Both are ordinary files now."); win.look() })
            }
            Kicker { text: "Needs you"; tone: win.gold }
            Title { text: "Which version do you want?"; Layout.topMargin: 12; Layout.fillWidth: true }
            Quiet { Layout.topMargin: 10; Layout.fillWidth: true; font.pixelSize: 16
                text: win.brief(win.file) + " was changed in more than one place while your devices were apart." + (choosing.versions[0]?.text ? " The differences are marked." : "") }
            GridLayout {
                Layout.topMargin: 28; columns: width < 520 ? 1 : 2; columnSpacing: 14; rowSpacing: 14; uniformCellWidths: true
                Repeater { model: choosing.versions
                    Version { newest: modelData.time === choosing.latest && choosing.versions.filter(v => v.time === choosing.latest).length === 1; onUse: choosing.settle(modelData.hash) } }
            }
            RowLayout { Layout.topMargin: 18; spacing: 10
                Outline { text: choosing.versions.length > 2 ? "Keep them all" : "Keep both files"; glyph: "both"; onClicked: choosing.settle(null) }
                Quiet { Layout.fillWidth: true; text: "Whichever you choose, the other version is kept for 30 days." } }
        }
    }

    // ------------------------------------------------------------ sheets

    component Sheet: Popup {
        id: sheet
        default property alias content: body.data
        property string heading
        parent: Overlay.overlay
        anchors.centerIn: parent
        width: Math.min(560, win.width - 24)
        modal: true; focus: true
        padding: 30
        Overlay.modal: Rectangle { color: "#b3080509" }
        background: Rectangle { radius: 14; color: win.panel; border.color: win.edge }
        contentItem: ColumnLayout {
            spacing: 14
            RowLayout { Heading { text: sheet.heading; font.pixelSize: 25; Layout.fillWidth: true } ActionButton { glyph: "close"; hint: "Close"; ink: win.muted; onClicked: sheet.close() } }
            ColumnLayout { id: body; spacing: 12 }
        }
    }

    Sheet {
        id: adding
        readonly property string phase: win.pairing?.phase ?? "waiting"
        readonly property string found: win.pairing?.name || "The other device"
        readonly property int step: phase === "compare" || phase === "agreeing" ? 1 : phase === "done" ? 2 : 0
        property var nearby: []
        property var picked: []
        heading: ["Add a device", "Do these numbers match?", win.folders.length ? "Which folders?" : found + " is added"][step]
        function start(): void {
            picked = []; address.clear(); open()
            win.ask("pair", {address: null})
            samefold.ask("nearby", {}, reply => nearby = (reply.devices || []).filter(d => !win.devices.some(k => k.last.split(":")[0] === d.address || k.address.split(":")[0] === d.address)
                && !/^(android|ios)$/i.test(d.system)))
        }
        function call(where: string): void { if (where) win.ask("pair", {address: where}) }
        onClosed: samefold.ask("pair-stop", {})

        ColumnLayout {
            visible: adding.step === 0; spacing: 10
            Quiet { Layout.fillWidth: true; text: "On the other device, open Samefold and choose \"Add a device\" too. Then pick it here, or pick this one there." }
            Quiet { visible: adding.phase === "failed"; Layout.fillWidth: true; color: win.gold; text: win.pairing?.problem ?? "" }
            Quiet { visible: adding.phase === "connecting"; color: win.good; text: "Connecting" }
            ScrollView {
                id: around
                visible: adding.nearby.length; Layout.fillWidth: true; Layout.preferredHeight: Math.min(236, contentHeight); Layout.topMargin: 6; contentWidth: availableWidth; clip: true
                ColumnLayout {
                    width: around.availableWidth; spacing: 8
                    Repeater {
                        model: adding.nearby
                        AbstractButton {
                            id: near
                            required property var modelData
                            Layout.fillWidth: true; implicitHeight: 62; hoverEnabled: true
                            Accessible.name: modelData.name
                            enabled: adding.phase !== "connecting"
                            onClicked: adding.call(modelData.address)
                            background: Rectangle { radius: 9; color: near.hovered ? win.chosen : win.raised; border.color: near.hovered || near.visualFocus ? win.coral : win.edge }
                            contentItem: RowLayout { spacing: 14; Glyph { name: "desktop"; ink: win.coral; size: 24; Layout.leftMargin: 12 }
                                ColumnLayout { spacing: 1; Caption { text: near.modelData.name; weight: 600 } Quiet { text: "On your Tailscale network" } } Item { Layout.fillWidth: true } Glyph { name: "right"; ink: win.muted; Layout.rightMargin: 12 } }
                        }
                    }
                }
            }
            Quiet { text: adding.nearby.length ? "Somewhere else? Type its address." : "Type its address:"; Layout.topMargin: 10 }
            RowLayout { spacing: 10
                Field { id: address; placeholderText: "Name or address, such as 192.168.1.20"; onAccepted: adding.call(text) }
                Outline { text: "Connect"; enabled: !!address.text && adding.phase !== "connecting"; onClicked: adding.call(address.text) } }
        }
        ColumnLayout {
            visible: adding.step === 1; spacing: 14
            Quiet { Layout.fillWidth: true; text: "Look at " + adding.found + ". It should show the same six digits. This is how you know it's really your device." }
            Rectangle { Layout.fillWidth: true; implicitHeight: 124; radius: 10; color: win.paper; border.color: win.edge
                Caption { anchors.centerIn: parent; text: (win.pairing?.code ?? "").replace(/^(...)/, "$1 "); font.family: win.display; font.pixelSize: 62; font.letterSpacing: 3; color: win.coral } }
            RowLayout { spacing: 10; visible: adding.phase === "compare"
                Primary { Layout.fillWidth: true; text: "They match"; glyph: "check"; onClicked: win.ask("pair-answer", {match: true}) }
                Outline { Layout.fillWidth: true; text: "They're different"; onClicked: { win.ask("pair-answer", {match: false}); adding.close()
                    note.say("Not added. Something may be between the two devices, so try again on a network you trust.") } } }
            Quiet { Layout.fillWidth: true; text: adding.phase === "agreeing" ? "Waiting for the answer on " + adding.found + "." : "The other device asks the same question. Both have to agree." }
        }
        ColumnLayout {
            visible: adding.step === 2; spacing: 0
            Quiet { Layout.fillWidth: true; Layout.bottomMargin: 8
                text: win.folders.length ? adding.found + " will only see the folders you choose. You can change this later." : "Share a folder next, or wait for one it offers." }
            Repeater { model: adding.step === 2 ? win.folders : []
                ShareRow { required property var modelData; glyph: "folder"; label: modelData.name; detail: win.many(modelData.files, "file", "files") + ", " + win.size(modelData.bytes)
                    on: adding.picked.includes(modelData.id)
                    onFlipped: adding.picked = on ? adding.picked.filter(f => f !== modelData.id) : adding.picked.concat([modelData.id]) } }
            Primary { Layout.fillWidth: true; Layout.topMargin: 20; text: "Done"
                onClicked: { const id = win.pairing.id; adding.picked.forEach(folder => win.give(id, folder, true)); adding.close(); win.go("device", id) } }
        }
    }

    Sheet {
        id: typing
        property var offer: null
        heading: offer ? "Where should " + offer.name + " go?" : "Add a folder"
        function start(name: string, from: var): void { offer = from || null; place.text = name ? "~/" + name.replace(/\//g, "_") : "~/"; open(); place.forceActiveFocus() }
        function finish(): void {
            if (offer) win.ask("accept", {folder: offer.folder, device: offer.device, path: place.text}, () => { const id = offer.folder; close(); win.go("folder", id) })
            else win.ask("share", {path: place.text}, reply => { close(); win.added(reply.folder) })
        }
        Quiet { Layout.fillWidth: true; text: typing.offer ? "A new folder is made if there isn't one. If it already holds files, both sets are brought together and nothing is replaced." : "Type the folder's full path." }
        RowLayout { spacing: 10
            Field { id: place; onAccepted: typing.finish() }
            Outline { visible: !!typing.offer; text: "Browse"; onClicked: samefold.chooseFolder("Choose a place for " + typing.offer.name, path => { if (path) place.text = win.tilde(path + "/").replace(/\/$/, "") }) } }
        Primary { Layout.fillWidth: true; Layout.topMargin: 8; text: typing.offer ? "Keep it here" : "Share it"; onClicked: typing.finish() }
    }

    Sheet {
        id: giving
        property string id
        readonly property var folder: win.folders.find(f => f.id === id) ?? null
        heading: "Who should have " + (folder?.name ?? "it") + "?"
        function start(folder: string): void { id = folder; open() }
        Quiet { Layout.fillWidth: true; text: "Each device is asked where to keep it. One that is off now is asked when it comes back." }
        ColumnLayout { spacing: 0
            Repeater { model: giving.opened || giving.visible ? win.devices : []
                ShareRow { required property var modelData; glyph: modelData.kind; label: modelData.name; on: giving.folder?.devices.includes(modelData.id) ?? false
                    detail: giving.folder ? win.sharedText(modelData, giving.folder) : ""
                    onFlipped: win.give(modelData.id, giving.id, !on) } } }
        Primary { Layout.fillWidth: true; Layout.topMargin: 10; text: "Done"; onClicked: giving.close() }
    }

    Sheet {
        id: renaming
        property var device: null
        heading: "Rename " + (device?.name ?? "")
        function start(which: var): void { device = which; called.text = which.name; open(); called.forceActiveFocus(); called.selectAll() }
        function finish(): void { win.ask("rename", {name: called.text, device: device.id}, () => close()) }
        Quiet { Layout.fillWidth: true; text: "Only you see this name." }
        Field { id: called; maximumLength: 40; onAccepted: renaming.finish() }
        Primary { Layout.fillWidth: true; Layout.topMargin: 8; text: "Rename"; enabled: !!called.text.trim(); onClicked: renaming.finish() }
    }

    Sheet {
        id: settings
        heading: "Settings for " + win.thisOne
        function start(): void { ownName.text = win.own.name; open() }
        function finish(): void { if (ownName.text.trim() && ownName.text.trim() !== win.own.name) win.ask("rename", {name: ownName.text, device: null}, () => close()); else close() }
        Quiet { text: "New devices will see this name." }
        Field { id: ownName; maximumLength: 40; onAccepted: settings.finish() }
        ShareRow { glyph: "bell"; label: "Tell me when something needs me"; detail: "A share request, a file with two versions, or a large deletion."; on: win.tell
            onFlipped: win.ask("tell-me", {on: !win.tell}) }
        Primary { Layout.fillWidth: true; Layout.topMargin: 8; text: "Done"; onClicked: settings.finish() }
    }

    Sheet {
        id: addressing
        property var device: null
        heading: "Where is " + (device?.name ?? "") + "?"
        function start(which: var): void { device = which; at.text = which.address; open(); at.forceActiveFocus() }
        function finish(): void { win.ask("set-address", {device: device.id, address: at.text}, () => close()) }
        Quiet { Layout.fillWidth: true; text: "Leave this empty to use the last address that worked" + (addressing.device?.last ? ", " + addressing.device.last : "") + "." }
        Field { id: at; placeholderText: "Name or address, such as 192.168.1.20"; onAccepted: addressing.finish() }
        Primary { Layout.fillWidth: true; Layout.topMargin: 8; text: "Save"; onClicked: addressing.finish() }
    }

    Sheet {
        id: asking
        property string text
        property string yes
        property string what
        property var fields
        function start(heading: string, text: string, yes: string, what: string, fields: var): void {
            asking.heading = heading; asking.text = text; asking.yes = yes; asking.what = what; asking.fields = fields; open()
        }
        Quiet { Layout.fillWidth: true; text: asking.text; font.pixelSize: 16 }
        RowLayout { Layout.topMargin: 8; spacing: 10; uniformCellSizes: true
            Outline { Layout.fillWidth: true; text: "Cancel"; onClicked: asking.close() }
            Primary { Layout.fillWidth: true; text: asking.yes; onClicked: { asking.close(); win.ask(asking.what, asking.fields) } } }
    }

    Sheet {
        id: welcome
        heading: "Welcome to Samefold"
        function begin(next: var): void { win.ask("rename", {name: named.text.trim() || win.own.name}); close(); next() }
        onAboutToShow: named.text = win.own.name
        Quiet { Layout.fillWidth: true; font.pixelSize: 16; text: "Keep folders the same on your own devices. There's no account to make and nothing to sign in to." }
        Quiet { text: "What should your other devices call this one?"; Layout.topMargin: 8 }
        Field { id: named; implicitHeight: 44; font.pixelSize: 16; maximumLength: 40 }
        RowLayout { Layout.topMargin: 12; spacing: 12; uniformCellSizes: true
            Repeater { model: [["folder", "Share a folder", "Start with files on this device"], ["link", "Join a device", "Get files from one you already use"]]
                AbstractButton { id: choice; required property var modelData; required property int index; Layout.fillWidth: true; implicitHeight: 150; hoverEnabled: true
                    Accessible.name: modelData[1]
                    onClicked: welcome.begin(index ? adding.start : win.share)
                    background: Rectangle { radius: 10; color: choice.hovered ? win.chosen : win.raised; border.color: choice.hovered || choice.visualFocus ? win.coral : win.edge }
                    contentItem: ColumnLayout { spacing: 5; Glyph { name: choice.modelData[0]; ink: win.coral; size: 28; Layout.margins: 12; Layout.bottomMargin: 6 }
                        Caption { text: choice.modelData[1]; weight: 600; font.pixelSize: 17; Layout.leftMargin: 12 } Quiet { Layout.fillWidth: true; Layout.leftMargin: 12; Layout.rightMargin: 10; text: choice.modelData[2] } Item { Layout.fillHeight: true } } } } }
        Quiet { Layout.fillWidth: true; Layout.topMargin: 4; color: win.gold; text: "This is early software. Use it only with files you have another copy of." }
    }

    Sheet {
        id: leavingOut
        property string folder
        property var ways: []
        heading: "What should be left out?"
        function start(inFolder: string, all: var): void { folder = inFolder; ways = all; open() }
        Quiet { Layout.fillWidth: true; text: "On every device. Each one keeps the copies it has, but changes to them no longer cross." }
        Repeater { model: leavingOut.ways
            AbstractButton { id: way; required property var modelData; Layout.fillWidth: true; implicitHeight: 62; hoverEnabled: true
                readonly property string words: modelData.what === "file" ? "Only " + modelData.of : modelData.what === "ending" ? "Every file that ends in " + modelData.of : "Everything in " + modelData.of
                Accessible.name: words
                onClicked: { const folder = leavingOut.folder; leavingOut.close(); win.leaveOut(folder, [modelData.line], [], () => { win.openRules(folder); note.say("Left out on every device. Nothing was deleted.") }) }
                background: Rectangle { radius: 9; color: way.hovered ? win.chosen : win.raised; border.color: way.hovered || way.visualFocus ? win.coral : win.edge }
                contentItem: ColumnLayout { spacing: 1
                    Caption { Layout.leftMargin: 14; Layout.rightMargin: 14; Layout.fillWidth: true; text: way.words; weight: 600; elide: Text.ElideMiddle; wrapMode: Text.NoWrap }
                    Caption { Layout.leftMargin: 14; Layout.rightMargin: 14; Layout.fillWidth: true; text: way.modelData.line; color: win.muted; font.family: win.mono; font.pixelSize: 12; elide: Text.ElideMiddle; wrapMode: Text.NoWrap } } } }
    }

    Sheet {
        id: help
        heading: "Keyboard shortcuts"
        Repeater { model: [["Add a folder", "Ctrl+N"], ["Add a device", "Ctrl+D"], ["Find a file", "Ctrl+F"], ["Pause or resume", "Ctrl+P"], ["Back to Home", "Esc"], ["Close the window", "Ctrl+W"]]
            RowLayout { id: key; required property var modelData; Caption { Layout.fillWidth: true; text: key.modelData[0] } Caption { text: key.modelData[1]; color: win.muted; font.family: win.mono; font.pixelSize: 14 } } }
        Quiet { Layout.fillWidth: true; Layout.topMargin: 8; text: "Samefold keeps working in the background after you close this window." }
    }

    Popup {
        id: note
        objectName: "note"
        readonly property alias text: saying.text
        function say(text: string): void { saying.text = text; open(); fade.restart() }
        parent: Overlay.overlay
        x: (parent.width - width) / 2; y: parent.height - height - 60
        padding: 15; leftPadding: 20; rightPadding: 20
        width: Math.min(implicitWidth, 640)
        closePolicy: Popup.NoAutoClose
        background: Rectangle { radius: 9; color: win.light ? "#2a1d2e" : "#fff4ee" }
        contentItem: Caption { id: saying; color: win.light ? "#fff4ee" : "#1b141f"; weight: 600 }
        Timer { id: fade; interval: 5200; onTriggered: note.close() }
    }
}

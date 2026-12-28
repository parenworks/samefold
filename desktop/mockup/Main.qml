// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
pragma ComponentBehavior: Bound
import QtQuick
import QtQuick.Controls.Basic
import QtQuick.Layouts

// A clickable design with invented folders and devices. It is not connected to
// the Samefold program and cannot touch any files.
ApplicationWindow {
    id: win
    width: 1360; height: 850
    minimumWidth: 1040; minimumHeight: 720
    visible: true
    title: "Samefold (design only)"
    color: paper

    property bool light: false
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

    // ------------------------------------------------------------ invented data

    property var devices: [
        {name: "Studio", kind: "desktop", on: true, way: "Home network", detail: "192.168.1.24", speed: "41 MB/s", seen: "Connected now", folders: ["Notes", "Pictures", "Projects"]},
        {name: "Shelf server", kind: "server", on: true, way: "Tailscale", detail: "shelf.example.ts.net", speed: "9 MB/s", seen: "Connected now", folders: ["Pictures"]},
        {name: "Phone", kind: "phone", on: false, way: "Not connected", detail: "192.168.1.52", speed: "", seen: "Last here on Friday at 18:20", folders: ["Notes"]}
    ]
    property var folders: [
        {name: "Notes", path: "~/Notes", files: "1,284 files", size: "38 MB", waiting: 0},
        {name: "Pictures", path: "~/Pictures", files: "6,902 files", size: "41 GB", waiting: 0},
        {name: "Projects", path: "~/Work/Projects", files: "3,310 files", size: "2.1 GB", waiting: 0}
    ]
    property var changes: [
        {id: 1, file: "Garden plan.org", folder: "Notes", what: "conflict", who: "Laptop and Studio", when: "10:42"},
        {id: 2, file: "Harbour at dawn.jpg", folder: "Pictures", what: "received", who: "from Studio", when: "10:31"},
        {id: 3, file: "Reading list.org", folder: "Notes", what: "sent", who: "from this laptop", when: "09:58"},
        {id: 4, file: "Old estimate.txt", folder: "Projects", what: "removed", who: "on Studio", when: "09:12"},
        {id: 5, file: "Survey/Site map.png", folder: "Projects", what: "received", who: "from Studio", when: "Yesterday"},
        {id: 6, file: "Recipes/Flatbread.org", folder: "Notes", what: "received", who: "from Phone", when: "Friday"},
        {id: 7, file: "Blurred harbour.jpg", folder: "Pictures", what: "removed", who: "on this laptop", when: "Friday"}
    ]
    readonly property var words: ({conflict: "Two versions", received: "Received", sent: "Changed here", removed: "Removed", settled: "Settled", restored: "Restored"})

    property string page: "home"       // home, folder, device, change
    property string subject: ""
    property string filter: "all"      // all, conflict, removed
    property bool paused: false
    readonly property int needed: changes.filter(c => c.what === "conflict").length
    readonly property int connected: devices.filter(d => d.on).length
    readonly property var folder: folders.find(f => f.name === subject) ?? folders[0]
    readonly property var device: devices.find(d => d.name === subject) ?? devices[0]
    readonly property var change: changes.find(c => String(c.id) === subject) ?? changes[0]
    readonly property var shown: changes.filter(c =>
        (filter === "all" || c.what === filter) && (page !== "folder" || c.folder === subject)
        && c.file.toLowerCase().includes(search.text.toLowerCase()))

    function go(where: string, what: string): void { page = where; subject = what; if (where !== "change") filter = "all" }
    function mark(id: int, what: string, who: string): void {
        changes = changes.map(c => c.id === id ? Object.assign({}, c, {what: what, who: who, when: "Just now"}) : c)
    }
    function toggleShare(device: string, folder: string): void {
        devices = devices.map(d => d.name !== device ? d : Object.assign({}, d,
            {folders: d.folders.includes(folder) ? d.folders.filter(f => f !== folder) : d.folders.concat([folder])}))
    }
    function tone(what: string): color { return what === "conflict" ? gold : what === "removed" ? muted : good }
    function kindOf(file: string): string { return /\.(jpg|png)$/.test(file) ? "image" : "text" }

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
        contentItem: RowLayout {
            spacing: 12
            Glyph { Layout.leftMargin: 4; name: item.glyph; ink: item.current ? "#ffb8a3" : "#c9bdc9"; size: 19 }
            Caption { Layout.fillWidth: true; text: item.text; color: item.current ? "#ffffff" : "#e6dbe4"; elide: Text.ElideRight; wrapMode: Text.NoWrap }
            Dot { visible: item.dot >= 0; on: item.dot === 1; lit: "#7ee0c4"; Layout.rightMargin: 4 }
            Caption { visible: !!item.count; text: item.count; color: item.countTone; font.family: win.mono; font.pixelSize: 12; Layout.rightMargin: 4 }
        }
    }
    component RailHeading: Caption { color: "#a99cab"; font.family: win.mono; font.pixelSize: 12; font.capitalization: Font.AllUppercase; font.letterSpacing: 1.3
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

    // ------------------------------------------------------------ window

    RowLayout {
        anchors.fill: parent
        spacing: 0

        // Folders and devices
        Rectangle {
            Layout.fillHeight: true
            Layout.preferredWidth: 236
            color: win.rail
            gradient: Gradient { GradientStop { position: 0; color: win.light ? "#3a2433" : "#24151f" } GradientStop { position: 0.45; color: win.rail } }
            ColumnLayout {
                anchors { fill: parent; margins: 14 }
                spacing: 3
                Image { source: "../../brand/samefold-dark.svg"; sourceSize.height: 30; Layout.topMargin: 10; Layout.leftMargin: 6; Layout.bottomMargin: 16 }
                Primary { Layout.fillWidth: true; text: "Share a folder"; glyph: "plus"; fill: "#ff8f73"; ink: "#1b141f"; onClicked: note.say("This would open your file manager to choose a folder.") }
                Item { implicitHeight: 12 }
                RailItem { text: "Home"; glyph: "home"; current: win.page === "home" && win.filter === "all"; onClicked: win.go("home", "") }
                RailItem { text: "Needs you"; glyph: "both"; count: win.needed || ""; countTone: "#ffc383"; current: win.page === "home" && win.filter === "conflict"
                    onClicked: { win.go("home", ""); win.filter = "conflict" } }
                RailItem { text: "Removed files"; glyph: "restore"; count: win.changes.filter(c => c.what === "removed").length || ""; current: win.page === "home" && win.filter === "removed"
                    onClicked: { win.go("home", ""); win.filter = "removed" } }
                RailHeading { text: "Folders" }
                Repeater { model: win.folders
                    RailItem { required property var modelData; text: modelData.name; glyph: "folder"; current: win.page === "folder" && win.subject === modelData.name
                        onClicked: win.go("folder", modelData.name) } }
                RailHeading { text: "Devices" }
                Repeater { model: win.devices
                    RailItem { required property var modelData; text: modelData.name; glyph: modelData.kind; dot: modelData.on ? 1 : 0; current: win.page === "device" && win.subject === modelData.name
                        Accessible.name: modelData.name + ", " + modelData.seen
                        onClicked: win.go("device", modelData.name) } }
                RailItem { text: "Add a device"; glyph: "plus"; onClicked: adding.start() }
                Item { Layout.fillHeight: true }
                Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: "#41333f" }
                RowLayout {
                    Layout.topMargin: 6
                    Glyph { name: "laptop"; ink: "#c9bdc9"; Layout.leftMargin: 8 }
                    Caption { text: "Laptop"; color: "#e6dbe4"; font.pixelSize: 14; Layout.fillWidth: true; Layout.leftMargin: 4 }
                    ActionButton { glyph: win.light ? "moon" : "today"; ink: "#c9bdc9"; hint: win.light ? "Use dark colours" : "Use light colours"; onClicked: win.light = !win.light }
                    ActionButton { glyph: "help"; ink: "#c9bdc9"; hint: "Show the first start"; onClicked: welcome.open() }
                }
            }
        }

        // What changed
        Rectangle {
            Layout.fillHeight: true
            Layout.preferredWidth: 316
            color: win.panel
            Rectangle { anchors.right: parent.right; width: 1; height: parent.height; color: win.edge }
            ColumnLayout {
                anchors { fill: parent; margins: 14; topMargin: 20 }
                spacing: 12
                Caption { text: win.filter === "conflict" ? "Needs you" : win.filter === "removed" ? "Removed files" : win.page === "folder" ? win.subject : "Changes"
                    font.family: win.display; font.pixelSize: 25; Layout.leftMargin: 5 }
                TextField {
                    id: search
                    Layout.fillWidth: true
                    implicitHeight: 42
                    leftPadding: 40
                    placeholderText: "Find a file"
                    placeholderTextColor: win.muted
                    color: win.ink
                    font.family: win.face; font.pixelSize: 15
                    background: Rectangle { radius: 7; color: win.paper; border.color: search.activeFocus ? win.coral : win.edge }
                    Glyph { name: "search"; ink: win.muted; x: 12; anchors.verticalCenter: parent.verticalCenter }
                }
                ListView {
                    id: list
                    Layout.fillWidth: true; Layout.fillHeight: true
                    clip: true
                    spacing: 5
                    model: win.shown
                    delegate: AbstractButton {
                        id: row
                        required property var modelData
                        readonly property bool current: win.page === "change" && win.subject === String(modelData.id)
                        width: ListView.view.width
                        implicitHeight: 90
                        topPadding: 10; bottomPadding: 10
                        hoverEnabled: true
                        Accessible.name: modelData.file + ", " + win.words[modelData.what] + " " + modelData.who
                        onClicked: win.go("change", String(modelData.id))
                        background: Rectangle {
                            radius: 7; color: row.current ? win.chosen : row.hovered ? Qt.alpha(win.ink, 0.05) : "transparent"
                            border.color: row.visualFocus ? win.coral : "transparent"
                            Rectangle { visible: row.current; width: 3; height: parent.height - 24; anchors.verticalCenter: parent.verticalCenter; color: win.coral }
                        }
                        contentItem: ColumnLayout {
                            spacing: 3
                            RowLayout {
                                Layout.leftMargin: 8; Layout.rightMargin: 6
                                Caption { Layout.fillWidth: true; text: row.modelData.file; weight: 600; elide: Text.ElideMiddle; wrapMode: Text.NoWrap }
                                Glyph { visible: row.modelData.what === "conflict"; name: "both"; ink: win.gold; size: 17 }
                            }
                            Quiet { Layout.leftMargin: 8; text: win.words[row.modelData.what] + (row.modelData.what === "conflict" ? ", " : " ") + row.modelData.who }
                            Caption { Layout.leftMargin: 8; text: row.modelData.when + "  " + row.modelData.folder; color: win.tone(row.modelData.what); font.family: win.mono; font.pixelSize: 12 }
                        }
                    }
                    Quiet { visible: !list.count; anchors { horizontalCenter: parent.horizontalCenter; top: parent.top; topMargin: 50 } width: 220; horizontalAlignment: Text.AlignHCenter
                        text: search.text ? "No file here has that name." : win.filter === "conflict" ? "Nothing needs you." : "Nothing here yet." }
                }
            }
        }

        // What it means
        ColumnLayout {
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
                    x: 52; y: 46
                    width: Math.min(scroll.availableWidth - 104, 820)
                    sourceComponent: ({home: homePage, folder: folderPage, device: devicePage, change: win.change.what === "conflict" ? conflictPage : filePage})[win.page]
                }
            }
            Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge }
            Rectangle {
              Layout.fillWidth: true; implicitHeight: 42; color: win.paper
              RowLayout {
                anchors { fill: parent; leftMargin: 20; rightMargin: 12 }
                spacing: 9
                Dot { on: !win.paused }
                Caption { Layout.fillWidth: true; color: win.muted; font.family: win.mono; font.pixelSize: 12
                    text: win.paused ? "Paused. Your changes wait on this device." : win.connected + " of " + win.devices.length + " devices connected" }
                ActionButton { glyph: win.paused ? "play" : "pause"; text: win.paused ? "Resume" : "Pause"; ink: win.muted; font.pixelSize: 13; implicitHeight: 30; onClicked: win.paused = !win.paused }
              }
            }
        }
    }

    // ------------------------------------------------------------ pages

    component Attention: Card {
        id: attention
        property var item
        Layout.fillWidth: true
        implicitHeight: strip.implicitHeight + 32
        border.color: Qt.alpha(win.gold, 0.55)
        color: Qt.tint(win.raised, Qt.alpha(win.gold, 0.08))
        RowLayout {
            id: strip
            anchors { fill: parent; margins: 16; leftMargin: 20 }
            spacing: 16
            Glyph { name: "both"; ink: win.gold; size: 26 }
            ColumnLayout { spacing: 2
                Caption { Layout.fillWidth: true; text: attention.item.file + " was changed on two devices"; weight: 600; font.pixelSize: 16 }
                Quiet { Layout.fillWidth: true; text: "Both versions are safe. Choose one when you're ready, or leave them." } }
            Outline { text: "Compare"; edge: win.gold; ink: win.gold; onClicked: win.go("change", String(attention.item.id)) }
        }
    }

    component Connection: Card {
        id: link
        required property var modelData
        Layout.fillWidth: true
        implicitHeight: 142
        ColumnLayout {
            anchors { fill: parent; margins: 16 }
            spacing: 4
            RowLayout { Glyph { name: link.modelData.kind; ink: link.modelData.on ? win.good : win.muted; size: 25 } Item { Layout.fillWidth: true } Dot { on: link.modelData.on } }
            Item { Layout.fillHeight: true }
            Caption { text: link.modelData.name; weight: 600; font.pixelSize: 16 }
            Quiet { Layout.fillWidth: true; text: link.modelData.on ? link.modelData.way : "Away since Friday"; elide: Text.ElideRight; wrapMode: Text.NoWrap }
        }
        HoverHandler { id: over; cursorShape: Qt.PointingHandCursor }
        TapHandler { onTapped: win.go("device", link.modelData.name) }
        border.color: over.hovered ? win.coral : win.edge
    }

    Component {
        id: homePage
        ColumnLayout {
            spacing: 0
            Kicker { text: win.paused ? "Paused" : "Your files"; tone: win.paused ? win.gold : win.coral }
            Title { Layout.topMargin: 12; Layout.fillWidth: true
                text: win.paused ? "Nothing is moving for now." : win.needed ? "Everything is the same, except one file." : "Everything is the same." }
            Quiet { Layout.topMargin: 10; Layout.fillWidth: true; font.pixelSize: 16
                text: win.needed ? "Connected devices have the same files. Phone will catch up when it comes back." : "Connected devices have the same files. Others will catch up when they come back." }
            Repeater { model: win.changes.filter(c => c.what === "conflict")
                Attention { required property var modelData; item: modelData; Layout.topMargin: 28 } }
            Heading { text: "Devices"; Layout.topMargin: 36; Layout.bottomMargin: 14 }
            GridLayout {
                columns: Math.min(4, Math.max(2, Math.floor(parent.width / 165))); columnSpacing: 12; rowSpacing: 12; uniformCellWidths: true
                Repeater { model: win.devices; Connection {} }
                AbstractButton {
                    id: another
                    Layout.fillWidth: true; implicitHeight: 142; hoverEnabled: true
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
                    readonly property var sharers: win.devices.filter(d => d.folders.includes(modelData.name))
                    Layout.fillWidth: true; implicitHeight: 64; hoverEnabled: true
                    Accessible.name: modelData.name
                    onClicked: win.go("folder", modelData.name)
                    background: Rectangle { color: line.hovered ? Qt.alpha(win.ink, 0.04) : "transparent"; Rectangle { width: parent.width; height: 1; anchors.bottom: parent.bottom; color: win.edge } }
                    contentItem: RowLayout {
                        spacing: 14
                        Glyph { name: "folder"; ink: win.coral; size: 22; Layout.leftMargin: 4 }
                        ColumnLayout { spacing: 1; Caption { text: line.modelData.name; weight: 600 } Quiet { text: line.modelData.files + ", " + line.modelData.size } }
                        Item { Layout.fillWidth: true }
                        Row { spacing: 9; Repeater { model: line.sharers; Glyph { required property var modelData; name: modelData.kind; ink: modelData.on ? win.good : win.muted } } }
                        Glyph { name: "right"; ink: win.muted; Layout.rightMargin: 4 }
                    }
                }
            }
        }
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
        id: share
        property string glyph
        property string label
        property string detail
        property bool on
        signal flipped()
        Layout.fillWidth: true
        spacing: 0
        RowLayout {
            Layout.preferredHeight: 62; spacing: 14
            Glyph { name: share.glyph; ink: share.on ? win.coral : win.muted; size: 22; Layout.leftMargin: 4 }
            ColumnLayout { spacing: 1; Caption { text: share.label; weight: 600 } Quiet { text: share.detail } }
            Item { Layout.fillWidth: true }
            Toggle { checked: share.on; Accessible.name: share.label; onClicked: share.flipped(); Layout.rightMargin: 4 }
        }
        Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge }
    }

    Component {
        id: folderPage
        ColumnLayout {
            spacing: 0
            Kicker { text: "Folder" }
            Title { text: win.folder.name; Layout.topMargin: 12 }
            Caption { text: win.folder.path; color: win.muted; font.family: win.mono; font.pixelSize: 14; Layout.topMargin: 8 }
            RowLayout { Layout.topMargin: 24; spacing: 10
                Primary { text: "Open folder"; glyph: "folder"; onClicked: note.say("This would open " + win.folder.path + " in your file manager.") }
                Outline { text: "Removed files"; glyph: "restore"; onClicked: win.filter = "removed" } }
            RowLayout { Layout.topMargin: 32; spacing: 20; uniformCellSizes: true; Fact { label: "Files"; value: win.folder.files } Fact { label: "Size"; value: win.folder.size } Fact { label: "Kept after removal"; value: "30 days" } }
            Heading { text: "Shared with"; Layout.topMargin: 38; Layout.bottomMargin: 4 }
            Repeater { model: win.devices
                ShareRow { required property var modelData; glyph: modelData.kind; label: modelData.name; on: modelData.folders.includes(win.folder.name)
                    detail: on ? (modelData.on ? "Has the same files" : "Will catch up when it comes back") : "Not shared"
                    onFlipped: win.toggleShare(modelData.name, win.folder.name) } }
            Quiet { Layout.topMargin: 16; Layout.fillWidth: true; text: "Turning a device off stops new changes from reaching it. It keeps the files it already has." }
        }
    }

    Component {
        id: devicePage
        ColumnLayout {
            spacing: 0
            Kicker { text: win.device.on ? "Connected" : "Away"; tone: win.device.on ? win.good : win.gold }
            Title { text: win.device.name; Layout.topMargin: 12 }
            Quiet { text: win.device.seen; font.pixelSize: 16; Layout.topMargin: 8 }
            Card {
                Layout.fillWidth: true; Layout.topMargin: 28; implicitHeight: 132
                RowLayout {
                    anchors { fill: parent; margins: 24 }
                    spacing: 18
                    Column { spacing: 8; Glyph { name: "laptop"; ink: win.ink; size: 36; anchors.horizontalCenter: parent.horizontalCenter } Quiet { text: "This laptop" } }
                    Rectangle { visible: win.device.on; Layout.fillWidth: true; implicitHeight: 2; color: win.good }
                    Row { visible: !win.device.on; Layout.fillWidth: true; clip: true; spacing: 7; Repeater { model: 60; Rectangle { width: 7; height: 2; color: win.muted } } }
                    Column { spacing: 3; Layout.alignment: Qt.AlignVCenter
                        Caption { text: win.device.way; anchors.horizontalCenter: parent.horizontalCenter; weight: 600; color: win.device.on ? win.good : win.muted }
                        Caption { text: win.device.speed || "Changes will wait"; anchors.horizontalCenter: parent.horizontalCenter; color: win.muted; font.family: win.mono; font.pixelSize: 12 } }
                    Rectangle { visible: win.device.on; Layout.fillWidth: true; implicitHeight: 2; color: win.good }
                    Row { visible: !win.device.on; Layout.fillWidth: true; clip: true; spacing: 7; Repeater { model: 60; Rectangle { width: 7; height: 2; color: win.muted } } }
                    Column { spacing: 8; Glyph { name: win.device.kind; ink: win.device.on ? win.good : win.muted; size: 36; anchors.horizontalCenter: parent.horizontalCenter } Quiet { text: win.device.name } }
                }
            }
            Heading { text: "Folders you share with it"; Layout.topMargin: 36; Layout.bottomMargin: 4 }
            Repeater { model: win.folders
                ShareRow { required property var modelData; glyph: "folder"; label: modelData.name; detail: modelData.files + ", " + modelData.size; on: win.device.folders.includes(modelData.name)
                    onFlipped: win.toggleShare(win.device.name, modelData.name) } }
            Heading { text: "Connection"; Layout.topMargin: 36; Layout.bottomMargin: 12 }
            RowLayout { spacing: 20; uniformCellSizes: true; Fact { label: "Address"; value: win.device.detail } Fact { label: "Encrypted"; value: "Yes, always" } Fact { label: "Approved"; value: "12 December" } }
            RowLayout { Layout.topMargin: 26; spacing: 10
                Outline { text: "Change address"; onClicked: note.say("You can type an address here if the device isn't found by itself.") }
                Outline { text: "Remove device"; ink: win.gold; onClicked: note.say("This would ask first. The device keeps the files it already has.") } }
        }
    }

    Component {
        id: filePage
        ColumnLayout {
            id: filed
            spacing: 0
            readonly property bool gone: win.change.what === "removed"
            Kicker { text: win.words[win.change.what]; tone: win.tone(win.change.what) }
            Title { text: win.change.file; Layout.topMargin: 12; Layout.fillWidth: true }
            Quiet { Layout.topMargin: 8; font.pixelSize: 16; text: win.words[win.change.what] + " " + win.change.who + ", " + win.change.when.toLowerCase() }
            RowLayout { Layout.topMargin: 24; spacing: 10
                Primary { text: filed.gone ? "Restore" : "Open file"; glyph: filed.gone ? "restore" : win.kindOf(win.change.file)
                    onClicked: if (filed.gone) { win.mark(win.change.id, "restored", "to every device"); note.say("Restored. It will return on your other devices too.") } else note.say("This would open the file.") }
                Outline { text: "Show in folder"; visible: !filed.gone; onClicked: win.go("folder", win.change.folder) } }
            Heading { text: "Versions"; Layout.topMargin: 38; Layout.bottomMargin: 6 }
            Repeater {
                model: filed.gone ? [["Last version", "Kept on this laptop until 27 January"]] : [["Now", win.change.when + ", " + win.change.who], ["Before", "12 December, on this laptop"], ["First", "3 December, on Studio"]]
                ColumnLayout { id: version; required property var modelData; required property int index; Layout.fillWidth: true; spacing: 0
                    RowLayout { Layout.preferredHeight: 60
                        ColumnLayout { spacing: 1; Caption { text: version.modelData[0]; weight: 600 } Quiet { text: version.modelData[1] } }
                        Item { Layout.fillWidth: true }
                        ActionButton { visible: version.index > 0; text: "Bring back"; ink: win.coral; onClicked: note.say("This would become the current version. The others stay here.") } }
                    Rectangle { Layout.fillWidth: true; implicitHeight: 1; color: win.edge } }
            }
        }
    }

    component Version: Card {
        id: version
        property string device
        property string when
        property string glyph
        property var lines
        property bool newest
        signal use()
        Layout.fillWidth: true; Layout.alignment: Qt.AlignTop
        implicitHeight: inside.implicitHeight + 40
        ColumnLayout {
            id: inside
            anchors { left: parent.left; right: parent.right; top: parent.top; margins: 20 }
            spacing: 6
            RowLayout { spacing: 10; Glyph { name: version.glyph; ink: win.coral; size: 22 } Caption { text: version.device; weight: 600; font.pixelSize: 17; Layout.fillWidth: true }
                Caption { visible: version.newest; text: "Newer"; color: win.good; font.family: win.mono; font.pixelSize: 12 } }
            Quiet { text: version.when; Layout.bottomMargin: 10 }
            Repeater { model: version.lines
                Rectangle { id: linebox; required property var modelData; Layout.fillWidth: true; implicitHeight: words.implicitHeight + 10; radius: 4; color: modelData[1] ? Qt.alpha(win.gold, 0.17) : "transparent"
                    Caption { id: words; x: 9; y: 5; width: parent.width - 18; text: linebox.modelData[0]; font.pixelSize: 14; weight: linebox.modelData[1] ? 650 : 500 } } }
            Primary { Layout.fillWidth: true; Layout.topMargin: 14; text: "Use this one"; onClicked: version.use() }
        }
    }

    Component {
        id: conflictPage
        ColumnLayout {
            id: choosing
            spacing: 0
            function settle(which: string): void { win.mark(win.change.id, "settled", which); note.say("Done. The other version is kept in case you change your mind.") }
            Kicker { text: "Needs you"; tone: win.gold }
            Title { text: "Which version do you want?"; Layout.topMargin: 12; Layout.fillWidth: true }
            Quiet { Layout.topMargin: 10; Layout.fillWidth: true; font.pixelSize: 16; text: win.change.file + " was changed on this laptop and on Studio while they were apart. The differences are marked." }
            GridLayout {
                Layout.topMargin: 28; columns: width < 520 ? 1 : 2; columnSpacing: 14; rowSpacing: 14; uniformCellWidths: true
                Version { device: "This laptop"; glyph: "laptop"; when: "Today at 10:42"; newest: true; onUse: choosing.settle("with this laptop's version")
                    lines: [["Garden plan", false], ["Order tomato seeds", false], ["Repair the drip line", false], ["Move the olive tree in March", true], ["Buy two rolls of netting", true]] }
                Version { device: "Studio"; glyph: "desktop"; when: "Today at 10:15"; onUse: choosing.settle("with Studio's version")
                    lines: [["Garden plan", false], ["Order tomato seeds", false], ["Repair the drip line", false], ["Move the olive tree in February", true]] }
            }
            RowLayout { Layout.topMargin: 18; spacing: 10
                Outline { text: "Keep both files"; glyph: "both"; onClicked: choosing.settle("by keeping both") }
                Quiet { Layout.fillWidth: true; text: "Whichever you choose, the other version is kept for 30 days." } }
        }
    }

    // ------------------------------------------------------------ adding a device

    component Sheet: Popup {
        id: sheet
        default property alias content: body.data
        property string heading
        parent: Overlay.overlay
        anchors.centerIn: parent
        width: 560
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
        property int step: 0
        property string found: "Kitchen tablet"
        property var picked: ["Notes"]
        heading: ["Add a device", "Do these numbers match?", "Which folders?"][step]
        function start(): void { step = 0; picked = ["Notes"]; open() }

        ColumnLayout {
            visible: adding.step === 0; spacing: 10
            Quiet { Layout.fillWidth: true; text: "Open Samefold on the other device. It will show up here if it's on the same network." }
            AbstractButton {
                id: nearby
                Layout.fillWidth: true; implicitHeight: 66; hoverEnabled: true; Layout.topMargin: 6
                Accessible.name: adding.found
                onClicked: adding.step = 1
                background: Rectangle { radius: 9; color: nearby.hovered ? win.chosen : win.raised; border.color: nearby.hovered || nearby.visualFocus ? win.coral : win.edge }
                contentItem: RowLayout { spacing: 14; Glyph { name: "phone"; ink: win.coral; size: 24; Layout.leftMargin: 12 }
                    ColumnLayout { spacing: 1; Caption { text: adding.found; weight: 600 } Quiet { text: "On your home network" } } Item { Layout.fillWidth: true } Glyph { name: "right"; ink: win.muted; Layout.rightMargin: 12 } }
            }
            Quiet { text: "Somewhere else? Type its address."; Layout.topMargin: 10 }
            RowLayout { spacing: 10
                TextField { id: address; Layout.fillWidth: true; implicitHeight: 42; color: win.ink; placeholderText: "Name or address, such as studio.example.net"; placeholderTextColor: win.muted; font.family: win.face; font.pixelSize: 15; leftPadding: 13
                    background: Rectangle { radius: 7; color: win.paper; border.color: address.activeFocus ? win.coral : win.edge } onAccepted: if (text) adding.step = 1 }
                Outline { text: "Connect"; enabled: !!address.text; onClicked: adding.step = 1 } }
        }
        ColumnLayout {
            visible: adding.step === 1; spacing: 14
            Quiet { Layout.fillWidth: true; text: "Look at " + adding.found + ". It should show the same six digits. This is how you know it's really your device." }
            Rectangle { Layout.fillWidth: true; implicitHeight: 124; radius: 10; color: win.paper; border.color: win.edge
                Caption { anchors.centerIn: parent; text: "507 374"; font.family: win.display; font.pixelSize: 62; font.letterSpacing: 3; color: win.coral } }
            RowLayout { spacing: 10; Primary { Layout.fillWidth: true; text: "They match"; glyph: "check"; onClicked: adding.step = 2 } Outline { Layout.fillWidth: true; text: "They're different"; onClicked: { adding.close(); note.say("Not added. Something may be between the two devices, so try again on a network you trust.") } } }
            Quiet { Layout.fillWidth: true; text: "The other device asks the same question. Both have to agree." }
        }
        ColumnLayout {
            visible: adding.step === 2; spacing: 0
            Quiet { Layout.fillWidth: true; text: adding.found + " will only see the folders you choose. You can change this later."; Layout.bottomMargin: 8 }
            Repeater { model: win.folders
                ShareRow { required property var modelData; glyph: "folder"; label: modelData.name; detail: modelData.files + ", " + modelData.size; on: adding.picked.includes(modelData.name)
                    onFlipped: adding.picked = on ? adding.picked.filter(f => f !== modelData.name) : adding.picked.concat([modelData.name]) } }
            Primary { Layout.fillWidth: true; Layout.topMargin: 20; text: "Add " + adding.found
                onClicked: { if (!win.devices.some(d => d.name === adding.found)) win.devices = win.devices.concat([{name: adding.found, kind: "phone", on: true, way: "Home network", detail: "192.168.1.31", speed: "18 MB/s", seen: "Connected now", folders: adding.picked}])
                    adding.close(); win.go("device", adding.found) } }
        }
    }

    Sheet {
        id: welcome
        heading: "Welcome to Samefold"
        Quiet { Layout.fillWidth: true; font.pixelSize: 16; text: "Keep folders the same on your own devices. There's no account to make and nothing to sign in to." }
        Quiet { text: "What should your other devices call this one?"; Layout.topMargin: 8 }
        TextField { id: named; Layout.fillWidth: true; implicitHeight: 44; text: "Laptop"; color: win.ink; leftPadding: 13; font.family: win.face; font.pixelSize: 16
            background: Rectangle { radius: 7; color: win.paper; border.color: named.activeFocus ? win.coral : win.edge } }
        RowLayout { Layout.topMargin: 12; spacing: 12; uniformCellSizes: true
            Repeater { model: [["folder", "Share a folder", "Start with files on this device"], ["link", "Join a device", "Get files from one you already use"]]
                AbstractButton { id: choice; required property var modelData; required property int index; Layout.fillWidth: true; implicitHeight: 150; hoverEnabled: true
                    Accessible.name: modelData[1]
                    onClicked: { welcome.close(); if (index) adding.start(); else note.say("This would open your file manager to choose a folder.") }
                    background: Rectangle { radius: 10; color: choice.hovered ? win.chosen : win.raised; border.color: choice.hovered || choice.visualFocus ? win.coral : win.edge }
                    contentItem: ColumnLayout { spacing: 5; Glyph { name: choice.modelData[0]; ink: win.coral; size: 28; Layout.margins: 12; Layout.bottomMargin: 6 }
                        Caption { text: choice.modelData[1]; weight: 600; font.pixelSize: 17; Layout.leftMargin: 12 } Quiet { Layout.fillWidth: true; Layout.leftMargin: 12; Layout.rightMargin: 10; text: choice.modelData[2] } Item { Layout.fillHeight: true } } } } }
    }

    Popup {
        id: note
        function say(text: string): void { saying.text = text; open(); fade.restart() }
        parent: Overlay.overlay
        x: (parent.width - width) / 2; y: parent.height - height - 60
        padding: 15; leftPadding: 20; rightPadding: 20
        closePolicy: Popup.NoAutoClose
        background: Rectangle { radius: 9; color: win.light ? "#2a1d2e" : "#fff4ee" }
        contentItem: Caption { id: saying; color: win.light ? "#fff4ee" : "#1b141f"; weight: 600 }
        Timer { id: fade; interval: 4200; onTriggered: note.close() }
    }

    // ------------------------------------------------------------ pictures for review

    readonly property var frames: [
        ["home", () => {}], ["conflict", () => go("change", "1")], ["device", () => go("device", "Studio")], ["away", () => go("device", "Phone")],
        ["folder", () => go("folder", "Pictures")], ["removed", () => go("change", "4")],
        ["add-1", () => { go("home", ""); adding.start() }], ["add-2", () => adding.step = 1], ["add-3", () => adding.step = 2],
        ["welcome", () => { adding.close(); welcome.open() }],
        ["light-home", () => { welcome.close(); light = true }], ["light-conflict", () => go("change", "1")],
        ["settled", () => { mark(1, "settled", "by keeping both"); go("home", "") }], ["paused", () => paused = true],
        ["small", () => { paused = false; light = false; mark(1, "conflict", "Laptop and Studio"); go("home", ""); win.width = 1040; win.height = 720 }], ["small-conflict", () => go("change", "1")]
    ]
    function show(index: int): string { if (index >= frames.length) return ""; frames[index][1](); return frames[index][0] }
}

// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
import QtQuick
import QtQuick.Controls.Basic

Text {
    color: ApplicationWindow.window?.ink ?? "white"
    font.family: ApplicationWindow.window?.face ?? ""
    font.pixelSize: 15
    property int weight: 500
    font.variableAxes: ({wght: weight})
    textFormat: Text.PlainText
    wrapMode: Text.Wrap
}

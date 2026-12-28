// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
#include <QFileInfo>
#include <QGuiApplication>
#include <QIcon>
#include <QQmlApplicationEngine>
#include <QQmlContext>
#include <QQuickStyle>
#include <QSettings>
#include <QStandardPaths>
#include <cstdio>
#include <cstring>

#include "service.h"
#include "theme.h"
#include "window.h"

int main(int argc, char *argv[]) {
    // --home, or --file FOLDER-ID NAME, say what to show. Notices use them.
    const bool file = argc == 4 && !std::strcmp(argv[1], "--file");
    if (argc > 1 && !file && !(argc == 2 && !std::strcmp(argv[1], "--home"))) {
        const bool help = !std::strcmp(argv[1], "--help"), version = !std::strcmp(argv[1], "--version");
        std::puts(version ? "Samefold 0.0.1" : "samefold-desktop [--help | --version]\nThe command line is \"samefold help\".");
        return help || version ? 0 : 1;
    }
    QGuiApplication app(argc, argv);
    app.setApplicationName("samefold");
    app.setApplicationVersion("0.0.1");
    app.setDesktopFileName("samefold-desktop");
    app.setWindowIcon(QIcon::fromTheme("samefold-desktop", QIcon(":/samefold-desktop.svg")));
    QQuickStyle::setStyle("Basic");

    // One window for each person. A second start only tells the first one what to show.
    const QStringList wanted = file ? QStringList{QString::fromLocal8Bit(argv[2]), QString::fromLocal8Bit(argv[3])} : QStringList{"", ""};
    const auto place = QFileInfo(Service::defaultSocket()).path() + "/window";
    if (Window::tell(place, wanted)) return 0;

    Theme theme;
    Service service;
    QSettings kept(QStandardPaths::writableLocation(QStandardPaths::StateLocation) + "/window.ini", QSettings::IniFormat);
    QQmlApplicationEngine engine;
    engine.rootContext()->setContextProperty("theme", &theme);
    engine.rootContext()->setContextProperty("samefold", &service);
    engine.setInitialProperties({{"width", qBound(420, kept.value("width", 1360).toInt(), 8192)},
                                 {"height", qBound(420, kept.value("height", 850).toInt(), 8192)},
                                 {"appearance", qBound(0, kept.value("appearance", 0).toInt(), 2)}});
    engine.load(QUrl("qrc:/Main.qml"));
    if (engine.rootObjects().isEmpty()) return 1;
    auto *window = engine.rootObjects().first();
    QObject::connect(&app, &QCoreApplication::aboutToQuit, window, [&] {
        for (auto key : {"width", "height", "appearance"}) kept.setValue(key, window->property(key));
    });
    Window alone(place, window);
    if (argc > 1) alone.show(wanted);
    return app.exec();
}

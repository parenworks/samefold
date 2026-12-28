// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
#include "service.h"

#include <QCoreApplication>
#include <QDBusConnection>
#include <QDBusMessage>
#include <QDBusObjectPath>
#include <QDBusPendingCallWatcher>
#include <QDBusPendingReply>
#include <QDesktopServices>
#include <QDir>
#include <QFileInfo>
#include <QJSEngine>
#include <QJsonDocument>
#include <QJsonObject>
#include <QProcess>
#include <QStandardPaths>
#include <QUrl>
#include <QUuid>

namespace {
const QString portal = "org.freedesktop.portal.Desktop";
const QString portalRequest = "org.freedesktop.portal.Request";
const QString unit = "samefold.service";
}

QString Service::defaultSocket() {
    const auto home = qEnvironmentVariable("SAMEFOLD_HOME");
    return QDir(home.isEmpty() ? QDir::homePath() + "/.local/share/samefold" : home).filePath("control");
}

QString Service::defaultProgram() {
    const auto beside = QCoreApplication::applicationDirPath();
    for (const auto &path : {beside + "/samefold", beside + "/../../build/samefold"})
        if (QFileInfo(path).isExecutable()) return QDir::cleanPath(path);
    return QStandardPaths::findExecutable("samefold");
}

Service::Service(const QString &socket, const QString &program, QObject *parent)
    : QObject(parent), m_path(socket), m_program(program) {
    connect(&m_socket, &QLocalSocket::connected, this, [this] {
        m_tries = 0;
        m_started = false;
        m_socket.write("{\"do\":\"follow\"}\n");
    });
    connect(&m_socket, &QLocalSocket::readyRead, this, &Service::receive);
    connect(&m_socket, &QLocalSocket::disconnected, this, &Service::lost);
    connect(&m_socket, &QLocalSocket::errorOccurred, this, [this] {
        if (m_socket.state() != QLocalSocket::ConnectedState) lost();
    });
    m_retry.setSingleShot(true);
    connect(&m_retry, &QTimer::timeout, this, &Service::reach);
    reach();
}

void Service::reach() {
    if (m_socket.state() == QLocalSocket::UnconnectedState) m_socket.connectToServer(m_path);
}

void Service::start() {
    if (m_program.isEmpty()) return;
    // Under systemd it is started again if it fails, and at each login.
    m_started = true;
    const bool own = qEnvironmentVariableIsEmpty("SAMEFOLD_HOME");
    const auto file = QStandardPaths::locate(QStandardPaths::GenericConfigLocation, "systemd/user/default.target.wants/" + unit);
    if (own && !file.isEmpty()) QProcess::startDetached("systemctl", {"--user", "start", unit});
    else {
        QProcess program;
        program.setProgram(m_program);
        program.setArguments({"service"});
        program.setWorkingDirectory(QDir::homePath());
        // It outlives this window, so it must not hold on to its output.
        program.setStandardInputFile(QProcess::nullDevice());
        program.setStandardOutputFile(QProcess::nullDevice());
        program.setStandardErrorFile(QProcess::nullDevice());
        program.startDetached();
    }
}

void Service::lost() {
    if (m_retry.isActive()) return;
    const auto waiting = std::exchange(m_waiting, {});
    for (const auto &function : waiting) answer(function, {qjsEngine(this) ? qjsEngine(this)->toScriptValue(QVariantMap{{"error", tr("Samefold stopped.")}}) : QJSValue()});
    // Only when the window opens. Later, someone may have stopped it on purpose, and
    // systemd itself starts it again after a failure.
    if (!m_seen && !m_started) start();
    const auto problem = ++m_tries < 12 ? QString()
        : stopped() ? tr("Samefold is stopped.")
        : m_program.isEmpty() ? tr("The background program is not installed.") : tr("The background program did not start.");
    if (m_connected || problem != m_problem) {
        m_connected = false;
        m_problem = problem;
        emit connectedChanged();
    }
    m_retry.start(m_tries < 12 ? 300 : 3000);
}

void Service::receive() {
    while (m_socket.canReadLine()) {
        const auto message = QJsonDocument::fromJson(m_socket.readLine()).object();
        if (message.contains("state")) {
            m_state = message.value("state").toObject().toVariantMap();
            emit stateChanged();
            if (!m_connected) {
                m_connected = true;
                m_seen = true;
                m_problem.clear();
                emit connectedChanged();
            }
        } else if (auto *engine = qjsEngine(this)) {
            answer(m_waiting.take(message.value("id").toInt()), {engine->toScriptValue(message.toVariantMap())});
        }
    }
}

void Service::answer(const QJSValue &function, const QJSValueList &values) {
    if (!function.isCallable()) return;
    const auto result = QJSValue(function).call(values);
    if (result.isError()) qWarning().noquote() << "QML answer:" << result.toString();
}

void Service::ask(const QString &what, const QVariantMap &fields, const QJSValue &function) {
    if (!m_connected) return;
    auto request = QJsonObject::fromVariantMap(fields);
    request["do"] = what;
    request["id"] = ++m_next;
    m_waiting.insert(m_next, function);
    m_socket.write(QJsonDocument(request).toJson(QJsonDocument::Compact) + '\n');
}

void Service::endChoice(const QJSValueList &values) {
    if (!m_choice.isEmpty())
        QDBusConnection::sessionBus().disconnect(portal, m_choice, portalRequest, "Response",
                                                this, SLOT(folderChosen(uint,QVariantMap)));
    m_choice.clear();
    answer(std::exchange(m_chosen, {}), values);
}

void Service::chooseFolder(const QString &title, const QJSValue &function) {
    if (!m_choice.isEmpty()) return;
    m_chosen = function;
    auto bus = QDBusConnection::sessionBus();
    const auto token = "samefold" + QUuid::createUuid().toString(QUuid::Id128);
    m_choice = "/org/freedesktop/portal/desktop/request/" + bus.baseService().mid(1).replace('.', '_') + "/" + token;
    if (!bus.connect(portal, m_choice, portalRequest, "Response", this, SLOT(folderChosen(uint,QVariantMap))))
        return endChoice({});
    auto call = QDBusMessage::createMethodCall(portal, "/org/freedesktop/portal/desktop",
                                               "org.freedesktop.portal.FileChooser", "OpenFile");
    call << QString() << title << QVariantMap{{"handle_token", token}, {"modal", true}, {"directory", true}};
    auto *watch = new QDBusPendingCallWatcher(bus.asyncCall(call), this);
    connect(watch, &QDBusPendingCallWatcher::finished, this, [this, path = m_choice, watch] {
        QDBusPendingReply<QDBusObjectPath> reply = *watch;
        watch->deleteLater();
        if (path == m_choice && (reply.isError() || reply.value().path() != path)) endChoice({});
    });
}

void Service::folderChosen(uint response, const QVariantMap &results) {
    const auto uri = QUrl(results.value("uris").toStringList().value(0));
    endChoice({response == 0 && uri.isLocalFile() ? uri.toLocalFile() : QString()});
}

bool Service::open(const QString &path) {
    // Shared files come from other devices, so nothing that could run is opened.
    const QFileInfo file(path);
    if (!file.exists() || (file.isFile() && (file.isExecutable() || file.isSymLink()
                                             || file.suffix().compare("desktop", Qt::CaseInsensitive) == 0)))
        return false;
    return QDesktopServices::openUrl(QUrl::fromLocalFile(path));
}

void Service::showInFolder(const QString &path) {
    auto call = QDBusMessage::createMethodCall("org.freedesktop.FileManager1", "/org/freedesktop/FileManager1",
                                               "org.freedesktop.FileManager1", "ShowItems");
    call << QStringList{url(path).toString(QUrl::FullyEncoded)} << QString();
    auto *watch = new QDBusPendingCallWatcher(QDBusConnection::sessionBus().asyncCall(call), this);
    connect(watch, &QDBusPendingCallWatcher::finished, this, [path, watch] {
        if (watch->isError()) QDesktopServices::openUrl(QUrl::fromLocalFile(QFileInfo(path).absolutePath()));
        watch->deleteLater();
    });
}

QUrl Service::url(const QString &path) const { return QUrl::fromLocalFile(path); }

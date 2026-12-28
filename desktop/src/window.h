// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
#pragma once

#include <QJsonArray>
#include <QJsonDocument>
#include <QLocalServer>
#include <QLocalSocket>
#include <QWindow>

// Keeps the app to one window. The socket is in the service's own directory, which
// nobody else can enter.
class Window : public QObject {
public:
    // Tell a window that is already open what to show. False if there is none.
    static bool tell(const QString &place, const QStringList &wanted) {
        QLocalSocket socket;
        socket.connectToServer(place);
        if (!socket.waitForConnected(500)) return false;
        socket.write(QJsonDocument(QJsonArray::fromStringList(wanted)).toJson(QJsonDocument::Compact) + '\n');
        return socket.waitForBytesWritten(1000) && (socket.waitForDisconnected(2000) || true);
    }

    Window(const QString &place, QObject *root) : m_root(root) {
        QLocalServer::removeServer(place);
        m_server.setSocketOptions(QLocalServer::UserAccessOption);
        m_server.listen(place);
        connect(&m_server, &QLocalServer::newConnection, this, [this] {
            auto *socket = m_server.nextPendingConnection();
            connect(socket, &QLocalSocket::disconnected, socket, &QObject::deleteLater);
            connect(socket, &QLocalSocket::readyRead, this, [this, socket] {
                if (!socket->canReadLine()) return;
                const auto wanted = QJsonDocument::fromJson(socket->readLine()).array().toVariantList();
                socket->disconnectFromServer();
                show({wanted.value(0).toString(), wanted.value(1).toString()});
            });
        });
    }

    void show(const QStringList &wanted) {
        QMetaObject::invokeMethod(m_root, "visit", Q_ARG(QString, wanted.value(0)), Q_ARG(QString, wanted.value(1)));
        if (auto *window = qobject_cast<QWindow *>(m_root)) {
            window->show();
            window->raise();
            window->requestActivate();
        }
    }

private:
    QLocalServer m_server;
    QObject *m_root;
};

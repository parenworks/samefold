// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
#pragma once

#include <QHash>
#include <QJSValue>
#include <QLocalSocket>
#include <QObject>
#include <QTimer>
#include <QUrl>
#include <QVariantMap>

// The background program, as the window sees it: its latest state, and a way to
// ask it for things. Starts the program if it isn't running.
class Service : public QObject {
    Q_OBJECT
    Q_PROPERTY(QVariantMap state READ state NOTIFY stateChanged)
    Q_PROPERTY(bool connected READ connected NOTIFY connectedChanged)
    Q_PROPERTY(QString problem READ problem NOTIFY connectedChanged)
    Q_PROPERTY(bool stopped READ stopped NOTIFY connectedChanged)

public:
    // Tests pass their own socket and program. An empty program is never started.
    explicit Service(const QString &socket = defaultSocket(), const QString &program = defaultProgram(),
                     QObject *parent = nullptr);
    ~Service() override { m_socket.disconnect(this); }
    static QString defaultSocket();
    static QString defaultProgram();

    QVariantMap state() const { return m_state; }
    bool connected() const { return m_connected; }
    QString problem() const { return m_problem; }
    // It was running, and is not any more.
    bool stopped() const { return m_seen && !m_connected && !m_program.isEmpty(); }
    Q_INVOKABLE void start();

    // The answer is given the reply. It has "error" if the request failed.
    Q_INVOKABLE void ask(const QString &what, const QVariantMap &fields = {}, const QJSValue &answer = {});
    // The answer is given a path, or "" if nothing was chosen, or undefined if
    // this desktop has no way to choose.
    Q_INVOKABLE void chooseFolder(const QString &title, const QJSValue &answer);
    Q_INVOKABLE bool open(const QString &path);
    Q_INVOKABLE void showInFolder(const QString &path);
    Q_INVOKABLE QUrl url(const QString &path) const;

signals:
    void stateChanged();
    void connectedChanged();

private slots:
    void folderChosen(uint response, const QVariantMap &results);

private:
    void reach();
    void lost();
    void receive();
    void answer(const QJSValue &function, const QJSValueList &values);
    void endChoice(const QJSValueList &values);

    QString m_path, m_program, m_problem, m_choice;
    QLocalSocket m_socket;
    QTimer m_retry;
    QVariantMap m_state;
    QHash<int, QJSValue> m_waiting;
    QJSValue m_chosen;
    int m_next = 0, m_tries = 0;
    bool m_connected = false, m_started = false, m_seen = false;
};

// SPDX-License-Identifier: AGPL-3.0-or-later
// SPDX-FileCopyrightText: 2026 Glenn Thompson
#include <QDir>
#include <QFile>
#include <QJsonArray>
#include <QJsonDocument>
#include <QJsonObject>
#include <QLocalServer>
#include <QLocalSocket>
#include <QProcess>
#include <QQmlApplicationEngine>
#include <QQmlContext>
#include <QQmlProperty>
#include <QQuickItem>
#include <QQuickStyle>
#include <QQuickWindow>
#include <QTemporaryDir>
#include <QtTest>
#include <memory>

#include "service.h"
#include "theme.h"
#include "window.h"

namespace {

QJsonObject object(const char *text) {
    QJsonParseError error;
    const auto document = QJsonDocument::fromJson(QByteArray(text).replace('\'', '"'), &error);
    if (error.error) qFatal("%s", qPrintable(error.errorString()));
    return document.object();
}

// Stands in for the background program: sends a state, and remembers what it was asked.
class Fake : public QObject {
public:
    explicit Fake(const QString &path) {
        server.listen(path);
        connect(&server, &QLocalServer::newConnection, this, [this] {
            socket = server.nextPendingConnection();
            connect(socket, &QLocalSocket::readyRead, this, [this] {
                while (socket->canReadLine()) {
                    const auto request = QJsonDocument::fromJson(socket->readLine()).object();
                    const auto what = request["do"].toString();
                    if (what == "follow") { send(); continue; }
                    asked << request;
                    auto reply = replies.value(what).toObject();
                    reply["id"] = request["id"];
                    write(reply);
                }
            });
        });
    }
    void write(const QJsonObject &message) { socket->write(QJsonDocument(message).toJson(QJsonDocument::Compact) + '\n'); }
    void send() { write({{"state", state}}); }
    QJsonObject last(const QString &what) const {
        for (auto i = asked.crbegin(); i != asked.crend(); ++i) if ((*i)["do"] == what) return *i;
        return {};
    }

    QLocalServer server;
    QLocalSocket *socket = nullptr;
    QJsonObject state, replies;
    QList<QJsonObject> asked;
};

QJsonObject invented() {
    auto state = object(R"({
      'device': {'id': 'me', 'name': 'Laptop', 'kind': 'laptop', 'port': 21520}, 'home': '/home/ada/', 'paused': false, 'tell': true, 'needs': [], 'pairing': null,
      'folders': [
        {'id': 'notes', 'name': 'Notes', 'path': '/home/ada/Notes/', 'files': 1284, 'bytes': 38200000, 'devices': ['studio', 'phone'], 'problem': '', 'looking': false, 'left': 0, 'skipped': [], 'held': []},
        {'id': 'pictures', 'name': 'Pictures', 'path': '/home/ada/Pictures/', 'files': 6902, 'bytes': 41200000000, 'devices': ['studio', 'shelf'], 'problem': '', 'looking': false, 'left': 4,
         'skipped': [{'count': 2, 'title': '2 files over 256 MB', 'why': 'Too big for now.', 'names': ['a.qcow2', 'b.qcow2']}, {'count': 59, 'title': '59 links', 'why': 'A link only points elsewhere.', 'names': ['one', 'two', 'three']}], 'held': []},
        {'id': 'projects', 'name': 'Projects', 'path': '/home/ada/Work/Projects/', 'files': 3310, 'bytes': 2100000000, 'devices': ['studio'], 'problem': '', 'looking': false, 'left': 0, 'skipped': [], 'held': []}],
      'devices': [
        {'id': 'studio', 'name': 'Studio', 'kind': 'desktop', 'address': '', 'last': '192.168.1.24:21520', 'on': true, 'met': true, 'seen': 0, 'way': 'Local network', 'host': '192.168.1.24', 'rate': 41000000, 'waiting': 0, 'trouble': '', 'has': ['notes', 'pictures']},
        {'id': 'shelf', 'name': 'Shelf server', 'kind': 'server', 'address': 'shelf', 'last': '100.90.1.2:21520', 'on': true, 'met': true, 'seen': 0, 'way': 'Tailscale', 'host': '100.90.1.2', 'rate': 0, 'waiting': 0, 'trouble': '', 'has': ['pictures']},
        {'id': 'phone', 'name': 'Cabin', 'kind': 'laptop', 'address': '', 'last': '192.168.1.52:21520', 'on': false, 'met': false, 'seen': 1798200000, 'way': '', 'host': '', 'rate': 0, 'waiting': 0, 'trouble': 'No answer from 192.168.1.52 port 21520.', 'has': ['notes']}],
      'offers': [], 'conflicts': [{'folder': 'notes', 'name': 'Garden plan.org', 'copies': 1}],
      'removed': [{'folder': 'projects', 'name': 'Old estimate.txt', 'by': 'studio', 'time': 1798440000}, {'folder': 'pictures', 'name': 'Blurred harbour.jpg', 'by': 'me', 'time': 1798200000}],
      'changes': [
        {'number': 9, 'folder': 'pictures', 'name': 'Harbour at dawn.jpg', 'what': 'received', 'by': 'studio', 'time': 1798443000},
        {'number': 8, 'folder': 'notes', 'name': 'Reading list.org', 'what': 'changed-here', 'by': 'me', 'time': 1798442000},
        {'number': 7, 'folder': 'projects', 'name': 'Old estimate.txt', 'what': 'deleted', 'by': 'studio', 'time': 1798440000},
        {'number': 6, 'folder': 'projects', 'name': 'Survey/Site map.png', 'what': 'received', 'by': 'studio', 'time': 1798360000},
        {'number': 5, 'folder': 'notes', 'name': 'Recipes/Flatbread.org', 'what': 'received', 'by': 'phone', 'time': 1798200000}]})");
    return state;
}

const char *conflict = R"({'folder': 'notes', 'name': 'Garden plan.org', 'path': '/home/ada/Notes/Garden plan.org', 'there': true, 'hash': 'aa', 'size': 92, 'time': 1798443700, 'by': 'me', 'kept': [], 'leave': [], 'versions': [
    {'name': 'Garden plan.org', 'hash': 'aa', 'time': 1798443700, 'size': 92, 'by': 'me', 'path': '/none', 'text': true, 'lines': [{'text': 'Garden plan', 'gap': false, 'changed': false}, {'text': '', 'gap': true, 'changed': false},
      {'text': 'Move the olive tree in March', 'gap': false, 'changed': true}, {'text': 'Buy two rolls of netting', 'gap': false, 'changed': true}]},
    {'name': 'Garden plan (conflict 12345678).org', 'hash': 'bb', 'time': 1798442100, 'size': 68, 'by': 'studio', 'path': '/none', 'text': true, 'lines': [{'text': 'Garden plan', 'gap': false, 'changed': false}, {'text': '', 'gap': true, 'changed': false},
      {'text': 'Move the olive tree in February', 'gap': false, 'changed': true}]}]})";
const char *gone = R"({'folder': 'projects', 'name': 'Old estimate.txt', 'path': '/none', 'there': false, 'hash': '', 'size': 0, 'time': 1798440000, 'by': 'studio', 'versions': [], 'leave': [],
    'kept': [{'file': 'k1', 'time': 1798440000, 'size': 2300}, {'file': 'k0', 'time': 1798200000, 'size': 2100}]})";

} // namespace

class AppTests : public QObject {
    Q_OBJECT

    std::unique_ptr<QTemporaryDir> m_directory;
    std::unique_ptr<Theme> m_theme;
    std::unique_ptr<Fake> m_fake;
    std::unique_ptr<Service> m_service;
    std::unique_ptr<QQmlApplicationEngine> m_engine;
    QQuickWindow *m_window = nullptr;
    QStringList m_warnings;

    void show(const QString &socket, const QString &program = {}) {
        m_theme = std::make_unique<Theme>(m_directory->filePath("theme"));
        m_service = std::make_unique<Service>(socket, program);
        m_engine = std::make_unique<QQmlApplicationEngine>();
        connect(m_engine.get(), &QQmlEngine::warnings, this, [this](const QList<QQmlError> &list) {
            for (const auto &one : list) m_warnings << one.toString();
        });
        m_engine->rootContext()->setContextProperty("theme", m_theme.get());
        m_engine->rootContext()->setContextProperty("samefold", m_service.get());
        m_engine->setInitialProperties({{"appearance", 2}});
        m_engine->load(QUrl("qrc:/Main.qml"));
        QVERIFY(!m_engine->rootObjects().isEmpty());
        m_window = qobject_cast<QQuickWindow *>(m_engine->rootObjects().first());
    }
    void showInvented(const QJsonObject &state = invented()) {
        m_fake = std::make_unique<Fake>(m_directory->filePath("control"));
        m_fake->state = state;
        show(m_directory->filePath("control"));
        QTRY_VERIFY(m_window->property("ready").toBool());
        QTest::qWait(150);
    }

    static QQuickItem *find(QQuickItem *from, const QString &text) {
        if (!from->isVisible() || !from->isEnabled() || from->opacity() == 0) return nullptr;
        // Later children are on top.
        const auto children = from->childItems();
        for (auto i = children.crbegin(); i != children.crend(); ++i)
            if (auto *found = find(*i, text)) return found;
        const auto name = QQmlProperty::read(from, "Accessible.name", qmlContext(from)).toString();
        return from->inherits("QQuickAbstractButton") && (from->property("text") == text || name == text) ? from : nullptr;
    }
    QQuickItem *top() const { auto *item = m_window->contentItem(); while (item->parentItem()) item = item->parentItem(); return item; }
    void click(const QString &text) {
        QQuickItem *item = nullptr;
        QTRY_VERIFY2((item = find(top(), text)), qPrintable("There is no button called " + text));
        // A sheet that has just opened may still be moving into place.
        for (QPointF before(-1, -1), now; (now = item->mapToScene({})) != before; before = now) {
            QTest::qWait(60);
            if (!(item = find(top(), text))) return click(text);
        }
        QTest::mouseClick(m_window, Qt::LeftButton, {}, item->mapToScene(QPointF(item->width() / 2, item->height() / 2)).toPoint());
        QTest::qWait(120);
    }
    static bool shows(QQuickItem *from, const QString &text) {
        if (!from->isVisible() || from->opacity() == 0) return false;
        if (from->inherits("QQuickText") && from->property("text").toString().contains(text)) return true;
        const auto children = from->childItems();
        return std::any_of(children.begin(), children.end(), [&](auto *child) { return shows(child, text); });
    }
    bool shows(const QString &text) const { return shows(top(), text); }
    void picture(const QString &name) {
        const auto folder = qEnvironmentVariable("PICTURES");
        if (folder.isEmpty()) return;
        QTest::qWait(350);
        m_window->grabWindow().save(folder + "/" + name + ".png");
    }

    // Nothing that is shown may reach past the window's edge.
    void fits(QQuickItem *item, const QString &where) {
        if (!item->isVisible() || item->opacity() == 0 || item->inherits("QQuickToolTip")) return;
        if (item->inherits("QQuickText") || item->inherits("QQuickAbstractButton")) {
            const auto right = item->mapToScene(QPointF(item->width(), 0)).x();
            QVERIFY2(right <= m_window->width() + 1, qPrintable(where + ": " + item->property("text").toString() + QString(" ends at %1 of %2").arg(right).arg(m_window->width())));
        }
        if (item->clip() && item->width() <= m_window->width() && item->objectName() == "wire") return;
        for (auto *child : item->childItems()) fits(child, where);
    }

private slots:
    void init() { m_directory = std::make_unique<QTemporaryDir>(); m_warnings.clear(); }
    void cleanup() {
        m_engine.reset(); m_service.reset(); m_fake.reset(); m_theme.reset(); m_directory.reset();
        QVERIFY2(m_warnings.isEmpty(), qPrintable(m_warnings.join('\n')));
    }

    void homeSaysWhatIsHappening() {
        showInvented();
        QVERIFY(shows("Everything is the same, except one file."));
        QVERIFY(shows("Cabin will catch up when it comes back."));
        QVERIFY(shows("2 of 3 devices connected"));
        picture("home");
        auto state = m_fake->state;
        state["conflicts"] = QJsonArray{};
        m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("Everything is the same."));
        auto devices = state["devices"].toArray();
        auto studio = devices[0].toObject(); studio["waiting"] = 240; devices[0] = studio; state["devices"] = devices;
        m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("Bringing in 240 changes."));
        studio["waiting"] = 0; studio["met"] = false; devices[0] = studio; state["devices"] = devices;
        m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("Comparing your files."));
        QVERIFY(!shows("Everything is the same"));
        studio["met"] = true; studio["silent"] = true; devices[0] = studio; state["devices"] = devices;
        m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("Studio isn't answering.")); QVERIFY(shows("nothing has come back for a while"));
        QVERIFY(shows("Not answering")); QVERIFY(!shows("Everything is the same"));
        picture("silent");
        click("Studio, not answering");
        QTRY_VERIFY(shows("Nothing arriving")); QVERIFY(shows("Waiting for it to answer")); QVERIFY(!shows("Has the same files"));
        picture("silent-device");
    }

    void findingAnyFile() {
        showInvented();
        auto state = m_fake->state;
        auto changes = state["changes"].toArray();
        changes.prepend(object("{'number': 12, 'folder': 'notes', 'name': 'research', 'what': 'deleted-here', 'by': 'me', 'time': 1798443500, 'count': 12233}"));
        state["changes"] = changes; m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("12,233 files in research"));
        picture("batch");
        m_fake->replies["find"] = object(R"({'files': [{'folder': 'notes', 'name': 'research/SAMEFOLD-ON-VALIS.org', 'by': 'me', 'time': 1790000000}, {'folder': 'notes', 'name': 'Garden plan.org', 'by': 'me', 'time': 1798443700}],
            'count': 2, 'removed': [{'folder': 'notes', 'name': 'research/old.txt', 'by': 'studio', 'time': 1798440000}], 'removed-count': 12233, 'looking': []})");
        click("12,233 files in research, Removed on this laptop");
        QTRY_COMPARE(m_fake->last("find")["text"].toString(), "research/");
        QTRY_VERIFY(shows("research/SAMEFOLD-ON-VALIS.org")); QVERIFY(shows("Last changed on this laptop")); QVERIFY(shows("Two versions"));
        QVERIFY(shows("And 12,232 more. Type more of the name.")); QVERIFY(!shows("Harbour at dawn.jpg"));
        picture("found");
        click("Removed files");
        QTRY_VERIFY(!shows("research/SAMEFOLD-ON-VALIS.org")); QVERIFY(shows("research/old.txt"));
        click("Pictures");
        QTRY_COMPARE(m_fake->last("find")["folder"].toString(), "pictures");
        m_fake->replies["find"] = object("{'files': [], 'count': 0, 'removed': [], 'removed-count': 0, 'looking': ['Pictures']}");
        QTest::keyClick(m_window, Qt::Key_F, Qt::ControlModifier); QTest::keyClick(m_window, Qt::Key_Z);
        QTRY_VERIFY(shows("Still looking through Pictures.")); QVERIFY(!shows("No file here has that name."));
        m_fake->replies["find"] = object("{'files': [], 'count': 0, 'removed': [], 'removed-count': 0, 'looking': []}");
        QTest::keyClick(m_window, Qt::Key_Q);
        QTRY_VERIFY(shows("No file here has that name."));
    }

    void whatCannotBeShared() {
        showInvented();
        click("Pictures");
        QTRY_VERIFY(shows("61 items can't be shared")); QVERIFY(shows("Everything else is shared, apart from the files you leave out."));
        QVERIFY(shows("59 links")); QVERIFY(shows("And 56 more")); QVERIFY(!shows("And 0 more"));
        picture("cannot");
        click("Notes");
        QTRY_VERIFY(!shows("can't be shared"));
    }

    void choosingAVersion() {
        showInvented();
        m_fake->replies["file"] = object(conflict);
        click("Compare");
        QTRY_VERIFY(shows("Which version do you want?"));
        QCOMPARE(m_fake->last("file")["name"].toString(), "Garden plan.org");
        QVERIFY(shows("Move the olive tree in February")); QVERIFY(shows("Newer"));
        picture("conflict");
        click("Keep both files");
        QTRY_VERIFY(!m_fake->last("settle").isEmpty());
        QCOMPARE(m_fake->last("settle")["hash"].toString(), "aa"); QVERIFY(m_fake->last("settle")["use"].isNull());
        click("Use this one");
        QTRY_VERIFY(m_fake->last("settle")["use"].isString());
        m_fake->replies["settle"] = QJsonObject{{"error", "It has changed since you looked."}};
        click("Use this one");
        QTRY_VERIFY(shows("It has changed since you looked."));
    }

    void restoringAFile() {
        showInvented();
        m_fake->replies["file"] = object(gone);
        click("Removed files");
        click("Old estimate.txt, Removed on Studio");
        QTRY_VERIFY(shows("Removed on Studio")); QVERIFY(shows("kept until"));
        picture("removed");
        click("Restore");
        QTRY_COMPARE(m_fake->last("restore")["file"].toString(), "k1");
        click("Bring back");
        QTRY_VERIFY(m_fake->last("restore")["file"].isString());
    }

    void sharingWithADevice() {
        showInvented();
        click("Projects");
        QVERIFY(shows("~/Work/Projects/")); QVERIFY(shows("Waiting for Studio to accept it"));
        picture("folder");
        click("Shelf server");
        // The first match from the top is the switch, not the device's name in the list on the left.
        QTRY_COMPARE(m_fake->last("give")["device"].toString(), "shelf");
        QCOMPARE(m_fake->last("give")["folder"].toString(), "projects"); QCOMPARE(m_fake->last("give")["on"], QJsonValue(true));
        click("Stop sharing");
        QVERIFY(shows("Your files stay where they are"));
        QVERIFY(m_fake->last("unshare").isEmpty());
        click("Stop sharing");
        QTRY_COMPARE(m_fake->last("unshare")["folder"].toString(), "projects");
    }

    void leavingFilesOut() {
        showInvented();
        const auto rules = object(R"({'groups': [
          {'name': 'Files the system makes', 'why': 'Folder pictures and settings that mean nothing on another device.', 'lines': ['.DS_Store', 'Thumbs.db'], 'on': true},
          {'name': 'Unfinished and locked files', 'why': 'Downloads still under way, and the marks programs leave while a document is open.', 'lines': ['*.part'], 'on': true},
          {'name': 'Editor working files', 'why': 'Backups, swap and autosave files from Emacs, Vim and others.', 'lines': ['*~'], 'on': true},
          {'name': 'Packages that can be fetched again', 'why': 'Often thousands of small files, such as node_modules.', 'lines': ['node_modules/'], 'on': false},
          {'name': 'Git\u0027s own folders', 'why': 'Two devices changing one can damage it. Use Git itself to move these.', 'lines': ['.git/'], 'on': false}],
          'lines': ['*.raw', '/Exports/'], 'count': 4, 'left': [{'name': 'Exports/', 'line': '/Exports/'}, {'name': 'Harbour/IMG_2041.raw', 'line': '*.raw'}, {'name': 'Harbour/IMG_2042.raw', 'line': '*.raw'}, {'name': 'Thumbs.db', 'line': 'Thumbs.db'}]})");
        m_fake->replies["rules"] = rules; m_fake->replies["leave-out"] = rules;
        m_fake->replies["try-rule"] = object("{'keep': false, 'count': 212, 'bytes': 9100000000, 'names': ['Sailing/first.mov', 'Sailing/second.mov', 'Garden.mov']}");
        click("Pictures");
        QVERIFY(shows("Leaving out 4 items on this laptop"));
        click("Files to leave out");
        QTRY_VERIFY(shows("Leaving a file out never deletes it")); QVERIFY(shows("Harbour/IMG_2041.raw"));
        click("Git's own folders");
        QTRY_COMPARE(m_fake->last("leave-out")["add"].toArray(), QJsonArray{".git/"});
        click("Editor working files");
        QTRY_COMPARE(m_fake->last("leave-out")["remove"].toArray(), QJsonArray{"*~"});
        click("Remove *.raw");
        QTRY_COMPARE(m_fake->last("leave-out")["remove"].toArray(), QJsonArray{"*.raw"});
        auto *field = m_window->activeFocusItem();
        for (int i = 0; i < 40 && !(field = m_window->activeFocusItem(), field && field->inherits("QQuickTextField") && field->property("placeholderText").toString().startsWith("A name, an ending")); ++i)
            QTest::keyClick(m_window, Qt::Key_Tab);
        for (auto key : QStringLiteral("*.mov")) QTest::keyClick(m_window, key.toLatin1());
        QTRY_VERIFY(shows("This would leave out 212 files, 9.1 GB: Sailing/first.mov"));
        QCOMPARE(m_fake->last("try-rule")["line"].toString(), "*.mov");
        picture("rules");
        QTest::keyClick(m_window, Qt::Key_Return);
        QTRY_COMPARE(m_fake->last("leave-out")["add"].toArray(), QJsonArray{"*.mov"});
        // The same, starting from a file.
        auto there = object(gone); there["there"] = true; there["hash"] = "cc"; there["name"] = "Survey/Site map.png";
        const auto map = m_directory->filePath("map.png"); QImage image(300, 160, QImage::Format_RGB32); image.fill(QColor("#3a6ea5")); QVERIFY(image.save(map)); there["path"] = map;
        there["leave"] = object(R"({'a': [{'what': 'file', 'line': '/Survey/Site map.png', 'of': 'Site map.png'}, {'what': 'ending', 'line': '*.png', 'of': '.png'}, {'what': 'folder', 'line': '/Survey/', 'of': 'Survey'}]})")["a"];
        m_fake->replies["file"] = there;
        click("Home"); click("Survey/Site map.png, Received from Studio");
        click("Leave out");
        QTRY_VERIFY(shows("Every file that ends in .png"));
        picture("leave-out");
        click("Everything in Survey");
        QTRY_COMPARE(m_fake->last("leave-out")["add"].toArray(), QJsonArray{"/Survey/"});
        QCOMPARE(m_fake->last("leave-out")["folder"].toString(), "projects");
        QTRY_COMPARE(m_window->property("page").toString(), "rules");
    }

    void addingAFolder() {
        auto state = invented();
        state["offers"] = QJsonArray{object("{'device': 'phone', 'folder': 'films', 'name': 'Films', 'have': false}")};
        showInvented(state);
        QVERIFY(shows("The files will come when Cabin is back."));
        QVERIFY(find(top(), "Add a folder"));
        // The desktop's own chooser cannot be opened in a test, so start from its answer.
        QMetaObject::invokeMethod(m_window, "added", Q_ARG(QString, QString("projects")));
        QTRY_VERIFY(shows("Who should have Projects?"));
        QVERIFY(shows("Waiting for Studio to accept it"));
        picture("who");
        click("Cabin");
        QTRY_COMPARE(m_fake->last("give")["device"].toString(), "phone");
        auto folders = state["folders"].toArray(); auto projects = folders[2].toObject(); projects["devices"] = QJsonArray{"studio", "phone"}; folders[2] = projects; state["folders"] = folders;
        m_fake->state = state; m_fake->send();
        QTRY_VERIFY(shows("Will be asked when it comes back"));
        click("Done");
        QTRY_VERIFY(!shows("Who should have"));
        QCOMPARE(m_window->property("page").toString(), "folder");
    }

    void onlyOneWindow() {
        showInvented();
        m_fake->replies["file"] = object(conflict);
        const auto place = m_directory->filePath("window");
        QVERIFY(!Window::tell(place, {"", ""}));
        Window alone(place, m_window);
        click("Settings");
        // Another start of the app, as a click on a notice does.
        QProcess second;
        auto environment = QProcessEnvironment::systemEnvironment(); environment.insert("SAMEFOLD_HOME", m_directory->path()); second.setProcessEnvironment(environment);
        second.start(QCoreApplication::applicationDirPath() + "/samefold-desktop", {"--file", "notes", "Garden plan.org"});
        QTRY_COMPARE_WITH_TIMEOUT(second.state(), QProcess::NotRunning, 8000);
        QCOMPARE(second.exitCode(), 0);
        QTRY_VERIFY(shows("Which version do you want?"));
        QCOMPARE(m_window->property("file").toString(), "Garden plan.org");
        second.start(QCoreApplication::applicationDirPath() + "/samefold-desktop", {});
        QTRY_COMPARE_WITH_TIMEOUT(second.state(), QProcess::NotRunning, 8000);
        QTRY_COMPARE(m_window->property("page").toString(), "home");
    }

    void settings() {
        showInvented();
        QCOMPARE(m_window->title(), "(1) Samefold");
        click("Settings");
        QTRY_VERIFY(shows("Tell me when something needs me"));
        picture("settings");
        click("Tell me when something needs me");
        QTRY_COMPARE(m_fake->last("tell-me")["on"], QJsonValue(false));
        click("Done");
        QVERIFY(m_fake->last("rename").isEmpty());
        click("Settings");
        // Clicking gives the field the keys.
        auto *field = m_window->activeFocusItem();
        for (int i = 0; i < 20 && !(field = m_window->activeFocusItem(), field && field->inherits("QQuickTextField") && field->property("text") == "Laptop"); ++i) QTest::keyClick(m_window, Qt::Key_Tab);
        QTest::keyClick(m_window, Qt::Key_A, Qt::ControlModifier);
        for (auto key : QStringLiteral("Desk")) QTest::keyClick(m_window, key.toLatin1());
        QTest::keyClick(m_window, Qt::Key_Return);
        QTRY_COMPARE(m_fake->last("rename")["name"].toString(), "Desk");
    }

    void lookingAtADevice() {
        showInvented();
        click("Studio, connected");
        QVERIFY(shows("41 MB/s")); QVERIFY(shows("Local network"));
        picture("device");
        click("Cabin, not connected");
        QVERIFY(shows("Changes will wait")); QVERIFY(shows("No answer from"));
        picture("away");
        click("Change address");
        for (auto key : QStringLiteral("ada.example:900")) QTest::keyClick(m_window, key.toLatin1());
        click("Save");
        QTRY_COMPARE(m_fake->last("set-address")["address"].toString(), "ada.example:900");
        click("Remove device"); click("Remove device");
        QTRY_COMPARE(m_fake->last("forget")["device"].toString(), "phone");
        auto state = m_fake->state; auto devices = state["devices"].toArray(); devices.removeLast(); state["devices"] = devices;
        m_fake->state = state; m_fake->send();
        QTRY_COMPARE(m_window->property("page").toString(), "home");
    }

    void addingADevice() {
        showInvented();
        m_fake->replies["nearby"] = object(R"({'devices': [{'name': 'attic', 'address': '100.90.1.9', 'system': 'linux'}, {'name': 'shelf', 'address': '100.90.1.2', 'system': 'linux'}, {'name': 'mobile', 'address': '100.90.1.3', 'system': 'iOS'}]})");
        QTest::keyClick(m_window, Qt::Key_D, Qt::ControlModifier);
        QTRY_VERIFY(find(top(), "attic"));
        QVERIFY(!find(top(), "shelf")); QVERIFY(!find(top(), "mobile"));
        QTest::qWait(200);
        picture("add-1");
        click("attic");
        QTRY_COMPARE(m_fake->last("pair")["address"].toString(), "100.90.1.9");
        const auto phase = [this](const QString &name, const QString &problem = {}) {
            m_fake->state["pairing"] = QJsonObject{{"phase", name}, {"code", "507374"}, {"name", "Attic"}, {"kind", "desktop"}, {"id", "studio"}, {"problem", problem}};
            m_fake->send();
        };
        phase("failed", "That device isn't ready.");
        QTRY_VERIFY(shows("That device isn't ready."));
        phase("compare");
        QTRY_VERIFY(shows("507 374"));
        picture("add-2");
        click("They match");
        QTRY_COMPARE(m_fake->last("pair-answer")["match"], QJsonValue(true));
        phase("agreeing");
        QTRY_VERIFY(shows("Waiting for the answer on Attic."));
        QVERIFY(!find(top(), "They match"));
        phase("done");
        QTRY_VERIFY(shows("Which folders?"));
        picture("add-3");
        click("Notes"); click("Done");
        QTRY_COMPARE(m_fake->last("give")["folder"].toString(), "notes");
        QTRY_VERIFY(!m_fake->last("pair-stop").isEmpty());
    }

    void questionsThatWait() {
        auto state = invented();
        state["offers"] = QJsonArray{object("{'device': 'shelf', 'folder': 'films', 'name': 'Films', 'have': false}")};
        auto folders = state["folders"].toArray();
        auto notes = folders[0].toObject(); notes["held"] = QJsonArray{object("{'device': 'studio', 'count': 900}")}; folders[0] = notes;
        auto projects = folders[2].toObject(); projects["problem"] = "/home/ada/Work/Projects/ is missing, or is not a shared folder."; folders[2] = projects;
        state["folders"] = folders;
        showInvented(state);
        QVERIFY(shows("Something needs you.")); QVERIFY(shows("Studio deleted 900 files from Notes")); QVERIFY(shows("Projects can't be used just now"));
        picture("questions");
        click("Bring them back");
        QTRY_COMPARE(m_fake->last("answer-deletion")["accept"], QJsonValue(false));
        click("Choose a place");
        QVERIFY(shows("Where should Films go?"));
        picture("offer");
        click("Keep it here");
        QTRY_COMPARE(m_fake->last("accept")["path"].toString(), "~/Films");
    }

    void firstStart() {
        auto state = invented();
        for (auto key : {"folders", "devices", "conflicts", "removed", "changes"}) state[key] = QJsonArray{};
        showInvented(state);
        QTRY_VERIFY(shows("Welcome to Samefold"));
        picture("welcome");
        click("Join a device");
        QTRY_VERIFY(shows("Add a device"));
        QTRY_COMPARE(m_fake->last("rename")["name"].toString(), "Laptop");
        QTest::keyClick(m_window, Qt::Key_Escape);
        QTest::qWait(300);
        QVERIFY(shows("No folders are shared yet."));
        picture("empty");
    }

    void keysAndSearch() {
        showInvented();
        m_fake->replies["find"] = object("{'files': [{'folder': 'notes', 'name': 'Recipes/Flatbread.org', 'by': 'phone', 'time': 1798200000}], 'count': 1, 'removed': [], 'removed-count': 0, 'looking': []}");
        QTest::keyClick(m_window, Qt::Key_F, Qt::ControlModifier);
        for (auto key : QStringLiteral("flat")) QTest::keyClick(m_window, key.toLatin1());
        QTRY_COMPARE(m_window->property("rows").toList().size(), 1);
        m_fake->replies["file"] = object(gone);
        QTest::keyClick(m_window, Qt::Key_Down); QTest::keyClick(m_window, Qt::Key_Down); QTest::keyClick(m_window, Qt::Key_Return);
        QTRY_COMPARE(m_fake->last("file")["name"].toString(), "Recipes/Flatbread.org");
        QTest::keyClick(m_window, Qt::Key_Escape);
        QTRY_COMPARE(m_window->property("page").toString(), "home");
        QTest::keyClick(m_window, Qt::Key_P, Qt::ControlModifier);
        QTRY_COMPARE(m_fake->last("pause")["on"], QJsonValue(true));
        QTest::keyClick(m_window, Qt::Key_F1);
        QTRY_VERIFY(shows("Keyboard shortcuts"));
        picture("shortcuts");
    }

    void lightAndSmall() {
        showInvented();
        m_window->setProperty("appearance", 1);
        picture("light-home");
        m_fake->replies["file"] = object(conflict);
        click("Compare"); QTRY_VERIFY(shows("Which version")); picture("light-conflict");
        m_window->resize(1040, 720); m_window->setProperty("appearance", 2); picture("small-conflict");
        QTest::keyClick(m_window, Qt::Key_Escape); QTest::qWait(100); picture("small-home");
    }

    void tiledBesideAnotherWindow() {
        auto state = invented();
        state["offers"] = QJsonArray{object("{'device': 'shelf', 'folder': 'films', 'name': 'Films', 'have': false}")};
        showInvented(state);
        m_fake->replies["file"] = object(conflict);
        m_fake->replies["rules"] = object("{'groups': [{'name': 'Files the system makes', 'why': 'Folder pictures and settings that mean nothing on another device.', 'lines': ['x'], 'on': true}], 'lines': ['*.raw'], 'count': 1, 'left': [{'name': 'Exports/a long name that goes on for quite a while.raw', 'line': '*.raw'}]}");
        for (int width : {960, 640, 430}) {
            m_window->resize(width, 700);
            QTest::qWait(150);
            const auto look = [&](const QString &name) { QTest::qWait(150); fits(top(), name + QString::number(width)); picture(QString("tiled-%1-%2").arg(width).arg(name)); };
            click("Home"); look("home");
            click("Changes"); QVERIFY(shows("Find a file") || find(top(), "Harbour at dawn.jpg, Received from Studio")); look("changes");
            click("Garden plan.org, Two versions"); QTRY_VERIFY(shows("Which version do you want?")); look("versions");
            click("Notes"); look("folder"); click("Files to leave out"); QTRY_VERIFY(shows("never deletes it")); look("rules");
            click("Studio, connected"); look("device");
            click("Settings"); QTest::qWait(250); look("settings"); QTest::keyClick(m_window, Qt::Key_Escape); QTest::qWait(250);
        }
    }

    void theServiceComingAndGoing() {
        showInvented();
        m_fake->socket->disconnectFromServer();
        QTRY_VERIFY(!m_service->connected());
        QTRY_VERIFY(m_service->connected());
        m_fake.reset();
        QTRY_VERIFY(!m_service->connected());
        QTRY_VERIFY_WITH_TIMEOUT(shows("The background program is not installed."), 8000);
        picture("not-running");
        m_fake = std::make_unique<Fake>(m_directory->filePath("control")); m_fake->state = invented();
        QTRY_VERIFY_WITH_TIMEOUT(m_service->connected(), 8000);
        QVERIFY(shows("Everything is the same, except one file."));
    }

    void stoppedOnPurpose() {
        // A program that only leaves a mark each time it is started.
        const auto mark = m_directory->filePath("started"), program = m_directory->filePath("program");
        QFile file(program); QVERIFY(file.open(QIODevice::WriteOnly)); file.write("#!/bin/sh\necho x >> " + mark.toUtf8() + "\n"); file.close();
        QVERIFY(file.setPermissions(QFile::ReadOwner | QFile::WriteOwner | QFile::ExeOwner));
        const auto starts = [&] { QFile file(mark); return file.open(QIODevice::ReadOnly) ? file.readAll().count('x') : 0; };
        qputenv("SAMEFOLD_HOME", m_directory->path().toUtf8());
        show(m_directory->filePath("control"), program);
        QTRY_COMPARE(starts(), 1);
        m_fake = std::make_unique<Fake>(m_directory->filePath("control")); m_fake->state = invented();
        QTRY_VERIFY_WITH_TIMEOUT(m_service->connected(), 8000);
        m_fake.reset();
        QTRY_VERIFY_WITH_TIMEOUT(shows("Samefold is stopped."), 8000);
        QCOMPARE(starts(), 1);
        picture("stopped");
        click("Start Samefold");
        QTRY_COMPARE(starts(), 2);
        qunsetenv("SAMEFOLD_HOME");
    }

    // Two real services, one of them started by the window itself.
    void withTheRealProgram() {
        QVERIFY2(QFile::exists(PROGRAM), "Run bin/build in the folder above first.");
        const auto place = [this](const QString &name) { return m_directory->filePath(name); };
        const auto write = [&](const QString &name, const QByteArray &text) { QDir().mkpath(QFileInfo(place(name)).path()); QFile file(place(name)); QVERIFY(file.open(QIODevice::WriteOnly)); file.write(text); };
        const auto read = [&](const QString &name) { QFile file(place(name)); return file.open(QIODevice::ReadOnly) ? file.readAll() : QByteArray(); };
        write("files/plan.org", "one\ntwo\n");
        const auto port = QString::number(33000 + QCoreApplication::applicationPid() % 9000);
        const auto settings = [&](const QString &name, int number) {
            write(name + "/settings.json", QString("{\"name\":\"%1\",\"kind\":\"laptop\",\"port\":%2,\"paused\":false,\"tell\":false,\"declined\":[],\"folders\":[],\"devices\":[]}").arg(name).arg(number).toUtf8());
        };
        settings("here", port.toInt() + 1);
        QProcess there;
        auto environment = QProcessEnvironment::systemEnvironment(); environment.insert("SAMEFOLD_HOME", place("there")); there.setProcessEnvironment(environment);
        there.start(PROGRAM, {"service", port});
        qputenv("SAMEFOLD_HOME", place("here").toUtf8());
        show(Service::defaultSocket(), PROGRAM);
        QTRY_VERIFY_WITH_TIMEOUT(m_window->property("ready").toBool(), 10000);
        const auto command = [&](const QStringList &arguments, const QByteArray &input = {}) {
            QProcess run; run.setProcessEnvironment(environment); run.start(PROGRAM, arguments); run.write(input); run.closeWriteChannel();
            while (run.state() != QProcess::NotRunning) QTest::qWait(50);
            return QString::fromUtf8(run.readAllStandardOutput() + run.readAllStandardError());
        };
        command({"name", "Other"}); command({"tell-me", "off"});
        QTRY_VERIFY(shows("Welcome to Samefold"));
        click("Join a device");
        QProcess add; add.setProcessEnvironment(environment); add.start(PROGRAM, {"add", "127.0.0.1:" + QString::number(port.toInt() + 1)}); add.write("y\n");
        QTRY_VERIFY_WITH_TIMEOUT(shows("Do these numbers match?"), 10000);
        click("They match");
        QTRY_VERIFY_WITH_TIMEOUT(shows("Other is added"), 10000);
        click("Done");
        while (add.state() != QProcess::NotRunning) QTest::qWait(50);
        QTRY_VERIFY_WITH_TIMEOUT(shows("Connected now"), 15000);
        m_service->ask("share", {{"path", place("files")}});
        QTRY_VERIFY(find(top(), "files"));
        const auto folder = m_window->property("folders").toList().first().toMap()["id"].toString();
        const auto device = m_window->property("devices").toList().first().toMap()["id"].toString();
        m_service->ask("give", {{"folder", folder}, {"device", device}, {"on", true}});
        QTRY_VERIFY_WITH_TIMEOUT(command({"status"}).contains("offers files"), 10000);
        command({"accept", "files", place("copy")});
        QTRY_COMPARE_WITH_TIMEOUT(read("copy/plan.org"), QByteArray("one\ntwo\n"), 15000);
        command({"pause"}); QTRY_VERIFY(!shows("Connected now"));
        write("files/plan.org", "one\nmine\n"); write("copy/plan.org", "one\ntheirs\n");
        QTest::qWait(7000); command({"resume"});
        click("Home");
        QTRY_VERIFY_WITH_TIMEOUT(shows("plan.org was changed on two devices"), 20000);
        click("Compare");
        QTRY_VERIFY(shows("theirs")); QVERIFY(shows("mine"));
        picture("real-conflict");
        click("Use this one");
        QTRY_VERIFY_WITH_TIMEOUT(read("files/plan.org") == read("copy/plan.org") && QDir(place("copy")).entryList(QDir::Files).size() == 1 && QFile::exists(place("copy/.samefoldignore")), 15000);
        click("Home");
        QTRY_VERIFY_WITH_TIMEOUT(shows("Everything is the same."), 10000);
        picture("real-home");
        // The window would start its service again, so it goes first.
        m_engine.reset(); m_service.reset();
        there.terminate(); QVERIFY(there.waitForFinished(20000));
        QProcess::execute("sh", {"-c", "kill $(ss -Hlntp 'sport = :" + QString::number(port.toInt() + 1) + "' | grep -o 'pid=[0-9]*' | cut -d= -f2)"});
        qunsetenv("SAMEFOLD_HOME");
        QTRY_VERIFY_WITH_TIMEOUT(!QFile::exists(place("here/control")), 20000);
    }
};

int main(int argc, char **argv) {
    QGuiApplication app(argc, argv);
    QQuickStyle::setStyle("Basic");
    AppTests tests;
    return QTest::qExec(&tests, argc, argv);
}
#include "app_tests.moc"

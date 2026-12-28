// Save a picture of every screen in the design, for review.
// g++ -fPIC pictures.cpp -o pictures $(pkg-config --cflags --libs Qt6Quick) && ./pictures mockup/Main.qml OUTPUT-FOLDER
#include <QGuiApplication>
#include <QImage>
#include <QQmlApplicationEngine>
#include <QQuickWindow>
#include <QTimer>

int main(int argc, char **argv) {
    QGuiApplication app(argc, argv);
    QQmlApplicationEngine engine;
    int problems = 0;
    QObject::connect(&engine, &QQmlEngine::warnings, [&](const QList<QQmlError> &list) {
        for (const auto &one : list) { qWarning().noquote() << one.toString(); ++problems; }
    });
    engine.load(QUrl::fromLocalFile(app.arguments().at(1)));
    if (engine.rootObjects().isEmpty()) return 1;
    auto window = qobject_cast<QQuickWindow *>(engine.rootObjects().first());
    int frame = 0;
    QString name;
    QTimer timer;
    QObject::connect(&timer, &QTimer::timeout, [&] {
        if (!name.isEmpty()) window->grabWindow().save(app.arguments().at(2) + "/" + name + ".png");
        QMetaObject::invokeMethod(window, "show", Q_RETURN_ARG(QString, name), Q_ARG(int, frame++));
        if (name.isEmpty()) app.exit(problems ? 1 : 0);
    });
    timer.start(500);
    return app.exec();
}

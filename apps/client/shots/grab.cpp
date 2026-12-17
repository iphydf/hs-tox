// Screenshots of the app window for Main.hs, taken on the GUI thread.
#include <QCoreApplication>
#include <QGuiApplication>
#include <QImage>
#include <QQmlContext>
#include <QQmlProperty>
#include <QQuickWindow>
#include <QString>

namespace {

QQuickWindow *window()
{
    for (QWindow *w : QGuiApplication::topLevelWindows()) {
        if (auto *quick = qobject_cast<QQuickWindow *>(w)) {
            return quick;
        }
    }
    return nullptr;
}

template <typename F>
void onGui(F f)
{
    QMetaObject::invokeMethod(qApp, f, Qt::BlockingQueuedConnection);
}

} // namespace

extern "C" void shots_look(int dark, int width, int height)
{
    onGui([=] {
        if (QQuickWindow *w = window()) {
            // System colours are fixed on the offscreen platform.
            QQmlProperty::write(w, QStringLiteral("Material.theme"), dark, qmlContext(w));
            w->resize(width, height);
        }
    });
}

extern "C" int shots_save(const char *path)
{
    bool saved = false;
    onGui([&] {
        if (QQuickWindow *w = window()) {
            saved = w->grabWindow().save(QString::fromUtf8(path));
        }
    });
    return saved;
}

extern "C" void shots_quit(void)
{
    onGui([] { QCoreApplication::quit(); });
}


#include "utils.h"
#include "MainWindow.h"


GLContext::GLContext(const QSurfaceFormat& format) : QOpenGLWidget() {
    setFormat(format);
    this->drawingCallback = emptyDrawingCallback;
};

void GLContext::paintEvent(QPaintEvent* event) {

    event->accept();

    QPainter painter(this);
    painter.setRenderHints(QPainter::SmoothPixmapTransform, true);
    this->drawingCallback(&painter);
};

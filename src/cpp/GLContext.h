
#pragma once

#include <QOpenGLWidget>
#include <QSurfaceFormat>

#include "utils.h"

class GLContext : public QOpenGLWidget {

Q_OBJECT

public:

    GLContext(const QSurfaceFormat& format);

    drawingCallbackFunction* drawingCallback;

    void paintEvent(QPaintEvent* event) override;

};

#ifndef MICDEBUGGER_H
#define MICDEBUGGER_H

/*
* Copyright 2026 Rochus Keller <mailto:me@rochus-keller.ch>
*
* This file is part of the Micron language project.
*
* The following is the license that applies to this copy of the
* file. For a license to use the file under conditions
* other than those described here, please email to me@rochus-keller.ch.
*
* GNU General Public License Usage
* This file may be used under the terms of the GNU General Public
* License (GPL) versions 2.0 or 3.0 as published by the Free Software
* Foundation and appearing in the file LICENSE.GPL included in
* the packaging of this file. Please review the following information
* to ensure GNU General Public Licensing requirements will be met:
* http://www.fsf.org/licensing/licenses/info/GPLv2.html and
* http://www.gnu.org/copyleft/gpl.html.
*/

#include <LeanDap/DapDebuggerBase.h>

class QMainWindow;
class QTreeWidget;
class QTreeWidgetItem;

namespace Dap 
{ 
    class DebuggerInt; 
}
namespace Dbg 
{ 
    class VmDebugger; 
}
namespace Meng 
{ 
    class Runner; 
}

namespace Mic
{
    class Debugger : public QObject
    {
        Q_OBJECT
    public:
        explicit Debugger(QMainWindow* parent);
        ~Debugger();
        
        Dap::DebuggerBase* active() const { return d_active; }
        bool isVm() const;
        Meng::Runner* vm() const { return d_runner; }

        bool suspended() const { return d_suspended; }
        bool canRestart() const;
        
        bool openGdb(const QString& program, const QStringList& args, bool stopAtEntry = false,
                     const QString& entryPoint = QString());
        bool openVm(const QString& image, const QString& arguments, const QString& workingDir, bool stopAtEntry);
        
        void close();
        void clear();
        void createStack();
        void createVariables();
        void resume();
        void stepIn();
        void stepOver();
        void stepOut();
        void pause();
        void restart();
        
    signals:
        void event(const Dap::DebuggerEvent& value);
        void error(const QString& text);
        void log(const QString& text);
        void source(const QString& file, int line);
        void clearMarkers();
        
    private slots:
        void onEvent(const Dap::DebuggerEvent& value);
        void onStackSelected(QTreeWidgetItem* item, QTreeWidgetItem* previous);
        void onExpanded(QTreeWidgetItem* item);
        void onValue(QTreeWidgetItem* item, int column);
        void refresh();
        
    protected:
        void select(Dap::DebuggerBase* provider);
        void selectFrame(int index);
        void prepare();
        void control(bool success);
        void append(QTreeWidgetItem* parent, const QList<Dap::Variable>& values, int reference, int offset);
        
    private:
        QMainWindow* d_window;
        Dap::DebuggerBase* d_active;
        Dap::DebuggerInt* d_gdb;
        Meng::Runner* d_runner;
        Dbg::VmDebugger* d_vm;
        QTreeWidget* d_stackView;
        QTreeWidget* d_variablesView;
        QList<Dap::Frame> d_stack;
        int d_frame, d_thread;
        quint64 d_generation;
        bool d_suspended, d_closing;
    };
}
#endif

#ifndef MICRUNNER_H
#define MICRUNNER_H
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

#include <QProcess>
#include <LeanDap/DapDebuggerBase.h>

namespace Mic
{
    class Project2;
    class Debugger;
    
    class Runner : public QObject
    {
        Q_OBJECT
    public:
        enum Target { X86, RV32 };
        Runner(Debugger* debugger, QObject* parent = 0);
        
        bool start(Project2* project, Target target, bool debug, bool stopAtEntry);
        bool active() const { return d_active; }
        bool suspended() const;
        bool canPause() const { return d_active && (d_debug || d_target == RV32); }
        bool canSendInput() const { return d_active && d_target == RV32; }
        bool sendText(const QString& text);
        
    public slots:
        void stop();
        void pause();
        void resume();
        
    signals:
        void output(const QString& text, bool error);
        void finished(int code, QProcess::ExitStatus status);
        
    private slots:
        void onOutput();
        void onErrorOutput();
        void onProcessFinished(int code, QProcess::ExitStatus status);
        void onProcessError(QProcess::ProcessError error);
        void onVmOutput(const QString& text);
        void onVmError(const QString& text);
        void onVmStopped(const QString& reason, const QString& text);
        void onVmFinished(int code);
        void onDebugEvent(const Dap::DebuggerEvent& event);
  
    protected:
        void finish(int code, QProcess::ExitStatus status);
      
    private:
        Debugger* d_debugger;
        QProcess d_process;
        Target d_target;
        bool d_debug, d_active, d_suspended;
    };
}
#endif

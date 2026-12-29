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

#include "MicRunner.h"
#include "MicDebugger.h"
#include "MicProject2.h"
#include <MicronEngine/Runner.h>
#include <QDir>
#include <QFileInfo>
using namespace Mic;

Runner::Runner(Debugger* debugger, QObject* parent): QObject(parent), d_debugger(debugger),
    d_target(RV32), d_debug(false), d_active(false), d_suspended(false)
{
    connect(&d_process,SIGNAL(readyReadStandardOutput()),this,SLOT(onOutput()));
    connect(&d_process,SIGNAL(readyReadStandardError()),this,SLOT(onErrorOutput()));
    connect(&d_process,SIGNAL(finished(int,QProcess::ExitStatus)),this,SLOT(onProcessFinished(int,QProcess::ExitStatus)));
    connect(&d_process,SIGNAL(error(QProcess::ProcessError)),this,SLOT(onProcessError(QProcess::ProcessError)));

    connect(debugger->vm(),SIGNAL(output(QString)),this,SLOT(onVmOutput(QString)));
    connect(debugger->vm(),SIGNAL(error(QString)),this,SLOT(onVmError(QString)));
    connect(debugger->vm(),SIGNAL(stopped(QString,QString)),this,SLOT(onVmStopped(QString,QString)));
    connect(debugger->vm(),SIGNAL(finished(int)),this,SLOT(onVmFinished(int)));
    connect(debugger,SIGNAL(event(Dap::DebuggerEvent)),this,SLOT(onDebugEvent(Dap::DebuggerEvent)));
}

bool Runner::suspended() const
{
    return d_active && (d_debug ? d_debugger->suspended() : d_suspended);
}

bool Runner::sendText(const QString& text)
{
    if( !canSendInput() )
        return false;
    if( text.size() > 128 )
    {
        emit output(tr("Send at most 128 characters at a time\n"),true);
        return false;
    }

    static const quint8 letters[] = {0x1c,0x32,0x21,0x23,0x24,0x2b,0x34,0x33,0x43,0x3b,0x42,0x4b,0x3a,
        0x31,0x44,0x4d,0x15,0x2d,0x1b,0x2c,0x3c,0x2a,0x1d,0x22,0x35,0x1a};
    static const QByteArray plain("`1234567890-=[]\\;',./");
    static const QByteArray shifted("~!@#$%^&*()_+{}|:\"<>?");
    static const quint8 codes[] = {0x0e,0x16,0x1e,0x26,0x25,0x2e,0x36,0x3d,0x3e,0x46,0x45,
        0x4e,0x55,0x54,0x5b,0x5d,0x4c,0x52,0x41,0x49,0x4a};
    QByteArray bytes;
    for( int i = 0; i < text.size(); i++ )
    {
        const ushort ch = text[i].unicode();
        int code = 0;
        bool shift = false;
        if( ch >= 'a' && ch <= 'z' )
            code = letters[ch - 'a'];
        else if( ch >= 'A' && ch <= 'Z' )
        {
            code = letters[ch - 'A'];
            shift = true;
        }else if( ch < 128 )
        {
            int pos = plain.indexOf(char(ch));
            if( pos < 0 )
            {
                pos = shifted.indexOf(char(ch));
                shift = pos >= 0;
            }
            if( pos >= 0 )
                code = codes[pos];
            else
                switch( ch )
                {
                case ' ': code = 0x29; break;
                case '\t': code = 0x0d; break;
                case '\r':
                case '\n': code = 0x5a; break;
                case '\b': code = 0x66; break;
                case 27: code = 0x76; break;
                }
        }
        if( code == 0 )
        {
            emit output(tr("Input supports ASCII text, Tab, Enter, Backspace and Escape\n"),true);
            return false;
        }
        if( shift )
            bytes.append(char(0x12));
        bytes.append(char(code));
        bytes.append(char(0xf0));
        bytes.append(char(code));
        if( shift )
        {
            bytes.append(char(0xf0));
            bytes.append(char(0x12));
        }
    }
    for( int i = 0; i < bytes.size(); i++ )
        emit d_debugger->vm()->keySent(quint8(bytes[i]));
    return true;
}

bool Runner::start(Project2* project, Target target, bool debug, bool stopAtEntry)
{
    if( d_active )
        return false;

    const QString name = project->getProjectPath().isEmpty() ? QString("a.out") : QFileInfo(project->getProjectPath()).baseName();
    const QString image = QDir(project->getBuildDir(true)).absoluteFilePath(name);
    QFileInfo info(image);
    if( !info.isFile() || (target == X86 && !info.isExecutable()) )
    {
        emit output("There is no application to run\n",true);
        return false;
    }

    const QString arguments = project->resolve(QString::fromUtf8(project->getArgs()));
    const QString workingDir = QDir(QFileInfo(project->getProjectPath()).absolutePath()).
            absoluteFilePath(project->getWorkingDir(true));
    d_target = target;
    d_debug = debug;
    d_active = true;
    d_suspended = false;
    QString error;
    bool ok = true;
    if( target == RV32 )
    {
        if( debug )
            ok = d_debugger->openVm(image,arguments,workingDir,true);
        else if( d_debugger->vm()->prepare(image,arguments,workingDir,false,&error) )
            d_debugger->vm()->run();
        else
            ok = false;
    }else
    {
        QStringList args;
        ok = Meng::Options::splitArguments(arguments,&args,&error);
        if( ok && debug )
        {
            QString entryPoint;
            Declaration* entry = project->findModule(project->getMain().first);
            const DeclList order = project->getDependencyOrder();
            if( !entry && !order.isEmpty() )
                entry = order.last();
            if( entry )
                entryPoint = entry->data.value<ModuleData>().source + ":1";
            ok = d_debugger->openGdb(image,args,stopAtEntry,entryPoint);
        }else if( ok )
        {
            d_process.setWorkingDirectory(workingDir);
            d_process.start(image,args);
        }
    }

    if( !ok )
    {
        d_active = false;
        if( !error.isEmpty() )
            emit output(error + '\n',true);
    }
    return ok;
}

void Runner::stop()
{
    if( !d_active )
        return;

    if( d_target == RV32 )
        d_debugger->vm()->stop();
    else if( d_debug )
    {
        d_debugger->close();
        finish(0,QProcess::NormalExit);
    }else
        d_process.kill();
}

void Runner::pause()
{
    if( d_debug )
        d_debugger->pause();
    else if( d_target == RV32 )
        d_debugger->vm()->pause();
}

void Runner::resume()
{
    d_suspended = false;
    if( d_debug )
        d_debugger->resume();
    else if( d_target == RV32 )
        d_debugger->vm()->resume();
}

void Runner::finish(int code, QProcess::ExitStatus status)
{
    if( !d_active )
        return;

    d_active = false;
    d_suspended = false;
    if( d_debug )
        d_debugger->close();

    emit finished(code,status);
}
void Runner::onOutput()
{
    emit output(QString::fromLocal8Bit(d_process.readAllStandardOutput()),false);
}

void Runner::onErrorOutput()
{
    emit output(QString::fromLocal8Bit(d_process.readAllStandardError()),true);
}

void Runner::onProcessFinished(int code, QProcess::ExitStatus status)
{
    onOutput();
    onErrorOutput();
    finish(code,status);
}

void Runner::onProcessError(QProcess::ProcessError error)
{
    emit output(d_process.errorString() + '\n',true);
    if( error == QProcess::FailedToStart )
        finish(1,QProcess::CrashExit);
}

void Runner::onVmOutput(const QString& text)
{
    emit output(text,false);
}

void Runner::onVmError(const QString& text)
{
    emit output(text + '\n',true);
}

void Runner::onVmStopped(const QString&, const QString&)
{
    d_suspended = true;
}

void Runner::onVmFinished(int code)
{
    if( d_target == RV32 )
        finish(code,QProcess::NormalExit);
}

void Runner::onDebugEvent(const Dap::DebuggerEvent& event)
{
    if( !d_active || !d_debug )
        return;

    if( event.kind == Dap::DebuggerEvent::Exited )
        finish(event.reason.toInt(),QProcess::NormalExit);
    else if( event.kind == Dap::DebuggerEvent::Finished )
        finish(0,QProcess::NormalExit);
}

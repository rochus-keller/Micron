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

#include "MicDebugger.h"
#include <LeanDap/DapDebuggerInt.h>
#include <MicronEngine/VmDebugger.h>
#include <MicronEngine/Runner.h>
#include <QDockWidget>
#include <QMainWindow>
#include <QTreeWidget>
#include <QHeaderView>
#include <QInputDialog>
#include <QLineEdit>
#include <QTimer>
#include <climits>
using namespace Mic;

enum { Reference = Qt::UserRole, ParentReference, Offset, Loaded, Writable };

Debugger::Debugger(QMainWindow* parent): QObject(parent), d_window(parent), d_active(0),
    d_gdb(new Dap::DebuggerInt(this)), d_runner(new Meng::Runner(this)),
    d_vm(new Dbg::VmDebugger(d_runner,this)), d_stackView(0),
    d_variablesView(0), d_frame(-1), d_thread(1), d_generation(0),
    d_suspended(false), d_closing(false)
{
    select(d_gdb);
}

Debugger::~Debugger()
{
    d_closing = true;
    disconnect(d_active,0,this,0);
    d_active->close();
}

bool Debugger::isVm() const
{
    return d_active == d_vm;
}

bool Debugger::canRestart() const
{
    return d_active->capabilities().value("supportsRestartRequest").toBool();
}

void Debugger::select(Dap::DebuggerBase* provider)
{
    if( d_active )
    {
        disconnect(d_active,0,this,0);
        d_active->close();
    }

    d_active = provider;
    d_suspended = false;
    clear();

    connect(d_active,SIGNAL(sigEvent(Dap::DebuggerEvent)),this,SLOT(onEvent(Dap::DebuggerEvent)));
    connect(d_active,SIGNAL(sigError(QString)),this,SIGNAL(error(QString)));
    connect(d_active,SIGNAL(sigLog(QString)),this,SIGNAL(log(QString)));
}

bool Debugger::openGdb(const QString& program, const QStringList& args, bool stopAtEntry,
                      const QString& entryPoint)
{
    select(d_gdb);
    return d_gdb->open(program,args,stopAtEntry,entryPoint);
}

bool Debugger::openVm(const QString& image, const QString& arguments, const QString& workingDir, bool stopAtEntry)
{
    select(d_vm);
    return d_vm->open(image,arguments,workingDir,stopAtEntry);
}

void Debugger::close()
{
    if( d_closing )
        return;

    d_closing = true;
    d_active->close();
    d_closing = false;
    d_suspended = false;
    clear();
}

void Debugger::clear()
{
    ++d_generation;
    d_stack.clear();
    d_frame = -1;
    if( d_stackView )
        d_stackView->clear();
    if( d_variablesView )
        d_variablesView->clear();
    emit clearMarkers();
}

void Debugger::createStack()
{
    QDockWidget* dock = new QDockWidget(tr("Stack"),d_window);
    dock->setObjectName("Stack");
    dock->hide();
    dock->setAllowedAreas(Qt::AllDockWidgetAreas);
    dock->setFeatures(QDockWidget::DockWidgetMovable | QDockWidget::DockWidgetClosable);
    d_stackView = new QTreeWidget(dock);
    d_stackView->setHeaderHidden(true);
    d_stackView->setAlternatingRowColors(true);
    d_stackView->setColumnCount(4);
    for( int i = 0; i < 3; i++ )
        d_stackView->header()->setSectionResizeMode(i,QHeaderView::ResizeToContents);
    d_stackView->header()->setSectionResizeMode(3,QHeaderView::Stretch);
    dock->setWidget(d_stackView);
    d_window->addDockWidget(Qt::RightDockWidgetArea,dock);
    connect(d_stackView,SIGNAL(currentItemChanged(QTreeWidgetItem*,QTreeWidgetItem*)),
            this,SLOT(onStackSelected(QTreeWidgetItem*,QTreeWidgetItem*)));
}

void Debugger::createVariables()
{
    QDockWidget* dock = new QDockWidget(tr("Variables"),d_window);
    dock->setObjectName("Locals");
    dock->hide();
    dock->setAllowedAreas(Qt::AllDockWidgetAreas);
    dock->setFeatures(QDockWidget::DockWidgetMovable | QDockWidget::DockWidgetClosable);
    d_variablesView = new QTreeWidget(dock);
    d_variablesView->setHeaderHidden(true);
    d_variablesView->setAlternatingRowColors(true);
    d_variablesView->setColumnCount(2);
    d_variablesView->header()->setSectionResizeMode(0,QHeaderView::ResizeToContents);
    d_variablesView->header()->setSectionResizeMode(1,QHeaderView::Stretch);
    dock->setWidget(d_variablesView);
    d_window->addDockWidget(Qt::RightDockWidgetArea,dock);
    connect(d_variablesView,SIGNAL(itemExpanded(QTreeWidgetItem*)),this,SLOT(onExpanded(QTreeWidgetItem*)));
    connect(d_variablesView,SIGNAL(itemDoubleClicked(QTreeWidgetItem*,int)),
            this,SLOT(onValue(QTreeWidgetItem*,int)));
}

void Debugger::prepare()
{
    d_suspended = false;
    clear();
}

void Debugger::control(bool success)
{
    if( !success )
    {
        d_suspended = true;
        QTimer::singleShot(0,this,SLOT(refresh()));
        emit error(tr("The debugger could not execute the request."));
    }
}

void Debugger::resume()
{
    prepare();
    control(d_active->resume());
}

void Debugger::stepIn()
{
    prepare();
    control(d_active->stepIn(d_thread));
}

void Debugger::stepOver()
{
    prepare();
    control(d_active->stepOver(d_thread));
}

void Debugger::stepOut()
{
    prepare();
    control(d_active->stepOut(d_thread));
}

void Debugger::pause()
{
    control(d_active->suspend());
}

void Debugger::restart()
{
    prepare();
    control(d_active->restart());
}

void Debugger::onEvent(const Dap::DebuggerEvent& value)
{
    if( d_closing || sender() != d_active )
        return;

    d_thread = value.threadId;
    if( value.kind == Dap::DebuggerEvent::Stopped )
    {
        clear();
        d_suspended = true;
        QTimer::singleShot(0,this,SLOT(refresh()));
    }else
    {
        d_suspended = false;
        clear();
    }

    emit event(value);
}

void Debugger::refresh()
{
    if( !d_suspended || !d_stackView || !d_variablesView )
        return;

    const quint64 generation = d_generation;
    const QList<Dap::Frame> stack = d_active->getStack(d_thread);
    if( generation != d_generation )
        return;

    d_stack = stack;
    const bool blocked = d_stackView->blockSignals(true);
    d_stackView->clear();
    for( int i = 0; i < d_stack.size(); i++ )
    {
        const Dap::Frame& frame = d_stack[i];
        QTreeWidgetItem* item = new QTreeWidgetItem(d_stackView);
        item->setData(0,Qt::UserRole,i);
        item->setText(0,QString::number(i));
        item->setText(1,frame.function);
        item->setText(2,QString::number(frame.line));
        item->setText(3,frame.file);
        item->setToolTip(3,frame.file);
    }
    d_stackView->setCurrentItem(d_stackView->topLevelItem(0));
    d_stackView->blockSignals(blocked);
    d_stackView->parentWidget()->show();

    if( !d_stack.isEmpty() )
        selectFrame(0);
}

void Debugger::onStackSelected(QTreeWidgetItem* item, QTreeWidgetItem*)
{
    if( item && d_suspended )
        selectFrame(item->data(0,Qt::UserRole).toInt());
}

void Debugger::selectFrame(int index)
{
    if( index < 0 || index >= d_stack.size() )
        return;

    d_frame = index;
    const quint64 generation = ++d_generation;
    d_variablesView->clear();
    emit clearMarkers();
    const Dap::Frame frame = d_stack[index];
    if( !frame.file.isEmpty() && frame.line > 0 )
        emit source(frame.file,frame.line);
    const QList<Dap::Scope> scopes = d_active->getScopes(frame.id);
    if( generation != d_generation )
        return;

    QTreeWidgetItem* locals = 0;
    foreach( const Dap::Scope& scope, scopes )
    {
        QTreeWidgetItem* item = new QTreeWidgetItem(d_variablesView);
        item->setText(0,scope.name);
        item->setData(0,Reference,scope.variablesReference);
        if( scope.variablesReference > 0 )
            item->setChildIndicatorPolicy(QTreeWidgetItem::ShowIndicator);
        if( scope.presentationHint == "locals" || scope.name == "Locals" )
            locals = item;
    }

    d_variablesView->parentWidget()->show();
    if( locals )
        locals->setExpanded(true);
}

void Debugger::append(QTreeWidgetItem* parent, const QList<Dap::Variable>& values, int reference, int offset)
{
    foreach( const Dap::Variable& value, values )
    {
        QTreeWidgetItem* item = new QTreeWidgetItem(parent);
        item->setText(0,value.name);
        item->setText(1,value.value);
        item->setToolTip(1,value.type + (value.memoryReference.isEmpty() ? QString() : " @ " + value.memoryReference));
        item->setData(0,Reference,value.variablesReference);
        item->setData(0,ParentReference,reference);
        item->setData(0,Writable,!value.readOnly && d_active->capabilities().value("supportsSetVariable").toBool());
        if( value.variablesReference > 0 )
            item->setChildIndicatorPolicy(QTreeWidgetItem::ShowIndicator);
    }

    if( isVm() && values.size() == 100 && offset <= INT_MAX - 100 )
    {
        QTreeWidgetItem* more = new QTreeWidgetItem(parent);
        more->setText(0,tr("More..."));
        more->setData(0,Reference,reference);
        more->setData(0,Offset,offset + 100);
        more->setChildIndicatorPolicy(QTreeWidgetItem::ShowIndicator);
    }
}

void Debugger::onExpanded(QTreeWidgetItem* item)
{
    if( !d_suspended || d_frame < 0 || item->data(0,Loaded).toBool() )
        return;

    const int reference = item->data(0,Reference).toInt();
    const int offset = item->data(0,Offset).toInt();
    if( !reference )
        return;

    const quint64 generation = d_generation;
    const QList<Dap::Variable> values = d_active->getVariables(d_stack[d_frame].id,reference,
                                                             offset,isVm() ? 100 : 0);
    if( generation != d_generation )
        return;

    if( offset )
    {
        QTreeWidgetItem* parent = item->parent();
        delete item;
        append(parent,values,reference,offset);
    }else
    {
        item->setData(0,Loaded,true);
        append(item,values,reference,0);
        if( values.isEmpty() )
            item->setChildIndicatorPolicy(QTreeWidgetItem::DontShowIndicatorWhenChildless);
    }
}

void Debugger::onValue(QTreeWidgetItem* item, int column)
{
    if( !d_suspended || column != 1 || !item->data(0,Writable).toBool() )
        return;

    const quint64 generation = d_generation;
    const QString name = item->text(0);
    const int reference = item->data(0,ParentReference).toInt();
    bool ok = false;
    const QString value = QInputDialog::getText(d_window,tr("Set variable"),name,
                                               QLineEdit::Normal,item->text(1),&ok);
    if( !ok || generation != d_generation )
        return;

    QString message;
    if( !d_active->setVariable(reference,name,value,&message) )
        emit error(message);
    else
    {
        ++d_generation;
        d_variablesView->clear();
        QTimer::singleShot(0,this,SLOT(refresh()));
    }
}

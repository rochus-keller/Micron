/*
* Copyright 2025 Rochus Keller <mailto:me@rochus-keller.ch>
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

#include "MilVmCode.h"
#include "MilValidator.h"
#include <QtDebug>
using namespace Mil;
using namespace Vm;

static QByteArray escapeIdent(const QByteArray& part)
{
    const char* hex = "0123456789ABCDEF";
    QByteArray name;
    for( int i = 0; i < part.size(); i++ )
    {
        const unsigned char c = part.at(i);
        if( (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z') ||
            (c >= '0' && c <= '9') || c == '_' )
            name += c;
        else
        {
            name += '$';
            name += hex[c >> 4];
            name += hex[c & 0x0f];
        }
    }
    return name;
}

static QByteArray interfaceThunkName(Type* iface, Type* cls, Declaration* method)
{
    Declaration* ifaceDecl = iface ? iface->decl : 0;
    Declaration* clsDecl = cls ? cls->decl : 0;
    QByteArray name;

    if( ifaceDecl && ifaceDecl->getModule() )
        name = escapeIdent(ifaceDecl->getModule()->name);
    else
        name = "Interface";
    name += "$";
    name += escapeIdent(ifaceDecl ? ifaceDecl->name : QByteArray("Interface"));
    name += "$";
    if( clsDecl && clsDecl->getModule() )
        name += escapeIdent(clsDecl->getModule()->name);
    else
        name += "Module";
    name += "$";
    name += escapeIdent(clsDecl ? clsDecl->name : QByteArray("Object"));
    name += "$";
    name += escapeIdent(method->name);
    name += "$thunk";
    return name;
}

static Declaration* createInterfaceThunk(AstModel* mdl, Declaration* module, Type* iface,
                                         Type* cls, Declaration* method)
{
    if( module == 0 || method == 0 )
        return 0;

    const QByteArray name = interfaceThunkName(iface, cls, method);
    Declaration* sub = module->subs;
    while( sub && sub->name != name )
        sub = sub->next;
    if( sub )
    {
        if( sub->kind != Declaration::Procedure || sub->typebound || !sub->body )
            return 0;
        sub->public_ = true;
        sub->validated = true;
        return sub;
    }

    const DeclList params = method->getParams();
    if( params.isEmpty() )
        return 0;

    Declaration* thunk = new Declaration();
    thunk->kind = Declaration::Procedure;
    thunk->name = name;
    thunk->outer = module;
    thunk->public_ = true;
    if( method->getType() )
        thunk->setType(method->getType());

    for( int i = 0; i < params.size(); i++ )
    {
        Declaration* param = new Declaration();
        *param = *params[i];
        param->outer = thunk;
        param->next = 0;
        param->ownstype = false;
        param->typebound = false;
        thunk->appendSub(param);
    }

    Statement* callStat = new Statement();
    callStat->kind = (IL_op)Statement::ExprStat;
    callStat->pos = method->pos;
    Expression* exprs = 0;
    Expression* last = 0;
    for( int i = 0; i < params.size(); i++ )
    {
        Expression* arg = new Expression();
        arg->kind = IL_ldarg;
        arg->id = i;
        arg->pos = method->pos;
        arg->setType(params[i]->getType());
        if( last )
            last->next = arg;
        else
            exprs = arg;
        last = arg;
    }
    Expression* call = new Expression();
    call->kind = IL_callvirt;
    call->d = method;
    call->pos = method->pos;
    if( method->getType() )
        call->setType(method->getType());
    if( last )
        last->next = call;
    else
        exprs = call;
    callStat->e = exprs;

    Statement* ret = new Statement();
    ret->kind = IL_ret;
    ret->pos = method->pos;
    callStat->next = ret;
    thunk->body = callStat;

    Validator validator(mdl);
    if( !validator.validateProc(module, thunk) )
    {
        qCritical() << "cannot validate interface thunk" << name;
        foreach( const Validator::Error& error, validator.errors )
            qCritical() << error.where << error.pc << error.msg;
        delete thunk;
        return 0;
    }
    thunk->validated = true;
    module->appendSub(thunk);
    return thunk;
}

const char* Code::op_names[] = {
    "<invalid>",
    #define OPDEF(op, x) #op
    #include "MilVmOps.h"
    #undef OPDEF
};

static const int op_args[] = {
    0,
    #define OPDEF(op, n) n
    #include "MilVmOps.h"
    #undef OPDEF
};

Code::Code(AstModel* mdl, quint8 pointerWidth, quint8 stackAlignment):
    mdl(mdl),pointerWidth(pointerWidth), stackAlignment(stackAlignment), lastLine(0), generateLines(false)
{

}

Code::~Code()
{
    for( int i = 0; i < procs.size(); i++ )
        delete procs[i];
    for( int i = 0; i < vtables.size(); i++ )
        delete vtables[i];
}

void Code::addExternal(const char* module, const char* name, quint32 id)
{
    externals[module].insert(name, id);
}

bool Code::compile(Declaration* procOrModule)
{
    Q_ASSERT(procOrModule &&
             (procOrModule->kind == Declaration::Procedure ||
              procOrModule->kind == Declaration::Module));

    Declaration* module = procOrModule->getModule();
    Q_ASSERT(module);
    if( !module->validated )
        return false;

    const bool res = translateModule(module);
    if(res)
    {
        foreach(Vtable* vt, vtables )
	{
	    if( vt->type && vt->type->getBaseObject() && vt->parent == 0 )
		qWarning() << "Vm::Code::compile: missing vt->parent, check compilation order";
            downcopy(vt);
	}
    }
    return res;

}

bool Code::compileProc(Declaration *proc)
{
    return translateProcDecl(proc);
}

void Code::createVtables(Declaration* module)
{
    Declaration* sub = module->subs;
    while(sub)
    {
        if( sub->kind == Declaration::TypeDecl && sub->getType() &&
                (sub->getType()->kind == Type::Object || (sub->getType()->typebound && sub->getType()->kind == Type::Struct)) &&
                findVtable(sub->getType()) == -1 )
        {
            Vtable* vt = new Vtable();
            vtables.push_back(vt);
            vt->type = sub->getType();
            if( sub->getType()->getType() )
            {
                const int i = findVtable(deref(sub->getType()->getType()));
                if( i != -1 )
                    vt->parent = vtables[i];
            }
            vt->methods.resize(vt->type->getMethodTable().size());
        }
        sub = sub->next;
    }
}

bool Code::translateModule(Declaration* module)
{
    Q_ASSERT(module && module->kind == Declaration::Module);

    if( translatedModules.contains(module) )
        return true; // the module was already translated

    translatedModules.insert(module);

    Declaration* sub = module->subs;
    while(sub)
    {
        // make sure all vtables of the imported modules exist
        if( sub->kind == Declaration::Import && sub->imported )
            translateModule(sub->imported);
        sub = sub->next;
    }

    createVtables(module);

    // look for the init procedure or synthesize one
    Declaration* init = module->findInitProc();
    if(init == 0)
    {
        // no init proc was found, so we synthesize a minimal one
        Procedure* cur = new Procedure();
        procs.push_back(cur);
        cur->decl = module; // synthetic begin$ points to the module instead of the proc decl
        if( !renderImportCalls(*cur, procs.size()-1) )
            return false;
    }else if( !translateProcDecl(init) )
        return false;
    return true;
}

bool Code::translateProcDecl(Declaration* proc)
{
    if( proc == 0 )
        return false;
    if( translatedProcs.contains(proc) )
        return true; // the proc was already translated
    translatedProcs.insert(proc);
    if( proc->forward )
        return translateProcDecl(proc->forwardTo);

    Q_ASSERT( proc->kind == Declaration::Procedure );

    Procedure* cur = new Procedure();
    procs.push_back(cur);
    cur->decl = proc;

    if( proc->entryPoint && !renderImportCalls(*cur, procs.size()-1) )
        // add a prefix which calls imports if not already called
        // only check for entryPoint here becode the synthetic begin$ were already handled in translateModule
        return false;
    if( proc->typebound )
    {
        Type* cls = proc->outer->getType();
        Q_ASSERT(cls);
        if( cls->kind == Type::Object || (cls->typebound && cls->kind == Type::Struct) )
        {
            int vtidx = findVtable(cls);
            if( vtidx == -1 )
            {
                // a generic instance can call methods of its importer before the importer was translated
                createVtables(cls->decl->getModule());
                vtidx = findVtable(cls);
            }
            Q_ASSERT(vtidx != -1);
            vtables[vtidx]->methods[proc->getPd()->slot] = cur;
            if(proc->override_)
            {
                // go up the inheritance chain and assure all super methods are translated
                Type* super = deref(proc->outer->getType()->getType());
                Q_ASSERT(super && super->kind == Type::Object);
                Declaration* baseproc = super->findSubByName(proc->name, true);
                if( baseproc )
                {
                    Q_ASSERT(proc->getPd()->slot == baseproc->getPd()->slot );
                    translateProcDecl(baseproc);
                }
            }
        }
    }
    return translateProcSlot(*cur);
}

bool Code::translateProcSlot(Procedure& proc)
{
    Q_ASSERT( proc.decl && proc.decl->kind == Declaration::Procedure );
    const DeclList locals = proc.decl->getLocals();
    if( !locals.isEmpty() )
    {
        proc.localsSize = locals.last()->off + locals.last()->getType()->getByteSize(pointerWidth);
        proc.locals.resize(locals.size());
        for( int i = 0; i < locals.size(); i++ )
        {
            Declaration* d = locals[i];
            Type* t = d->getType()->deref();
            proc.locals[i].first = d->off;
            if( t->objectInit || t->objectInit )
            {
                proc.locals[i].second.type = t;
                const int len = t->getByteSize(pointerWidth);
                proc.locals[i].second.mem.resize(len);
                if( !initMemory((char*)proc.locals[i].second.mem.data(), t,true) )
                    return false;
            }
        }
    }
    const DeclList params = proc.decl->getParams();
    if( !params.isEmpty() )
        // this always includes SELF
        proc.argsSize = stackAligned(params.last()->off + params.last()->getType()->getByteSize(pointerWidth));
    if( proc.decl->getType() )
        proc.returnSize = stackAligned(proc.decl->getType()->getByteSize(pointerWidth));
    Type* returnType = proc.decl->getType();
    const bool hasFinally = !proc.decl->forward && proc.decl->pd && proc.decl->pd->finally;
    quint32 returnOffset = 0;
    if( hasFinally && returnType )
    {
        returnType = deref(returnType);
        returnOffset = proc.localsSize + AstModel::padding(proc.localsSize, returnType->getAlignment(pointerWidth));
        proc.localsSize = returnOffset + returnType->getByteSize(pointerWidth);
    }
    quint32 unwindOffset = 0;
    quint32 exceptionOffset = 0;
    if( hasFinally )
    {
        const quint32 intAlign = mdl->getBasicType(Type::INT32)->getAlignment(pointerWidth);
        unwindOffset = proc.localsSize + AstModel::padding(proc.localsSize, intAlign);
        proc.localsSize = unwindOffset + 4;
        exceptionOffset = proc.localsSize + AstModel::padding(proc.localsSize, pointerWidth);
        proc.localsSize = exceptionOffset + pointerWidth;
        proc.finallyRecordOffset = proc.localsSize + AstModel::padding(proc.localsSize, pointerWidth);
        proc.localsSize = proc.finallyRecordOffset + 4 * pointerWidth;
        proc.finallyPc = -1;
        proc.unwindOffset = unwindOffset;
        proc.exceptionOffset = exceptionOffset;
    }
    if( proc.decl->extern_ || proc.decl->foreign_ )
    {
        if(proc.decl->typebound)
        {
            qCritical() << "typebound external implementations not yet supported" << proc.decl->toPath();
            return false;
        }
        Declaration* module = proc.decl->getModule();

        const int id = externals.value(module->name.constData()).value(proc.decl->name.constData(), -1);
        if( id < 0 )
        {
            qCritical() << "cannot find external implementation for" << proc.decl->toPath();
            return false;
        }else
        {
            proc.external = true;
            proc.id = id;
        }
        return true;
    }else
    {
        Statement* s = proc.decl->body;
        ctxStack.push_back(Context());
        Context& ctx = ctxStack.back();
        ctx.curProc = &proc;
        ctx.hasFinally = hasFinally;
        ctx.returnOffset = returnOffset;
        ctx.unwindOffset = unwindOffset;
        ctx.exceptionOffset = exceptionOffset;
        if( hasFinally )
        {
            emitOp(proc, LL_ldc_i4_0);
            emitOp(proc, LL_stloc_i4, unwindOffset);
            emitOp(proc, LL_ldnull);
            emitOp(proc, LL_stloc_p, exceptionOffset);
        }
        const bool res = translateStatSeq(proc, s);

        if( ctx.hasFinally )
        {
            proc.finallyPc = proc.ops.size();
            ctx.labels << Where("$finally", proc.finallyPc);
            if( !patchGotos(proc, ctx) )
                return false;
            ctx.gotos.clear();
            ctx.labels.clear();

            Statement* finally = proc.decl->pd->finally;
            const bool finallyRes = translateStatSeq(proc, finally);
            if( !patchGotos(proc, ctx) )
                return false;
            emitOp(proc, LL_ldloc_i4, ctx.unwindOffset);
            const int skipRaise = emitOp(proc, LL_brfalse_i4);
            emitOp(proc, LL_ldloc_p, ctx.exceptionOffset);
            emitOp(proc, LL_raise);
            branch_here(proc, skipRaise);
            if( returnType )
            {
                emitLocalLoad(proc, returnType, ctx.returnOffset);
                emitOp(proc, LL_ret, returnType->getByteSize(pointerWidth));
            }else
                emitOp(proc, LL_ret_void);
            ctxStack.pop_back();
            return res && finallyRes;
        }
        if( !patchGotos(proc, ctx) )
            return false;
        ctxStack.pop_back();
        return res;
    }
}

bool Code::patchGotos(Procedure& proc, Context& ctx)
{
    foreach( const Where& pos, ctx.gotos )
    {
        const int label = ctx.findLabel(pos.name);
        if( label == -1 )
        {
            qCritical() << "cannot find label" << pos.name;
            return false;
        }
        if( ctx.labels[label].pc < pos.pc)
        {
            proc.ops[pos.pc].minus = true;
            proc.ops[pos.pc].val = pos.pc + 1 - ctx.labels[label].pc;
        }else
            proc.ops[pos.pc].val = ctx.labels[label].pc - pos.pc - 1;
    }
    return true;
}

void Code::emitLocalLoad(Procedure& proc, Type* type, quint32 off)
{
    Type* t = deref(type);
    switch(t->kind)
    {
    case Type::INT8:
        emitOp(proc, LL_ldloc_i1, off);
        break;
    case Type::INT16:
        emitOp(proc, LL_ldloc_i2, off);
        break;
    case Type::INT32:
        emitOp(proc, LL_ldloc_i4, off);
        break;
    case Type::INT64:
        emitOp(proc, LL_ldloc_i8, off);
        break;
    case Type::UINT8:
    case Type::BOOL:
    case Type::CHAR:
        emitOp(proc, LL_ldloc_u1, off);
        break;
    case Type::UINT16:
        emitOp(proc, LL_ldloc_u2, off);
        break;
    case Type::UINT32:
        emitOp(proc, LL_ldloc_u4, off);
        break;
    case Type::UINT64:
        emitOp(proc, LL_ldloc_u8, off);
        break;
    case Type::FLOAT32:
        emitOp(proc, LL_ldloc_r4, off);
        break;
    case Type::FLOAT64:
        emitOp(proc, LL_ldloc_r8, off);
        break;
    case Type::Pointer:
    case Type::Proc:
        emitOp(proc, t->typebound ? LL_ldloc_pp : LL_ldloc_p, off);
        break;
    case Type::Interface:
        emitOp(proc, LL_ldloc_pp, off);
        break;
    case Type::Struct:
    case Type::Union:
    case Type::Object:
    case Type::Array:
        emitOp(proc, LL_ldloc_vt, off);
        emitOp(proc, LL_vt_size, t->getByteSize(pointerWidth));
        break;
    default:
        Q_ASSERT(false);
        break;
    }
}

void Code::emitLocalStore(Procedure& proc, Type* type, quint32 off)
{
    Type* t = deref(type);
    switch(t->kind)
    {
    case Type::INT8:
    case Type::UINT8:
    case Type::BOOL:
    case Type::CHAR:
        emitOp(proc, LL_stloc_i1, off);
        break;
    case Type::INT16:
    case Type::UINT16:
        emitOp(proc, LL_stloc_i2, off);
        break;
    case Type::INT32:
    case Type::UINT32:
        emitOp(proc, LL_stloc_i4, off);
        break;
    case Type::UINT64:
    case Type::INT64:
        emitOp(proc, LL_stloc_i8, off);
        break;
    case Type::FLOAT32:
        emitOp(proc, LL_stloc_r4, off);
        break;
    case Type::FLOAT64:
        emitOp(proc, LL_stloc_r8, off);
        break;
    case Type::Pointer:
    case Type::Proc:
        emitOp(proc, t->typebound ? LL_stloc_pp : LL_stloc_p, off);
        break;
    case Type::Interface:
        emitOp(proc, LL_stloc_pp, off);
        break;
    case Type::Struct:
    case Type::Union:
    case Type::Object:
    case Type::Array:
        emitOp(proc, LL_stloc_vt, off);
        emitOp(proc, LL_vt_size, t->getByteSize(pointerWidth));
        break;
    default:
        Q_ASSERT(false);
        break;
    }
}

bool Code::translateStat(Procedure &proc, Statement *& s)
{
    if( s == 0 )
        return true;
    handleLines(proc, s);
    switch(s->kind)
    {
    case IL_starg:
    case IL_starg_s:
        {
            Q_ASSERT(ctxStack.back().curProc);
            DeclList params = ctxStack.back().curProc->decl->getParams();
            Q_ASSERT(s->id < params.size());
            Type* t = deref(params[s->id]->getType());
            switch(t->kind)
            {
            case Type::INT8:
            case Type::UINT8:
            case Type::BOOL:
            case Type::CHAR:
                emitOp(proc, LL_starg_i1,params[s->id]->off);
                break;
            case Type::INT16:
            case Type::UINT16:
                emitOp(proc, LL_starg_i2,params[s->id]->off);
                break;
            case Type::INT32:
            case Type::UINT32:
                emitOp(proc, LL_starg_i4,params[s->id]->off);
                break;
            case Type::INT64:
            case Type::UINT64:
                emitOp(proc, LL_starg_i8,params[s->id]->off);
                break;
            case Type::FLOAT32:
                emitOp(proc, LL_starg_r4,params[s->id]->off);
                break;
            case Type::FLOAT64:
                emitOp(proc, LL_starg_r8,params[s->id]->off);
                break;
            case Type::Pointer:
            case Type::Proc:
                if(t->typebound)
                    emitOp(proc, LL_starg_pp,params[s->id]->off);
                else
                    emitOp(proc, LL_starg_p,params[s->id]->off);
                break;
            case Type::Interface:
                emitOp(proc, LL_starg_pp,params[s->id]->off);
                break;
            case Type::Struct:
            case Type::Union:
            case Type::Object:
            case Type::Array:
                emitOp(proc, LL_starg_vt,params[s->id]->off);
                emitOp(proc, LL_vt_size,t->getByteSize(pointerWidth));
                break;
            default:
                Q_ASSERT(false);
                break;
            }
        }
        break;
    case IL_stloc:
    case IL_stloc_s:
    case IL_stloc_0:
    case IL_stloc_1:
    case IL_stloc_2:
    case IL_stloc_3:
        {
            Q_ASSERT(ctxStack.back().curProc);
            DeclList locals = ctxStack.back().curProc->decl->getLocals();
            Q_ASSERT(s->id < locals.size());
            emitLocalStore(proc, locals[s->id]->getType(), locals[s->id]->off);
        }
        break;
    case IL_stind:
        emitOp(proc, LL_stind_vt,deref(s->d->getType())->getByteSize(pointerWidth));
        break;
    case IL_stind_i1:
        emitOp(proc, LL_stind_i1);
        break;
    case IL_stind_i2:
        emitOp(proc, LL_stind_i2);
        break;
    case IL_stind_i4:
        emitOp(proc, LL_stind_i4);
        break;
    case IL_stind_i8:
        emitOp(proc, LL_stind_i8);
        break;
    case IL_stind_r4:
        emitOp(proc, LL_stind_r4);
        break;
    case IL_stind_r8:
        emitOp(proc, LL_stind_r8);
        break;
    case IL_stind_ip:
        emitOp(proc, LL_stind_p);
        break;
    case IL_stind_ipp:
        emitOp(proc, LL_stind_vt,2 * pointerWidth);
        break;
    case IL_stelem_ipp:
        emitOp(proc, LL_stelem_vt, 2 * pointerWidth);
        break;
    case IL_stelem:
        emitOp(proc, LL_stelem_vt, deref(s->d->getType())->getByteSize(pointerWidth));
        break;
    case IL_stelem_i1:
        emitOp(proc, LL_stelem_i1);
        break;
    case IL_stelem_i2:
        emitOp(proc, LL_stelem_i2);
        break;
    case IL_stelem_i4:
        emitOp(proc, LL_stelem_i4);
        break;
    case IL_stelem_i8:
        emitOp(proc, LL_stelem_i8);
        break;
    case IL_stelem_r4:
        emitOp(proc, LL_stelem_r4);
        break;
    case IL_stelem_r8:
        emitOp(proc, LL_stelem_r8);
        break;
    case IL_stelem_ip:
        emitOp(proc, LL_stelem_p);
        break;
    case Statement::ExprStat:
        if( !translateStatExpr(proc, s) )
            return false;
        break;
    case IL_stfld:
        switch(deref(s->d->getType())->kind)
        {
        case Type::INT8:
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_stfld_i1,s->d->f.off);
            break;
        case Type::INT16:
        case Type::UINT16:
            emitOp(proc, LL_stfld_i2,s->d->f.off);
            break;
        case Type::INT32:
        case Type::UINT32:
            emitOp(proc, LL_stfld_i4,s->d->f.off);
            break;
        case Type::UINT64:
        case Type::INT64:
            emitOp(proc, LL_stfld_i8,s->d->f.off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_stfld_r4,s->d->f.off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_stfld_r8,s->d->f.off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(deref(s->d->getType())->typebound)
                emitOp(proc, LL_stfld_pp,s->d->f.off);
            else
                emitOp(proc, LL_stfld_p,s->d->f.off);
            break;
        case Type::Interface:
            emitOp(proc, LL_stfld_pp,s->d->f.off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_stfld_vt,s->d->f.off);
            emitOp(proc, LL_vt_size, deref(s->d->getType())->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
        break;
    case IL_stvar:
        switch(deref(s->d->getType())->kind)
        {
        case Type::INT8:
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_stvar_i1,s->d->off);
            break;
        case Type::INT16:
        case Type::UINT16:
            emitOp(proc, LL_stvar_i2,s->d->off);
            break;
        case Type::INT32:
        case Type::UINT32:
            emitOp(proc, LL_stvar_i4,s->d->off);
            break;
        case Type::UINT64:
        case Type::INT64:
            emitOp(proc, LL_stvar_i8,s->d->off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_stvar_r4,s->d->off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_stvar_r8,s->d->off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(deref(s->d->getType())->typebound)
                emitOp(proc, LL_stvar_pp,s->d->off);
            else
                emitOp(proc, LL_stvar_p,s->d->off);
            break;
        case Type::Interface:
            emitOp(proc, LL_stvar_pp,s->d->off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_stvar_vt,s->d->off);
            emitOp(proc, LL_vt_size, deref(s->d->getType())->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
        break;
    case IL_if:
        {
            if( !translateStatExpr(proc, s) )
                return false;
            const int ifnot = emitOp(proc, LL_brfalse_i4);
            if( !translateStatSeq(proc, s->body) )
                return false;
            const int after_if = emitOp(proc, LL_br);
            branch_here(proc, ifnot);
            if( s->next && s->next->kind == IL_else )
            {
                s = s->next;
                if( !translateStatSeq(proc, s->body) )
                    return false;
            }
            branch_here(proc,after_if);
        }
        break;
    case IL_loop:
        {
            ctxStack.back().loopStack.push_back(QList<int>());
            const int start = proc.ops.size();
            if( !translateStatSeq(proc, s->body) )
                return false;
            emitOp(proc, LL_br, proc.ops.size()-start+1, true);
            foreach( int pc, ctxStack.back().loopStack.back() )
                branch_here(proc,pc);
            ctxStack.back().loopStack.pop_back();
        }
        break;
    case IL_exit:
        ctxStack.back().loopStack.back() << emitOp(proc,LL_br);
        break;
    case IL_repeat:
        {
            const int start = proc.ops.size();
            if( !translateStatSeq(proc, s->body) )
                return false;
            if( !translateStatExpr(proc, s) )
                return false;
            emitOp(proc, LL_brfalse_i4, proc.ops.size()-start+1, true );
        }
        break;
    case IL_while:
        {
            const int start = proc.ops.size();
            if( !translateStatExpr(proc, s) )
                return false;
            const int while_ = emitOp(proc, LL_brfalse_i4 );
            if( !translateStatSeq(proc, s->body) )
                return false;
            emitOp(proc, LL_br, proc.ops.size()-start+1, true);
            branch_here(proc, while_);
        }
        break;
    case IL_pop:
        emitOp(proc, LL_pop, s->args->getType()->getByteSize(pointerWidth));
        break;
    case IL_strcpy:
        emitOp(proc, LL_strcpy, deref(s->args->lhs->getType()->getType())->len);
        break;
    case IL_ret:
        if( ctxStack.back().hasFinally )
        {
            if( s->args )
                emitLocalStore(proc, s->args->getType(), ctxStack.back().returnOffset);
            const int pc = emitOp(proc, LL_br);
            ctxStack.back().gotos << Where("$finally", pc);
        }else
            emitOp(proc, LL_ret, s->args ? s->args->getType()->getByteSize(pointerWidth) : 0 );
        break;
    case IL_raise:
        emitOp(proc, LL_raise);
        break;
    case IL_free:
        emitOp(proc, LL_free );
        break;
    case IL_label:
        ctxStack.back().labels << Where(s->name, proc.ops.size() );
        break;
    case IL_goto: {
            const int pc = emitOp(proc, LL_br );
            ctxStack.back().gotos << Where(s->name,pc);
        } break;
    case IL_switch: {
        // TODO: true jump table instead of ifs

            // this puts case expr on stack
            if( !translateStatExpr(proc, s) )
                return false;

            bool is64 = s->e->getType()->isInt64();
            QList<int> after;
            while( s->next && s->next->kind == IL_case )
            {
                s = s->next;

                // stat->e is a list of integers, each as an Expression
                Expression* e = s->e;
                QList<int> toBody, afterBody;
                while( e )
                {
                    // for each case label:
                    // dup, ldc(e->i), ceq,
                    // br next cond if false,
                    // pop,
                    // jump to body
                    emitOp(proc, LL_dup, is64 ? 8 : 4); // duplicate the case expression value on stack
                    emitOp(proc, is64 ? LL_ldc_i8 : LL_ldc_i4, addInt(e->i));
                    emitOp(proc, is64 ? LL_ceq_i8 : LL_ceq_i4);
                    const int nextCond = emitOp(proc, LL_brfalse_i4);
                    emitOp(proc, LL_pop, is64 ? 8 : 4); // remove case expression
                    toBody << emitOp(proc, LL_br);
                    e = e->next;
                    if( e )
                        branch_here(proc,nextCond);
                    else
                        afterBody << nextCond;
                }

                foreach( int pc, toBody )
                    branch_here(proc,pc);

                if( !translateStatSeq(proc, s->body) )
                    return false;
                after << emitOp(proc, LL_br);

                foreach( int pc, afterBody )
                    branch_here(proc,pc);
            }

            if( s->next && s->next->kind == IL_else )
            {
                s = s->next;
                emitOp(proc, LL_pop, is64 ? 8 : 4); // remove case expression
                if( !translateStatSeq(proc, s->body) )
                    return false;
            }else
                emitOp(proc, LL_pop, is64 ? 8 : 4); // remove case expression

            foreach( int pc, after )
                branch_here(proc,pc);

        } break;
    case IL_line:
        break; // NOP
    case IL_cli:
        emitOp(proc, LL_cli);
        break;
    case IL_sti:
        emitOp(proc, LL_sti);
        break;
    case IL_putreg:
        emitOp(proc, LL_putreg, s->id);
        break;

    default:
        Q_ASSERT(false);
    }
    return true;
}

bool Code::translateStatSeq(Procedure& proc, Statement* s)
{
    while(s)
    {
        if( !translateStat(proc, s) )
            return false;
        s = s->next;
    }
    return true;
}

bool Code::translateStatExpr(Procedure &proc, Statement *s)
{
    Expression* e = s->e;
    return translateExprSeq(proc, e);
}

bool Code::translateExprSeq(Procedure& proc, Expression* e)
{
    // Use the member pointerWidth (target pointer size), not sizeof(void*) (host pointer size)
    while(e)
    {
        if( !translateExpr(proc, e) )
            return false;
        e = e->next;
    }
    return true;
}

bool Code::translateExpr(Procedure& proc, Expression* e)
{
    // Use the member pointerWidth (target pointer size), not sizeof(void*) (host pointer size)

    handleLines(proc, e);

    Type* t = deref(e->getType());
    Type* lhsT = deref(e->lhs ? e->lhs->getType() : 0);
    Type* rhsT = deref(e->rhs ? e->rhs->getType() : 0);
    switch(e->kind)
    {
    case IL_add:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_add_i4);
        else if( t->isInt64())
            emitOp(proc, LL_add_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_add_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_add_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_sub:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_sub_i4);
        else if( t->isInt64())
            emitOp(proc, LL_sub_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_sub_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_sub_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_div:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_div_i4);
        else if( t->isInt64())
            emitOp(proc, LL_div_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_div_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_div_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_div_un:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_div_un_i4);
        else if( t->isInt64())
            emitOp(proc, LL_div_un_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_mul:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_mul_i4);
        else if( t->isInt64())
            emitOp(proc, LL_mul_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_mul_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_mul_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_rem:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_rem_i4);
        else if( t->isInt64())
            emitOp(proc, LL_rem_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_rem_un:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_rem_un_i4);
        else if( t->isInt64())
            emitOp(proc, LL_rem_un_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_abs:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_abs_i4);
        else if( t->isInt64())
            emitOp(proc, LL_abs_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_abs_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_abs_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_neg:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_neg_i4);
        else if( t->isInt64())
            emitOp(proc, LL_neg_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_neg_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_neg_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_and:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_and_i4);
        else if( t->isInt64())
            emitOp(proc, LL_and_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_or:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_or_i4);
        else if( t->isInt64())
            emitOp(proc, LL_or_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_xor:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_xor_i4);
        else if( t->isInt64())
            emitOp(proc, LL_xor_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_shl:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_shl_i4);
        else if( t->isInt64())
            emitOp(proc, LL_shl_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_shr_un:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_shr_un_i4);
        else if( t->isInt64())
            emitOp(proc, LL_shr_un_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_shr:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_shr_i4);
        else if( t->isInt64())
            emitOp(proc, LL_shr_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_not:
        if( t->isInt32OnStack() )
            emitOp(proc, LL_not_i4);
        else if( t->isInt64())
            emitOp(proc, LL_not_i8);
        else
            Q_ASSERT(false);
        break;
    case IL_ldc_i4_0:
        emitOp(proc, LL_ldc_i4_0);
        break;
    case IL_ldc_i4_1:
        emitOp(proc, LL_ldc_i4_1);
        break;
    case IL_ldc_i4_2:
        emitOp(proc, LL_ldc_i4_2);
        break;
    case IL_ldc_i4_3:
        emitOp(proc, LL_ldc_i4_3);
        break;
    case IL_ldc_i4_4:
        emitOp(proc, LL_ldc_i4_4);
        break;
    case IL_ldc_i4_5:
        emitOp(proc, LL_ldc_i4_5);
        break;
    case IL_ldc_i4_6:
        emitOp(proc, LL_ldc_i4_6);
        break;
    case IL_ldc_i4_7:
        emitOp(proc, LL_ldc_i4_7);
        break;
    case IL_ldc_i4_8:
        emitOp(proc, LL_ldc_i4_8);
        break;
    case IL_ldc_i4_m1:
        emitOp(proc, LL_ldc_i4_m1);
        break;
    case IL_ldc_i4_s:
    case IL_ldc_i4:
        emitOp(proc, LL_ldc_i4, addInt(e->i));
        break;
    case IL_ldc_i8:
        emitOp(proc, LL_ldc_i8, addInt(e->i));
        break;
    case IL_ldc_r4:
        emitOp(proc, LL_ldc_r4, addFloat(e->f) );
        break;
    case IL_ldc_r8:
        emitOp(proc, LL_ldc_r8, addFloat(e->f) );
        break;
    case IL_ldnull:
        emitOp(proc, LL_ldnull);
        break;
    case IL_ldnull_ipp:
        emitOp(proc, LL_ldnull_pp);
        break;
    case IL_ldstr:
        emitOp(proc, LL_ldstr, addString(e->c->s) );
        break;
    case IL_ldc_obj:
        emitOp(proc, LL_ldobj, addObject(e->c) );
        break;
    case IL_ldproc:
        if( !translateProcDecl(e->d) )
            return false;
        emitOp(proc, LL_ldproc, findProc(e->d));
        break;
    case IL_ldmeth: {
        Type* t = deref(e->d->subs ? e->d->subs->getType() : 0);
        if( t && t->kind == Type::Interface )
            emitOp(proc, LL_ldmeth_iface, e->d->getPd()->slot);
        else
        {
            if( !translateProcDecl(e->d) )
                return false;
            if( t->kind == Type::Pointer )
                t = deref(t->getType());
            if( t->kind == Type::Struct )
            {
                const int id = findProc(e->d);
                if( id < 0 )
                    return false;
                emitOp(proc, LL_ldmeth_struct, id);
            }else
                emitOp(proc, LL_ldmeth, e->d->getPd()->slot);
        }
    } break;
    case IL_conv_i1:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_i1_i4);
        else if( lhsT->isInt64())
            emitOp(proc, LL_conv_i1_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_i1_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_i1_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_conv_i2:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_i2_i4);
        else if( lhsT->isInt64())
            emitOp(proc, LL_conv_i2_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_i2_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_i2_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_conv_i4:
        if( lhsT->isInt64())
            emitOp(proc, LL_conv_i4_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_i4_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_i4_r8);
        else if( !lhsT->isInt32OnStack() )
            Q_ASSERT(false);
        break;
    case IL_conv_i8:
        if( lhsT->isInt32OnStack() )
        {
            if( lhsT->isUnsigned() )
                emitOp(proc, LL_conv_u8_i4); // unsigned source -> zero extend
            else
                emitOp(proc, LL_conv_i8_i4); // signed source -> sign extend
        }else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_i8_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_i8_r8);
        else if(lhsT->kind == Type::Pointer || lhsT->kind == Type::Proc)
        {
            if( pointerWidth <= 4 )
                emitOp(proc, LL_conv_u8_i4);
        }else if( !lhsT->isInt64() )
            Q_ASSERT(false);
        break;
    case IL_conv_r4:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_r4_i4, lhsT->isUnsigned() );
        else if(lhsT->isInt64() )
            emitOp(proc, LL_conv_r4_i8, lhsT->isUnsigned() );
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_r4_r8);
        else if( !lhsT->isFloat() )
            Q_ASSERT(false);
        break;
    case IL_conv_r8:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_r8_i4, lhsT->isUnsigned());
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_r8_r4);
        else if( lhsT->isInt64() )
            emitOp(proc, LL_conv_r8_i8, lhsT->isUnsigned());
        else if( !lhsT->isFloat() )
            Q_ASSERT(false);
        break;
    case IL_conv_u1:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_u1_i4);
        else if( lhsT->isInt64())
            emitOp(proc, LL_conv_u1_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_u1_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_u1_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_conv_u2:
        if( lhsT->isInt32OnStack() )
            emitOp(proc, LL_conv_u2_i4);
        else if( lhsT->isInt64())
            emitOp(proc, LL_conv_u2_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_u2_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_u2_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_conv_u4:
        if( lhsT->isInt64() )
            emitOp(proc, LL_conv_u4_i8);
        else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_u4_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_u4_r8);
        else if( !lhsT->isInt32OnStack() )
            Q_ASSERT(false);
        break;
    case IL_conv_u8:
        if( lhsT->isInt32OnStack() )
        {
            if( lhsT->isUnsigned() )
                emitOp(proc, LL_conv_u8_i4); // unsigned source -> zero extend
            else
                emitOp(proc, LL_conv_i8_i4); // signed source -> sign extend
        }else if(lhsT->kind == Type::FLOAT32)
            emitOp(proc, LL_conv_u8_r4);
        else if(lhsT->kind == Type::FLOAT64)
            emitOp(proc, LL_conv_u8_r8);
        else if(lhsT->kind == Type::Pointer || lhsT->kind == Type::Proc)
        {
            if( pointerWidth <= 4 )
                emitOp(proc, LL_conv_u8_i4);
        }else
            Q_ASSERT(false);
        break;
    case IL_ceq:
        Q_ASSERT(lhsT);
        Q_ASSERT(rhsT);
        t = lhsT;
        if( t->isInt32OnStack() )
            emitOp(proc, LL_ceq_i4);
        else if( t->isInt64())
            emitOp(proc, LL_ceq_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_ceq_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_ceq_r8);
        else if(lhsT->kind == Type::Pointer || (lhsT->kind == Type::Proc && !lhsT->typebound) ||
                rhsT->kind == Type::Pointer || (rhsT->kind == Type::Proc && !rhsT->typebound) ||
                lhsT->kind == Type::NIL || rhsT->kind == Type::NIL)
            emitOp(proc, LL_ceq_p);
        else if( lhsT->kind == Type::Interface || rhsT->kind == Type::Interface )
            emitOp(proc, LL_ceq_ipp);
        else if( (lhsT->kind == Type::Proc && lhsT->typebound) || (rhsT->kind == Type::Proc && rhsT->typebound) ||
                 lhsT->kind == Type::DBLNIL || rhsT->kind == Type::DBLNIL )
            emitOp(proc, LL_ceq_pp);
        else
            Q_ASSERT(false);
        break;
    case IL_cgt:
        Q_ASSERT(lhsT);
        t = lhsT;
        if( t->isInt32OnStack() )
            emitOp(proc, LL_cgt_i4);
        else if( t->isInt64())
            emitOp(proc, LL_cgt_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_cgt_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_cgt_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_cgt_un:
        Q_ASSERT(lhsT);
        t = lhsT;
        if( t->isInt32OnStack() )
            emitOp(proc, LL_cgt_u4);
        else if( t->isInt64())
            emitOp(proc, LL_cgt_u8);
        else if(t->kind == Type::Pointer || t->kind == Type::NIL)
            emitOp(proc, LL_cgt_p);
        else
            Q_ASSERT(false);
        break;
    case IL_clt:
        Q_ASSERT(lhsT);
        t = lhsT;
        if( t->isInt32OnStack() )
            emitOp(proc, LL_clt_i4);
        else if( t->isInt64())
            emitOp(proc, LL_clt_i8);
        else if(t->kind == Type::FLOAT32)
            emitOp(proc, LL_clt_r4);
        else if(t->kind == Type::FLOAT64)
            emitOp(proc, LL_clt_r8);
        else
            Q_ASSERT(false);
        break;
    case IL_clt_un:
        Q_ASSERT(lhsT);
        t = lhsT;
        if( t->isInt32OnStack() )
            emitOp(proc, LL_clt_u4);
        else if( t->isInt64())
            emitOp(proc, LL_clt_u8);
        else if(t->kind == Type::Pointer || t->kind == Type::NIL)
            emitOp(proc, LL_clt_p);
        else
            Q_ASSERT(false);
        break;
    case IL_ldarg_0:
    case IL_ldarg_1:
    case IL_ldarg_2:
    case IL_ldarg_3:
    case IL_ldarg_s:
    case IL_ldarg:
    {
        DeclList params = proc.decl->getParams();
        Q_ASSERT(e->id < params.size());
        Type* t = deref(params[e->id]->getType());
        switch(t->kind)
        {
        case Type::INT8:
            emitOp(proc, LL_ldarg_i1,params[e->id]->off);
            break;
        case Type::INT16:
            emitOp(proc, LL_ldarg_i2,params[e->id]->off);
            break;
        case Type::INT32:
            emitOp(proc, LL_ldarg_i4,params[e->id]->off);
            break;
        case Type::INT64:
            emitOp(proc, LL_ldarg_i8,params[e->id]->off);
            break;
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_ldarg_u1,params[e->id]->off);
            break;
        case Type::UINT16:
            emitOp(proc, LL_ldarg_u2,params[e->id]->off);
            break;
        case Type::UINT32:
            emitOp(proc, LL_ldarg_u4,params[e->id]->off);
            break;
        case Type::UINT64:
            emitOp(proc, LL_ldarg_u8,params[e->id]->off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_ldarg_r4,params[e->id]->off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_ldarg_r8,params[e->id]->off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(t->typebound)
                emitOp(proc, LL_ldarg_pp,params[e->id]->off);
            else
                emitOp(proc, LL_ldarg_p,params[e->id]->off);
            break;
        case Type::Interface:
            emitOp(proc, LL_ldarg_pp,params[e->id]->off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_ldarg_vt,params[e->id]->off);
            emitOp(proc, LL_vt_size,t->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
    }
        break;
    case IL_ldarga_s:
    case IL_ldarga:
    {
        Q_ASSERT(ctxStack.back().curProc);
        DeclList params = ctxStack.back().curProc->decl->getParams();
        Q_ASSERT(e->id < params.size());
        emitOp(proc, LL_ldarga,params[e->id]->off);
    }
        break;
    case IL_ldloc_0:
    case IL_ldloc_1:
    case IL_ldloc_2:
    case IL_ldloc_3:
    case IL_ldloc_s:
    case IL_ldloc:
    {
        DeclList params = proc.decl->getLocals();
        Q_ASSERT(e->id < params.size());
        Type* t = deref(params[e->id]->getType());
        switch(t->kind)
        {
        case Type::INT8:
            emitOp(proc, LL_ldloc_i1,params[e->id]->off);
            break;
        case Type::INT16:
            emitOp(proc, LL_ldloc_i2,params[e->id]->off);
            break;
        case Type::INT32:
            emitOp(proc, LL_ldloc_i4,params[e->id]->off);
            break;
        case Type::INT64:
            emitOp(proc, LL_ldloc_i8,params[e->id]->off);
            break;
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_ldloc_u1,params[e->id]->off);
            break;
        case Type::UINT16:
            emitOp(proc, LL_ldloc_u2,params[e->id]->off);
            break;
        case Type::UINT32:
            emitOp(proc, LL_ldloc_u4,params[e->id]->off);
            break;
        case Type::UINT64:
            emitOp(proc, LL_ldloc_u8,params[e->id]->off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_ldloc_r4,params[e->id]->off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_ldloc_r8,params[e->id]->off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(t->typebound)
                emitOp(proc, LL_ldloc_pp,params[e->id]->off);
            else
                emitOp(proc, LL_ldloc_p,params[e->id]->off);
            break;
        case Type::Interface:
            emitOp(proc, LL_ldloc_pp,params[e->id]->off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_ldloc_vt,params[e->id]->off);
            emitOp(proc, LL_vt_size,t->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
    }
        break;
    case IL_ldloca_s:
    case IL_ldloca:
    {
        DeclList locals = proc.decl->getLocals();
        Q_ASSERT(e->id < locals.size());
        emitOp(proc, LL_ldloca,locals[e->id]->off);
    }
        break;
    case IL_ldind_i1:
        emitOp(proc, LL_ldind_i1);
        break;
    case IL_ldind_i2:
        emitOp(proc, LL_ldind_i2);
        break;
    case IL_ldind_i4:
        emitOp(proc, LL_ldind_i4);
        break;
    case IL_ldind_i8:
        emitOp(proc, LL_ldind_i8);
        break;
    case IL_ldind_ip:
        emitOp(proc, LL_ldind_p);
        break;
    case IL_ldind_ipp:
        emitOp(proc, LL_ldind_vt,2 * pointerWidth);
        break;
    case IL_ldind_r4:
        emitOp(proc, LL_ldind_r4);
        break;
    case IL_ldind_r8:
        emitOp(proc, LL_ldind_r8);
        break;
    case IL_ldind_u1:
        emitOp(proc, LL_ldind_u1);
        break;
    case IL_ldind_u2:
        emitOp(proc, LL_ldind_u2);
        break;
    case IL_ldind_u4:
        emitOp(proc, LL_ldind_u4);
        break;
    case IL_ldind_u8:
        emitOp(proc, LL_ldind_u8);
        break;
    case IL_ldind:
        if( lhsT && (lhsT->kind == Type::StringLit || lhsT->isPtrToOpenCharArray()) )
            emitOp(proc, LL_ldind_str,e->getType()->len);
        else
            emitOp(proc, LL_ldind_vt,t->getByteSize(pointerWidth));
        break;
    case IL_ldelem_i1:
        emitOp(proc, LL_ldelem_i1);
        break;
    case IL_ldelem_i2:
        emitOp(proc, LL_ldelem_i2);
        break;
    case IL_ldelem_i4:
        emitOp(proc, LL_ldelem_i4);
        break;
    case IL_ldelem_i8:
        emitOp(proc, LL_ldelem_i8);
        break;
    case IL_ldelem_ip:
        emitOp(proc, LL_ldelem_p);
        break;
    case IL_ldelem_r4:
        emitOp(proc, LL_ldelem_r4);
        break;
    case IL_ldelem_r8:
        emitOp(proc, LL_ldelem_r8);
        break;
    case IL_ldelem_u1:
        emitOp(proc, LL_ldelem_u1);
        break;
    case IL_ldelem_u2:
        emitOp(proc, LL_ldelem_u2);
        break;
    case IL_ldelem_u4:
        emitOp(proc, LL_ldelem_u4);
        break;
    case IL_ldelem_u8:
        emitOp(proc, LL_ldelem_u8);
        break;
    case IL_ldelem_ipp:
        emitOp(proc, LL_ldelem_vt,2 * pointerWidth);
        break;
    case IL_ldelem:
        emitOp(proc, LL_ldelem_vt,t->getByteSize(pointerWidth));
        break;
    case IL_ldelema:
        emitOp(proc, LL_ldelema,t->getType()->getByteSize(pointerWidth)); // deref pointer for et
        break;
    case IL_ldfld:
        switch(t->kind)
        {
        case Type::INT8:
            emitOp(proc, LL_ldfld_i1,e->d->f.off);
            break;
        case Type::INT16:
            emitOp(proc, LL_ldfld_i2,e->d->f.off);
            break;
        case Type::INT32:
            emitOp(proc, LL_ldfld_i4,e->d->f.off);
            break;
        case Type::INT64:
            emitOp(proc, LL_ldfld_i8,e->d->f.off);
            break;
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_ldfld_u1,e->d->f.off);
            break;
        case Type::UINT16:
            emitOp(proc, LL_ldfld_u2,e->d->f.off);
            break;
        case Type::UINT32:
            emitOp(proc, LL_ldfld_u4,e->d->f.off);
            break;
        case Type::UINT64:
            emitOp(proc, LL_ldfld_u8,e->d->f.off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_ldfld_r4,e->d->f.off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_ldfld_r8,e->d->f.off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(t->typebound)
                emitOp(proc, LL_ldfld_pp,e->d->f.off);
            else
                emitOp(proc, LL_ldfld_p,e->d->f.off);
            break;
        case Type::Interface:
            emitOp(proc, LL_ldfld_pp,e->d->f.off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_ldfld_vt,e->d->f.off);
            emitOp(proc, LL_vt_size,t->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
        break;
    case IL_ldflda:
        emitOp(proc, LL_ldflda, e->d->f.off);
        break;
    case IL_ldvar:
        switch(t->kind)
        {
        case Type::INT8:
            emitOp(proc, LL_ldvar_i1,e->d->off);
            break;
        case Type::INT16:
            emitOp(proc, LL_ldvar_i2,e->d->off);
            break;
        case Type::INT32:
            emitOp(proc, LL_ldvar_i4,e->d->off);
            break;
        case Type::INT64:
            emitOp(proc, LL_ldvar_i8,e->d->off);
            break;
        case Type::UINT8:
        case Type::BOOL:
        case Type::CHAR:
            emitOp(proc, LL_ldvar_u1,e->d->off);
            break;
        case Type::UINT16:
            emitOp(proc, LL_ldvar_u2,e->d->off);
            break;
        case Type::UINT32:
            emitOp(proc, LL_ldvar_u4,e->d->off);
            break;
        case Type::UINT64:
            emitOp(proc, LL_ldvar_u8,e->d->off);
            break;
        case Type::FLOAT32:
            emitOp(proc, LL_ldvar_r4,e->d->off);
            break;
        case Type::FLOAT64:
            emitOp(proc, LL_ldvar_r8,e->d->off);
            break;
        case Type::Pointer:
        case Type::Proc:
            if(t->typebound)
                emitOp(proc, LL_ldvar_pp,e->d->off);
            else
                emitOp(proc, LL_ldvar_p,e->d->off);
            break;
        case Type::Interface:
            emitOp(proc, LL_ldvar_pp,e->d->off);
            break;
        case Type::Struct:
        case Type::Union:
        case Type::Object:
        case Type::Array:
            emitOp(proc, LL_ldvar_vt,e->d->off);
            emitOp(proc, LL_vt_size,t->getByteSize(pointerWidth));
            break;
        default:
            Q_ASSERT(false);
            break;
        }
        break;
    case IL_ldvara:
        emitOp(proc, LL_ldvara, e->d->off);
        break;
    case IL_newobj:
    case IL_newarr:
    case IL_newobj0:
    case IL_newarr0:
    case IL_newobjgc:
    case IL_newarrgc: {
        Type* tt = deref(e->d->getType());
        const int len = tt->getByteSize(pointerWidth);
        LL_op op = LL_invalid;

        switch( e->kind )
        {
        case IL_newobj:
            op = LL_alloc1;
            break;
        case IL_newarr:
            op = LL_allocN;
            break;
        case IL_newobj0:
            op = LL_calloc1;
            break;
        case IL_newarr0:
            op = LL_callocN;
            break;
        case IL_newobjgc:
            op = LL_gcalloc1;
            break;
        case IL_newarrgc:
            op = LL_gcallocN;
            break;
        }

        if( tt->objectInit || tt->pointerInit )
        {
            int id = findTemplate(tt);
            if( id == -1 )
            {
                id = templates.size();
                templates.push_back(Template());
                Template& temp = templates.back();
                temp.type = tt;
                temp.mem.resize(len);
                if( !initMemory(temp.mem.data(), tt, true) )
                    return false;
            }
            emitOp(proc,op, id, true); // minus -> template id
        }else
            emitOp(proc,op, len);
        }
        break;
    case IL_nop:
        break; // NOP
    case IL_castptr:
        if( lhsT->isInteger() )
        {
            if( lhsT->isInt32OnStack() && pointerWidth > 4 )
            {
                if (lhsT->isUnsigned())
                    emitOp(proc, LL_conv_u8_i4); // source unsigned -> zero-extend
                else
                    emitOp(proc, LL_conv_i8_i4); // sign-extend
            }else if( lhsT->isInt64() && pointerWidth == 4 )
                emitOp(proc, LL_conv_i4_i8);
        }
        // else NOP
        break;
    case IL_dup:
        emitOp(proc,LL_dup, e->getType()->getByteSize(pointerWidth));
        break;
    case IL_call:
    case IL_callvirt:
    case IL_callinst: {
            if( !translateProcDecl(e->d) )
                return false;
            const int id = findProc(e->d);
            if( id < 0 )
            {
                qCritical() << "cannot find implementation of" << e->d->toPath();
                return false;
            }
            if( e->kind == IL_call )
                emitOp(proc, LL_call, id);
            else if( e->kind == IL_callinst )
                emitOp(proc, LL_callinst, id);
            else
                emitOp(proc, LL_callvirt, id);
        } break;
    case IL_pcall:
        {
            if( proc.pcallRecordOffset < 0 )
            {
                proc.pcallRecordOffset = proc.localsSize + AstModel::padding(proc.localsSize, pointerWidth);
                proc.localsSize = proc.pcallRecordOffset + 4 * pointerWidth;
            }
            quint32 argsSize = 0;
            DeclList params;
            if( e->d && e->d->kind == Declaration::TypeDecl )
                params = deref(e->d->getType())->subs;
            else if( e->d && e->d->kind == Declaration::Procedure )
                params = e->d->getParams();
            else
            {
                qCritical() << "pcall requires a procedure type or declaration";
                return false;
            }
            foreach(Declaration* p, params)
            {
                Type* t = deref(p->getType());
                argsSize += qMax(t->getByteSize(pointerWidth), (quint32)stackAlignment);
            }
            if( argsSize > 0 )
                argsSize = stackAligned(argsSize);
            emitOp(proc, LL_pcall, argsSize & 0x7ff);
        }
        break;
    case IL_calli: {
        // Compute argsSize and returnSize from the function pointer type.
        // e->lhs is the function pointer expression; its type is the proc type.
        // NOTE: procType->subs parameters may not have their offsets computed
        // (procedure pointer types don't go through calcParamsLocalsLayout),
        // so we sum sizes directly instead of relying on lastParam->off.
        Type* procType = deref(e->lhs->getType());
        quint32 calliArgsSize = 0;
        for (int i = 0; i < procType->subs.size(); i++) {
            quint32 paramSize = procType->subs[i]->getType()->getByteSize(pointerWidth);
            calliArgsSize += qMax(paramSize, (quint32)stackAlignment);
        }
        if (calliArgsSize > 0)
            calliArgsSize = stackAligned(calliArgsSize);
        quint32 calliReturnSize = 0;
        bool calliFpReturn = false;
        if (procType->getType()) {
            // the return value occupies a stack slot, as with a direct call
            calliReturnSize = stackAligned(procType->getType()->getByteSize(pointerWidth));
            calliFpReturn = procType->getType()->isFloat();
        }
        // Encode: lower 11 bits = argsSize, upper bits = returnSize|fpReturn.
        // Bit 0 of returnSize encodes fpReturn (safe because calliReturnSize
        // is stack aligned above).
        quint32 encodedRetSize = calliReturnSize | (calliFpReturn ? 1 : 0);
        emitOp(proc, LL_calli, (encodedRetSize << 11) | (calliArgsSize & 0x7FF));
        break;
    }
    case IL_callmi: {
        // Compute argsSize and returnSize from the MethRef's procedure type.
        // e->lhs is the MethRef expression; its type is the bound proc type.
        // The type's subs list contains the explicit parameters (NOT including self).
        // Self is implicit — we add pointerWidth for it.
        // NOTE: methType->subs parameters may not have their offsets computed
        // (same issue as IL_calli above), so we sum sizes directly.
        Type* methType = deref(e->lhs->getType());
        quint32 callmiArgsSize = pointerWidth; // Start with self pointer
        for (int i = 0; i < methType->subs.size(); i++) {
            quint32 paramSize = methType->subs[i]->getType()->getByteSize(pointerWidth);
            callmiArgsSize += qMax(paramSize, (quint32)stackAlignment);
        }
        callmiArgsSize = stackAligned(callmiArgsSize);
        quint32 callmiReturnSize = 0;
        bool callmiFpReturn = false;
        if (methType->getType()) {
            callmiReturnSize = stackAligned(methType->getType()->getByteSize(pointerWidth));
            callmiFpReturn = methType->getType()->isFloat();
        }
        // Encode: lower 11 bits = argsSize, upper bits = returnSize|fpReturn.
        // Bit 0 of returnSize encodes fpReturn (same convention as LL_calli).
        quint32 encodedMethRetSize = callmiReturnSize | (callmiFpReturn ? 1 : 0);
        emitOp(proc, LL_callmi, (encodedMethRetSize << 11) | (callmiArgsSize & 0x7FF));
        break;
    }
    case IL_iif:
    {
        Expression* if_ = e->e;
        Q_ASSERT(if_ && if_->kind == IL_if && if_->next->kind == IL_then && if_->next->next->kind == IL_else &&
                 if_->next->next->next == 0); // no IL_end
        Expression* then_ = if_->next;
        Expression* else_ = if_->next->next;
        if( !translateExprSeq(proc, if_->e) )
            return false;
        const int iif = emitOp(proc,LL_brfalse_i4);
        if( !translateExprSeq(proc, then_->e) )
            return false;
        const int end_of_then = emitOp(proc, LL_br);
        branch_here(proc,iif);
        if( !translateExprSeq(proc, else_->e) )
            return false;
        branch_here(proc,end_of_then);
    }
        break;
    case IL_isinst: {
        const int id = findVtable(deref(e->d->getType()));
        if( id < 0 )
        {
            qCritical() << "cannot find vtable of" << t->decl->toPath();
            return false;
        }
        emitOp(proc, LL_isinst, id);
    }
        break;

    case IL_ldiface: {
        int id = findIface(e->d->getType());
        if( id == -1 )
        {
            id = interfaces.size();
            interfaces.push_back(Interface(e->d->getType()));
        }
        Q_ASSERT( id >= 0 && id < interfaces.size() );
        Q_ASSERT(e->lhs);
        Type* cls = deref(e->lhs->getType());
        if( cls->kind == Type::Pointer )
            cls = deref(cls->getType());
        Interface& iface = interfaces[id];
        id = iface.find(cls);

        if( id == -1 )
        {
            // create new vtable for the interface/cls pair, composing methods of cls in the order required by the interface
            Vtable* vt = new Vtable();
            vtables.push_back(vt);
            vt->type = e->d->getType();
            QList<Declaration*> imethods = vt->type->getMethodTable();
            QList<Declaration*> clsmeths = cls->getMethodTable();
            vt->methods.resize(imethods.size());

            for( int i = 0; i < vt->methods.size(); i++ )
            {
                for( int j = 0; j < clsmeths.size(); j++ )
                {
                    if( !translateProcDecl(clsmeths[j]) )
                        return false;
                    if( clsmeths[j]->name.constData() == imethods[i]->name.constData() )
                    {
                        if( cls->kind == Type::Object )
                        {
                            Declaration* module = proc.decl->getModule();
                            Declaration* thunk = createInterfaceThunk(mdl, module, vt->type, cls, clsmeths[j]);
                            if( thunk == 0 || !translateProcDecl(thunk) )
                                return false;
                            const int off = findProc(thunk);
                            if( off < 0 )
                                return false;
                            vt->methods[i] = procs[off];
                        }else
                        {
                            const int off = findProc(clsmeths[j]);
                            if( off < 0 )
                                return false;
                            vt->methods[i] = procs[off];
                        }
                        break;
                    }
                }
                if( vt->methods[i] == 0 )
                    return false;
            }
            // update id
            iface.mappings.append(qMakePair(cls,vtables.size()-1));
            id = iface.mappings.size()-1;
        }

        id = iface.mappings[id].second;
        emitOp(proc, LL_ldiface, id); // id is the interface vtable index
    } break;

    case IL_cast_i4:
    case IL_cast_i8:
    case IL_cast_r4:
    case IL_cast_r8:
        // this is a nop here; it is unnecessary to convert the stack slot
        break;

    case IL_ptroff: {
        // ptroff: ptr += offset * sizeof(element_type)
        // Stack has: [pointer, offset] — both i4 on 32-bit
        // Lower to: ldc_i4(elemSize), mul_i4, add_i4
        Type* elemType = deref(e->d->getType());
        quint32 elemSize = elemType->getByteSize(pointerWidth);
        if( elemSize != 1 ) {
            emitOp(proc, LL_ldc_i4, addInt(elemSize));
            emitOp(proc, LL_mul_i4);
        }
        emitOp(proc, LL_add_i4);
        break;
    }

    case IL_getreg:
        emitOp(proc, LL_getreg, e->id);
        break;

    case IL_sizeof:
    case IL_newvla:

        qCritical() << "ERROR: not yet implemented in interpreter:" << s_opName[e->kind];
        return false;
    default:
        Q_ASSERT(false);
    }
    return true;
}

bool Code::renderImportCalls(Procedure& proc, quint32 id)
{
    Q_ASSERT( proc.decl && (proc.decl->kind == Declaration::Module || proc.decl->kind == Declaration::Procedure) );

    Declaration* module = proc.decl->getModule();

    Declaration* d = module->subs;
    while(d)
    {
        if( d->kind == Declaration::Import )
        {
            translateModule(d->imported);
            const int p = findProc(d->imported);
            if( p < 0 )
            {
                qCritical() << "module initializer not found" << d->imported->toPath();
                return false; // procedure not found
            }
            emitOp(proc,LL_call, p);
        }
        // TODO: initialize structs, arrays and objects for value objects vtables
        d = d->next;
    }
    return true;
}

void Code::render(char* data, quint32 off, Type* t, Constant* c)
{
    // RISK: this method assumes the same endinanness of the target as the host; if more control is needed
    // replace memcpy by
    switch(c->kind)
    {
    case Constant::D:
        if( t->kind == Type::FLOAT32 )
        {
            float tmp = c->d;
            memcpy(data+off, &tmp, sizeof(float));
        }else
        {
            Q_ASSERT(t->kind == Type::FLOAT64);
            memcpy(data+off, &c->d, sizeof(double));
        }
        break;
    case Constant::I:
        switch(t->kind)
        {
        case Type::BOOL:
        case Type::CHAR:
        case Type::UINT8:
        case Type::INT8: {
                qint8 tmp = c->i;
                *(data+off) = tmp;
                break;
            }
        case Type::UINT16:
        case Type::INT16: {
                qint16 tmp = c->i;
                memcpy(data+off, &tmp, sizeof(qint16));
                break;
            }
        case Type::UINT32:
        case Type::INT32: {
                qint32 tmp = c->i;
                memcpy(data+off, &tmp, sizeof(qint32));
                break;
            }
        case Type::UINT64:
        case Type::INT64:
            memcpy(data+off, &c->i, sizeof(qint64));
            break;
        default:
            Q_ASSERT(false);
        }
        break;
    case Constant::P:
        memcpy(data+off, &c->p, pointerWidth);
        break;
    case Constant::S:
        Q_ASSERT(t->kind == Type::Array && deref(t->getType())->kind == Type::CHAR && t->len);
        strncpy(data+off, c->s, t->len-1);
        *(data+off+t->len-1) = 0;
        break;
    case Constant::B:
        Q_ASSERT(t->kind == Type::Array && deref(t->getType())->kind == Type::UINT8 &&
                 t->len == c->b->len);
        memcpy(data+off, c->b, t->len);
        break;
    case Constant::R:
        Q_ASSERT(c->r->kind == Declaration::ConstDecl);
        render(data, off, t, c->r->c);
        break;
    case Constant::C:
        if( c->c->type == 0 )
            c->c->type = t;
        render(data, off, c->c);
        break;
    default:
        Q_ASSERT(false);
    }
}

void Code::render(char* data, quint32 start, ComponentList* cl)
{
    Type* t = deref(cl->type);
    if( t->kind == Type::Array )
    {
        Type* et = deref(t->getType());
        int off = start;
        for( int i = 0; i < cl->c.size(); i++ )
        {
            render(data, off, et, cl->c[i].c);
            off += et->getByteSize(pointerWidth);
        }

    }else if( t->kind == Type::Pointer || t->kind == Type::Proc )
    {
        Q_ASSERT(!cl->c.isEmpty());
        Q_ASSERT(!t->typebound);
        render(data, start, t, cl->c[0].c);
    }else
    {
        qWarning() << "TODO record literals not yet implemented";
    }
}

void Code::handleLines(Procedure &proc, Node* n)
{
    if( !generateLines )
        return;
    if( n->pos.line() != lastLine )
    {
        lastLine = n->pos.line(); // TODO: should we support row/col?
        emitOp(proc, LL_line, lastLine );
    }
}

void Code::downcopy(Vtable* vt)
{
    // make sure that each vtable is filled with inherited methods as far as used
    // TODO avoid multiple scans of same vt
    if( vt->parent )
    {
        downcopy(vt->parent);
        for( int i = 0; i < vt->parent->methods.size(); i++ )
        {
            if( vt->parent->methods[i] && vt->methods[i] == 0 )
                vt->methods[i] = vt->parent->methods[i];
        }
    }
}

bool Code::dumpProc(QTextStream& out, Declaration* proc)
{
    if( proc->forward )
        return false;
    const int i = findProc(proc);
    if( i == -1 )
        return false; // there is no implementation for this proc, not an error
    Procedure* p = getProc(i);
    out << "proc " << p->decl->toPath() << endl;
    for( int pc = 0; pc < p->ops.size(); pc++ )
    {
        out << "    " << QString("%1: ").arg(pc,2) << Code::op_names[p->ops[pc].op];
        switch(op_args[p->ops[pc].op])
        {
        case NoOpArgs:
            break;
        case OffArg:
            out << " " << p->ops[pc].val;
            break;
        case SizeArg:
            if( p->ops[pc].minus )
                out << " template";
            out << " " << p->ops[pc].val;
            break;
        case IntArg:
            out << " " << ints[p->ops[pc].val];
            break;
        case FloatArg:
            out << " " << doubles[p->ops[pc].val];
            break;
        case StrArg:
            out << " \"" << strings[p->ops[pc].val].c_str() << "\"";
            break;
        case ByteArrayArg: {
                const std::vector<char>& tmp = objects[p->ops[pc].val];
                QByteArray buf = QByteArray::fromRawData(tmp.data(),tmp.size());
                out << " $" << buf.toHex().left(40) << " (" << buf.size() << ")";
            } break;
        case ProcArg:
            if( p->ops[pc].val < procs.size() )
                out << " " << procs[p->ops[pc].val]->decl->toPath();
            else
                out << " invalid proc " << p->ops[pc].val;
            break;
        case JumpArg:
            out << " " << (p->ops[pc].minus ? "-" : "") << p->ops[pc].val << " -> "
                << QString("%1").arg(pc + 1 + (p->ops[pc].minus?-1:1) * p->ops[pc].val);
            break;
        case OffSizeArgs:
            Q_ASSERT(pc+1 < p->ops.size());
            out << " " << p->ops[pc].val;
            out << " " << p->ops[pc+1].val;
            pc++;
           break;
        case VtableArg:
            if( p->ops[pc].val < vtables.size() )
                out << " " << vtables[p->ops[pc].val]->type->decl->toPath();
            else
                out << " invalid vtable " << p->ops[pc].val;
            break;
        case RegWidthArg:
            out << " " << (p->ops[pc].val & 0xffff) << ":" << (p->ops[pc].val >> 16 & 0xff);
            break;

        default:
            Q_ASSERT(false);
        }

        out << endl;
    }
    return true;
}

bool Code::dumpModule(QTextStream& out, Declaration* module)
{
    Declaration* d = module->subs;
    while(d)
    {
        if(d->kind == Declaration::Procedure)
            dumpProc(out, d);
        else if( d->kind == Declaration::TypeDecl && d->getType() && (d->getType()->kind == Type::Object || d->getType()->kind == Type::Struct) )
        {
            foreach( Declaration* sub, d->getType()->subs )
            {
                if(sub->kind == Declaration::Procedure)
                    dumpProc(out, sub);
            }
        }
        d = d->next;
    }
    return true;
}

bool Code::dumpAll(QTextStream& out)
{
    const DeclList& modules = mdl->getModules();
    foreach( Declaration* module, modules )
        if( !module->generic )
            dumpModule(out, module);
    return true;
}

void Code::registerExternals()
{
    // Register all extern/foreign procedures from all modules so VmCode::compile()
    // can resolve cross-module calls. These become external symbol references, resolved at link time.

    quint32 id = 0;
    foreach (Declaration* mod, mdl->getModules()) {
        const char* modName = mod->name.constData();
        for (Declaration* sub = mod->subs; sub; sub = sub->next) {
            if (sub->kind == Declaration::Procedure && (sub->extern_ || sub->foreign_)) {
                addExternal(modName, sub->name.constData(), id++);
            }
            // Also handle type-bound procedures in structs/objects
            if (sub->kind == Declaration::TypeDecl && sub->getType()) {
                Type* t = sub->getType();
                foreach (Declaration* msub, t->subs) {
                    if (msub->kind == Declaration::Procedure && (msub->extern_ || msub->foreign_)) {
                        addExternal(modName, msub->name.constData(), id++);
                    }
                }
            }
        }
    }
}

bool Code::initMemory(char* mem, Type* t, bool doPointerInit )
{
    if( doPointerInit && t->pointerInit )
        memset(mem, 0, t->getByteSize(pointerWidth));
    if( !t->objectInit )
        return true;
    if( t->kind == Type::Struct || t->kind == Type::Object )
    {
        if( t->kind == Type::Object )
        {
            // set the vtable pointer at offset 0 of object instance
            Vtable* vt = getVtable(t);
            if( vt == 0 )
                return false;
            memcpy(mem, &vt, qMin((size_t)pointerWidth, sizeof(vt)));

            // downcopy cannot be relied on here because the inherited implementation might
            // not be translated yet when downcopy runs
            const DeclList mt = t->getMethodTable(true);
            foreach( Declaration* d, mt )
            {
                if( d->kind != Declaration::Procedure || !translateProcDecl(d) )
                    continue;
                const int id = findProc(d);
                const int slot = d->getPd()->slot;
                if( id >= 0 && slot < vt->methods.size() )
                    vt->methods[slot] = procs[id];
            }
        }

        DeclList fields = t->getFieldList(true);
        foreach(Declaration* field, fields)
        {

            Type* tt = deref(field->getType());
            if( tt->objectInit )
                if( !initMemory(mem + field->f.off, tt, false) )
                    return false;
        }
    }else if( t->kind == Type::Array && t->len != 0)
    {
        Type* et = deref(t->getType());
        int off = 0;
        for(int i = 0; i < t->len; i++ )
        {
            if( !initMemory(mem + off, et, false) )
                return false;
            off += et->getByteSize(pointerWidth);
        }
    }
    return true;
}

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

#include "MilValidator.h"
#include <QtDebug>
#include <limits>
#include <float.h>
#include <math.h>
using namespace Mil;

// NOTE: removed all INTPTR from the checks. There should never be an actual INTPTR type on stack since there is no conv_ip

Validator::Validator(AstModel* m):mdl(m),curMod(0),curProc(0),needsPointerInit(true),entryPointFound(false),inFinally(false)
{

}

bool Validator::validateProc(Declaration* module, Declaration* proc)
{
    if( module == 0 || proc == 0 || module->kind != Declaration::Module ||
            proc->kind != Declaration::Procedure )
        return false;

    curMod = module;
    curProc = 0;
    errors.clear();
    stack.clear();
    newExprs.clear();
    loopStack.clear();
    blockStack.clear();
    gotos.clear();
    labels.clear();
    needsPointerInit = true;
    entryPointFound = false;
    inFinally = false;

    visitProcedure(proc);

    foreach( Expression* e, newExprs )
    {
        if( module->md == 0 )
            module->md = new ModuleData();
        if( module->md->toDelete == 0 )
            module->md->toDelete = new ToDelete(e);
        else
            module->md->toDelete->append(new ToDelete(e));
    }
    newExprs.clear();
    return errors.isEmpty();
}

bool Validator::validate(Declaration* module)
{
    curMod = module;

    Declaration* sub = curMod->subs;
    while( sub )
    {
        Type* t = deref(sub->getType());

        if( !sub->forward && sub->kind != Declaration::Placeholder )
        {
            Declaration* d = module->findSubByName(sub->name);
            if( d && d != sub )
            {
                if( module->generic && d->kind == Declaration::TypeDecl && d->getType()->kind == Type::Generic )
                {
                    if( d->getType()->getType() )
                        error(sub, "the generic type with the same name already has a constraining type");
                    else
                    {
                        d->name.clear();
                        Type* ref = d->getType();
                        ref->kind = Type::NameRef;
                        ref->quali = new Quali();
                        ref->quali->second = sub->name;
                        ref->setType(t);
                    }
                }else
                    error(sub, "duplicate name");
            }
        }
        switch(sub->kind)
        {
        case Declaration::TypeDecl:
            if( module->generic )
            {
            }
            if( t->typebound && (t->kind == Type::Object || t->kind == Type::Struct || t->kind == Type::Interface) )
            {
                Type* base = deref(t->getType());
                int id = base->numOfNonFwdNonOverrideProcs();
                foreach( Declaration* method, t->subs )
                {
                    if( method->kind == Declaration::Procedure && !method->forward )
                    {
                        Declaration* super = base->findSubByName(method->name, true);
                        if( super && super->pd )
                        {
                            method->getPd()->slot = super->pd->slot;
                            method->override_ = true;
                            // TODO: check param equality with super
                        }else
                            method->getPd()->slot = id++;
                        visitProcedure(method);
                    }
                }
            }else if( t->kind == Type::Union )
                foreach( Declaration* d, t->subs )
                {
                    if( d->kind == Declaration::Field )
                        if( deref(d->getType())->kind == Type::Object )
                            error(d, "union fields cannot be of object type");
                }
            if (t->kind == Type::Struct || t->kind == Type::Union)
                // Check for direct cyclic value inclusion (Structs/Unions)
                foreach( Declaration* f, t->subs )
                {
                    if( f->kind == Declaration::Field ) {
                        Type* ft = deref(f->getType());
                        if (ft == t) {
                            error(f, "struct/union cannot contain itself by value (use a pointer)");
                        }
                    }
                }
            t->objectInit = checkIfObjectInit(t);
            t->pointerInit = checkIfPointerInit(t);
            break;
        case Declaration::ConstDecl:
            if( sub->c && sub->getType() == 0 )
                sub->setType(toType(sub->c));
            else if( sub->c )
                checkConstType(sub);
            break;
        case Declaration::Procedure:
            visitProcedure(sub);
            break;
        }

        sub = sub->next;
    }

    foreach( Expression* e, newExprs )
    {
        if( module->md == 0 )
            module->md = new ModuleData();
        if( module->md->toDelete == 0 )
            module->md->toDelete = new ToDelete(e);
        else
            module->md->toDelete->append(new ToDelete(e));
    }
    newExprs.clear();

    module->validated = errors.isEmpty();

    return errors.isEmpty();
}

Type*Validator::deref(Type* t)
{
    if( t && t->kind == Type::NameRef )
    {
        Type* t2 = t->getType();
        if( t == t2 )
            return t;
        return deref(t2);
    }else if( t )
        return t;
    else
        return mdl->getBasicType(Type::Undefined);
}

Type *Validator::deref(Declaration * d)
{
    return deref(d ? d->getType() : 0);
}

void Validator::visitProcedure(Declaration* proc)
{
    if( proc->forward || proc->extern_ || proc->foreign_ )
    {
        return; // TODO: check param compat, check foreign qualidents
    }
    curProc = proc;
    stack.clear();

    if( proc->entryPoint )
    {
        if( entryPointFound )
            error(proc, "the module has more than one entry point");
        entryPointFound = true;
        if (proc->getParams(true).size() > 0)
            error(proc, "entry point procedures cannot have parameters");
    }

    if( proc->typebound )
    {
        DeclList params = proc->getParams();
        Type* firstType = params.isEmpty() ? 0 : deref(params.first()->getType());
        const bool firstIsSelf = !params.isEmpty() && params.first()->typebound && firstType &&
                ( firstType->kind == Type::Interface ||
                  (firstType->kind == Type::Pointer && firstType->getType() &&
                    (deref(firstType->getType())->kind == Type::Object ||
                     deref(firstType->getType())->kind == Type::Struct)) );
        if( !firstIsSelf )
            error(proc, "the 'self' parameter must point to the receiver");
    }

    // TODO: check that
    gotos.clear(); labels.clear();
    visitStatSeq(proc->body);
    if( !stack.isEmpty() )
        error(proc, "stack not empty at the end of the procedure");

    foreach( const NamePos& np, gotos )
    {
        const int label = findLabel(np.name->name);
        if( label == -1 )
            error(proc, QString("cannot find label: '%1'").arg(np.name->name));
        else if( !np.pos.contains( labels[label].pos.last() ) )
            error(proc, QString("cannot cannot jump to this label: '%1'").arg(np.name->name));
        // TODO: assure nobody is jumping into nested compound statements
    }

    if( !proc->forward && proc->pd && proc->pd->finally )
    {
        if( proc->entryPoint )
            error(proc, "INIT or ENTRY procedures cannot have a FINALLY section");

        stack.clear();
        gotos.clear();
        labels.clear();
        inFinally = true;
        visitStatSeq(proc->pd->finally);
        inFinally = false;
        if( !stack.isEmpty() )
            error(proc, "stack not empty at the end of the FINALLY section");

        foreach( const NamePos& np, gotos )
        {
            const int label = findLabel(np.name->name);
            if( label == -1 )
                error(proc, QString("cannot find label: '%1'").arg(np.name->name));
            else if( !np.pos.contains( labels[label].pos.last() ) )
                error(proc, QString("cannot cannot jump to this label: '%1'").arg(np.name->name));
        }
    }

    // If the procedure type is not null, it's expected to return a value.
    if( !proc->nobody && proc->getType() != 0 && fallsThrough(proc->body) )
        error(proc, "not all control paths return a value");

    curProc = 0;
}

static inline bool isInt32(Type* t)
{
    if( 0 )
        return false;
    else
        return t->isInt32OnStack();
}

void Validator::visitStatSeq(Statement* stat)
{
    blockStack.push_back(stat);
    bool reachable = true;

    while(stat)
    {
        if( stat->kind == IL_label)
            reachable = true; // A label makes code reachable again
#if 0
        else if(!reachable)
            error(stat, "unreachable code detected"); // should be a warning
            // reachable = true; // Suppress cascading warnings
#endif

        switch(stat->kind)
        {
        case Statement::ExprStat:
            {
                expectN(0, stat);
                Expression* lastExprInSeq = visitExpr(stat->e);
                if( stack.isEmpty() )
                {
                    Q_ASSERT( stat->args == 0 );
                    stat->args = lastExprInSeq;
                    if( lastExprInSeq && lastExprInSeq->next )
                    {
                        // split ExprStat
                        Statement* s = new Statement();
                        s->kind = (IL_op)Statement::ExprStat;
                        s->pos = lastExprInSeq->next->pos;
                        s->e = lastExprInSeq->next;
                        lastExprInSeq->next = 0;
                        s->next = stat->next;
                        stat->next = s;
                    }
                }else if( lastExprInSeq != 0 && lastExprInSeq->next != 0 )
                {
                    // visitExpr returned after non-function call and we would expect the stack to be empty
                    error(stat,QString("stack is not empty (%1 elements on stack)").arg(stack.size()));
                }
            }
            break;
        case IL_goto:
            gotos << NamePos(stat, blockStack);
            reachable = false;
            break;
        case IL_label:
            labels << NamePos(stat, blockStack);
            break;
        case IL_line:
            expectN(0, stat); // TODO
            break;
        case IL_exit:
            if( loopStack.isEmpty() )
                error(stat, "exit requires enclosing loop");
            else
                loopStack.back()->hasExit = true;
            break;
        case IL_pop:
            expectN(1, stat); // we have no reference type information to check here
            break;
        case IL_free:
            if( expectN(1, stat) )
            {
                Type* t = deref(stat->args->getType());
                if( t->kind != Type::Pointer )
                {
                    error(stat, "expecting a pointer argument");
                    break;
                }
            }
            break;
        case IL_starg:
        case IL_starg_s:
            if( expectN(1, stat) )
            {
                DeclList params = curProc->getParams();
                if( stat->id >= params.size() )
                {
                    error(stat, "the referenced parameter does not exist");
                    break;
                }
                Type* lhsT = deref(params[stat->id]->getType());
                if( !assigCompat(lhsT,stat->args) )
                    error(stat, "argument type not compatible with value on stack");
            }
            break;
        case IL_stloc:
        case IL_stloc_s:
        case IL_stloc_0:
        case IL_stloc_1:
        case IL_stloc_2:
        case IL_stloc_3:
            if( expectN(1, stat) )
            {
                DeclList locals = curProc->getLocals();
                if( stat->id >= locals.size() )
                {
                    error(stat, "the referenced local does not exist");
                    break;
                }
                Type* lhsT = deref(locals[stat->id]->getType());
                if( !assigCompat(lhsT,stat->args) )
                {
                    //assigCompat(lhsT,stat->args); // TEST
                    error(stat, "local variable type not compatible with value on stack");
                }
            }
            break;
        case IL_stvar:
            if( expectN(1, stat) )
            {
                Type* lhsT = deref(stat->d->getType());
                if( !assigCompat(lhsT,stat->args) )
                {
                    // assigCompat(lhsT,stat->args); // TEST
                    error(stat, "module variable type not compatible with value on stack");
                }
            }
            break;
        case IL_if:
            expectN(0, stat);
            stat = visitIfThenElse(stat);
            break;
        case IL_loop:
            expectN(0, stat);
            visitLoop(stat);
            if( !stat->hasExit )
                reachable = false;
            break;
        case IL_repeat:
            expectN(0, stat);
            visitRepeat(stat);
            break;
        case IL_raise:
            if( expectN(1, stat) && !deref(stat->args->getType())->isPointer() )
                error(stat, "raise expects a pointer");
            reachable = false;
            break;
        case IL_ret:
            if( inFinally )
                error(stat, "ret not allowed in a FINALLY section");
            if( curProc && curProc->getType() )
            {
                if( expectN(1, stat) && !assigCompat(deref(curProc->getType()), stat->args) )
                    error(stat,"return type incompatible with function type");
            }else
            {
                expectN(0, stat);
                if( curProc && curProc->getType() )
                    error(stat,"return requires a value");
            }
            reachable = false;
            break;
        case IL_stelem:
        case IL_stelem_i1:
        case IL_stelem_i2:
        case IL_stelem_i4:
        case IL_stelem_i8:
        case IL_stelem_r4:
        case IL_stelem_r8:
        case IL_stelem_ip:
        case IL_stelem_ipp:
            if( expectN(3, stat) )
            {
                Type* aptr = deref(stat->args->next->rhs->getType());
                if( aptr->kind != Type::Pointer )
                    error(stat,"first argument must be a pointer");
                Type* aos = deref(aptr->getType()); // array actually on stack
                if( aos->kind != Type::Array  )
                    error(stat,"first argument must be a pointer to array");

                Type* index = deref(stat->args->lhs->getType());
                if( !isInt32(index) )
                    error(stat,"second argument must be a 32 bit integer");

                Type* etOs = deref(aos->getType()); // element type on stack
                Type* refT = tokToBasicType(mdl, stat->kind);
                if( stat->kind == IL_stelem )
                    refT = deref(stat->d);

                if( etOs && !equal(etOs,refT) )
                    error(stat,"the element type on stack is not compatible with the required type");

                if( etOs == 0 )
                    etOs = refT;
                if( !assigCompat(etOs, stat->args->rhs) )
                    error(stat,"value on stack is not compatible with the element type");
            }
            break;
        case IL_stfld:
            if( expectN(2, stat) )
            {
                Type* objptr = deref(stat->args->lhs->getType());
                if( objptr->kind != Type::Pointer )
                    error(stat,"first argument must be a pointer");

                Type* objOs = deref(objptr->getType()); // object actually on stack
                if( objOs->kind != Type::Struct && objOs->kind != Type::Union && objOs->kind != Type::Object )
                    error(stat,"first argument must be a pointer to struct, union or object");

                Type* refObj = deref(stat->d->outer->getType());
                if( objOs && !equal(objOs, refObj) && !Type::isA(objOs,refObj) )
                    error(stat,"the pointer base type on stack is not compatible with the required type");

                Type* refFld = deref(stat->d->getType());
                if( !assigCompat(refFld, stat->args->rhs) )
                    error(stat,"value on stack is not compatible with the pointer base type");
            }
            break;
        case IL_strcpy:
            if( expectN(2, stat) )
            {
                Type* lhsT = deref(stat->args->lhs->getType());
                if( lhsT->kind != Type::Pointer )
                    error(stat,"first argument must be a pointer");
                Type* a = deref(lhsT->getType());
                if( a->kind != Type::Array || a->len == 0 || deref(a->getType())->kind != Type::CHAR )
                    error(stat,"first argument must be a pointer to an non-open char array");
                Type* rhsT = deref(stat->args->rhs->getType());
                if( rhsT->kind == Type::Pointer )
                {
                    a = deref(rhsT->getType());
                    if( a->kind != Type::Array || a->len != 0 || deref(a->getType())->kind != Type::CHAR )
                        error(stat,"second argument must be a pointer to an open char array or string literal");
                }else if( rhsT->kind != Type::StringLit )
                    error(stat,"second argument must be a pointer to an open char array or string literal");
            }
            break;
        case IL_stind:
        case IL_stind_i1:
        case IL_stind_i2:
        case IL_stind_i4:
        case IL_stind_i8:
        case IL_stind_r4:
        case IL_stind_r8:
        case IL_stind_ip:
        case IL_stind_ipp:
            if( expectN(2, stat) )
            {
                Type* ptrT = deref(stat->args->lhs->getType());
                if( ptrT->kind != Type::Pointer )
                    error(stat,"first argument must be a pointer");

                Type* baseOs = deref(ptrT->getType()); // pointer basetype on stack

                Type* refT = tokToBasicType(mdl, stat->kind);
                if( stat->kind == IL_stind )
                    refT = deref(stat->d->getType());

                if( baseOs && !equal(baseOs,refT) )
                    error(stat,"the pointer base type on stack is not compatible with the required type");
                if( baseOs == 0 )
                    baseOs = refT;
                if( !assigCompat(baseOs, stat->args->rhs) )
                {
                    //assigCompat(baseOs, stat->args->rhs); // TEST
                    error(stat,"value on stack is not compatible with the pointer base type");
                }
            }
            break;
        case IL_switch:
            expectN(0, stat);
            stat = visitSwitch(stat);
            break;
        case IL_while:
            expectN(0, stat);
            visitWhile(stat);
            break;
        case IL_sti:
        case IL_cli:
            expectN(0, stat);
            break;
        case IL_putreg:
            if( expectN(1, stat) )
            {
                const int lhs = (stat->id >> 16) & 0xffff;

                Type* rhsT = stat->args->getType();
                if( !rhsT->isInteger() && !rhsT->isPointer() )
                    error(stat, "expecting an integer or pointer value on stack");
                else if( rhsT->isInteger() )
                {
                    const int width = stat->args->getType()->getByteSize(8);
                    if( lhs != width )
                        error(stat, "the integer on the stack is incompatible with the register");
                }else // is pointer
                {
                    if( lhs != 0 )
                        error(stat, "the value on the stack is incompatible with the pointer register");
                }
            }
            break;

        default:
            error(stat, QString("unexpected statement operator '%1'").arg(s_opName[stat->kind]));
            break;
        }
#if 0
        // this assertion is not generally valid. E.g. "inc(i,off)" generates the following valid MIL:
        // ldvara i, ldvar off, stloc_0; after stloc_0 the stack is not expected to be empty!
        if( stat->kind != IL_pop // pop is a special statement after which the stack might not be empty
                && stat->kind != Statement::ExprStat && stack.size() != 0 )
            error(stat,QString("evaluation stack not empty after statement"));
#endif

        stat = nextStat(stat);
    }

    blockStack.pop_back();
}

Statement* Validator::visitIfThenElse(Statement* stat)
{
    Q_ASSERT( stat && stat->kind == IL_if );
    if( stat->e == 0 )
        error(stat,"empty if condition");
    visitExpr(stat->e);
    expectN(1, stat); // IF args points to the boolean expression,
    if( stat->args == 0 || !isInt32(deref(stat->args->getType())) )
        error(stat,"expecting a 32 bit result of boolean expression");
    visitStatSeq(stat->body);
    if( stat->next && stat->next->kind == IL_else )
    {
        stat = nextStat(stat);
        visitStatSeq(stat->body);
    }
    return stat;
}

void Validator::visitLoop(Statement* stat)
{
    Q_ASSERT( stat && stat->kind == IL_loop );
    loopStack.push_back(stat);
    visitStatSeq(stat->body);
    loopStack.pop_back();
}

void Validator::visitRepeat(Statement* stat)
{
    Q_ASSERT( stat && stat->kind == IL_repeat );
    visitStatSeq(stat->body);
    if( stat->e == 0 )
        error(stat,"empty repeat condition");
    visitExpr(stat->e);
    expectN(1, stat);
    if( stat->args && !isInt32(deref(stat->args->getType())) )
        error(stat,"expecting a 32 bit result of boolean expression");
}

Statement*Validator::visitSwitch(Statement* stat)
{
    Q_ASSERT( stat && stat->kind == IL_switch );
    visitExpr(stat->e);
    expectN(1, stat);
    if( stat->args == 0 )
        return stat; // already reported
    Type* t = deref(stat->args->getType());
    if( !isInt32(t) && !t->isInt64() )
        error(stat,"expecting a 32 or 64 bit integer expression");
    QSet<qint64> caseValues;
    while( stat->next && stat->next->kind == IL_case )
    {
        stat = nextStat(stat);
        Expression* e = stat->e;
        while( e )
        {
            Q_ASSERT( e->kind == IL_case );
            // stat->e is a list of integers, each as an Expression

            if (caseValues.contains(e->i))
                error(stat, QString("duplicate case value: %1").arg(e->i));
            caseValues.insert(e->i);
#if 0
            // there is no type information
            Type* tt = deref(e->getType());
            if( !isInt32(tt) && !tt->isInt64() )
                error(s,"expecting a 32 or 64 bit integer expression");
#endif
            e = e->next;
        }
        visitStatSeq(stat->body);
    }
    if( stat->next && stat->next->kind == IL_else )
    {
        stat = nextStat(stat);
        visitStatSeq(stat->body);
    }
    return stat;
}

void Validator::visitWhile(Statement* stat)
{
    Q_ASSERT( stat && stat->kind == IL_while );
    if( stat->e == 0 )
        error(stat,"empty while condition");
    visitExpr(stat->e);
    expectN(1, stat);
    if( stat->args && !isInt32(deref(stat->args->getType())) )
        error(stat,"expecting a 32 bit result of boolean expression");
    visitStatSeq(stat->body);
}

Statement*Validator::nextStat(Statement* stat)
{
    return stat->next;
}

static bool isPointer(Type* t)
{
    if( t == 0 )
        return false;
    else
        return t->isPointer();
}

static bool isInterface(Type* t)
{
    if( t == 0 )
        return false;
    else
        return t->kind == Type::Interface || t->kind == Type::DBLINTPTR || t->kind == Type::DBLNIL;
}

static bool isFunc(Type* t)
{
    if( t == 0 )
        return false;
    else
        return t->isFuncOnStack();
}

static bool isMeth(Type* t)
{
    if( t == 0 )
        return false;
    else
        return t->isMethOnStack();
}

Expression* Validator::visitExpr(Expression* e)
{
    while(e)
    {
        switch( e->kind )
        {
        case IL_add:
        case IL_div_un:
        case IL_div:
        case IL_mul:
        case IL_sub:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2);
                e->rhs = stackAt(-1);
                Type* lhs = deref(e->lhs->getType());
                Type* rhs = deref(e->rhs->getType());
                Type* t = 0;
                if( lhs->isInt64() && rhs->isInt64() )
                    t = mdl->getBasicType(Type::INT64);
                else if( isInt32(lhs) && isInt32(rhs) )
                    t = mdl->getBasicType(Type::INT32);
                else if( lhs->kind == Type::FLOAT32 && rhs->kind == Type::FLOAT32 )
                    t = mdl->getBasicType(Type::FLOAT32);
                else if( lhs->kind == Type::FLOAT64 && rhs->kind == Type::FLOAT64 )
                    t = mdl->getBasicType(Type::FLOAT64);
                else if( lhs->isFloat() && rhs->isFloat() )
                    t = mdl->getBasicType(Type::FLOAT64);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.pop_back();
                stack.last() = e;
            }
            break;
        case IL_and:
        case IL_or:
        case IL_xor:
        case IL_rem:
        case IL_rem_un:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2);
                e->rhs = stackAt(-1);
                Type* lhs = deref(e->lhs->getType());
                Type* rhs = deref(e->rhs->getType());
                Type* t = 0;
                if( lhs->isInt64() && rhs->isInt64() )
                    t = mdl->getBasicType(Type::INT64);
                else if( isInt32(lhs) && isInt32(rhs) )
                    t = mdl->getBasicType(Type::INT32);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.pop_back();
                stack.last() = e;
            }
            break;
        case IL_shl:
        case IL_shr_un:
        case IL_shr:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2); // value
                e->rhs = stackAt(-1); // shift amount
                Type* lhs = deref(e->lhs->getType());
                Type* rhs = deref(e->rhs->getType());
                Type* t = 0;
                if( lhs->isInt64() && rhs->isInt64() )
                    t = mdl->getBasicType(Type::INT64);
                else if( isInt32(lhs) && isInt32(rhs) )
                    t = mdl->getBasicType(Type::INT32);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.pop_back();
                stack.last() = e;
            }
            break;
        case IL_not:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1);
                Type* lhs = deref(e->lhs->getType());
                Type* t = 0;
                if( lhs->isInt64() )
                    t = mdl->getBasicType(Type::INT64);
                else if( isInt32(lhs) )
                    t = mdl->getBasicType(Type::INT32);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.last() = e;
            }
            break;
        case IL_neg:
        case IL_abs:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1);
                Type* lhs = deref(e->lhs->getType());
                Type* t = 0;
                if( lhs->isInt64() )
                    t = mdl->getBasicType(Type::INT64);
                else if( isInt32(lhs) )
                    t = mdl->getBasicType(Type::INT32);
                else if( lhs->kind == Type::FLOAT32 )
                    t = mdl->getBasicType(Type::FLOAT32);
                else if( lhs->kind == Type::FLOAT64 )
                    t = mdl->getBasicType(Type::FLOAT64);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.last() = e;
            }
            break;
        case IL_ldc_i4_0:
        case IL_ldc_i4_1:
        case IL_ldc_i4_2:
        case IL_ldc_i4_3:
        case IL_ldc_i4_4:
        case IL_ldc_i4_5:
        case IL_ldc_i4_6:
        case IL_ldc_i4_7:
        case IL_ldc_i4_8:
        case IL_ldc_i4_m1:
        case IL_ldc_i4_s:
        case IL_ldc_i4:
            e->setType(mdl->getBasicType(Type::INT32));
            stack.push_back(e);
            break;
        case IL_ldc_i8:
            e->setType(mdl->getBasicType(Type::INT64));
            stack.push_back(e);
            break;
        case IL_ldc_r4:
            e->setType(mdl->getBasicType(Type::FLOAT32));
            stack.push_back(e);
            break;
        case IL_ldc_r8:
            e->setType(mdl->getBasicType(Type::FLOAT64));
            stack.push_back(e);
            break;
        case IL_ldnull:
            e->setType(mdl->getBasicType(Type::NIL));
            stack.push_back(e);
            break;
        case IL_ldnull_ipp:
            e->setType(mdl->getBasicType(Type::DBLNIL));
            stack.push_back(e);
            break;
        case IL_ldstr:
            e->setType(mdl->getBasicType(Type::StringLit));
            stack.push_back(e);
            break;
        case IL_ldc_obj:
            e->setType(toType(e->c));
            stack.push_back(e);
            break;
        case IL_ldproc:
            if( e->d && (e->d->kind != Declaration::Procedure || e->d->typebound) )
                error(e, "expecting an unbound procedure");
            if( e->d && e->d->inline_ )
                error(e, "cannot take address of inline procedure");
            else if(e->d)
            {
                Type* pt = new Type();
                pt->kind = Type::Proc;
                pt->setType(e->d->getType());
                QList<Declaration*> params = e->d->getParams();
                for( int i = 0; i < params.size(); i++ )
                {
                    Declaration* p2 = new Declaration();
                    *p2 = *params[i];
                    p2->outer = 0;
                    p2->ownstype = false;
                    p2->next = 0;
                    pt->subs.append(p2);
                }
                e->setType(pt);
            }
            stack.push_back(e);
            break;
        case IL_ldmeth:
            {
                // expect the object instance pointer on the stack
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                Type* ot1 = deref(lhsT->getType());
                if( !((lhsT->kind == Type::Pointer && (ot1->kind == Type::Object || ot1->kind == Type::Struct)) || lhsT->kind == Type::Interface) )
                {
                    error(e, "expecting a pointer to object or interface on the stack");
                    break;
                }
                if( e->d && (e->d->kind != Declaration::Procedure || !e->d->typebound) )
                    error(e, "expecting a bound procedure");

                // TODO: check whether object on stack is compat with e->d

                if( e->d )
                {
                    Type* pt = new Type();
                    pt->kind = Type::Proc;
                    pt->typebound = true;
                    pt->subsborrowed = true;
                    pt->decl = e->d;
                    pt->setType(e->d->getType());
                    QList<Declaration*> params = e->d->getParams(false);
                    for( int i = 0; i < params.size(); i++ )
                        pt->subs.append(params[i]); // borrow params
                    e->setType(pt);
                } // else already reported

                stack.back() = e; // replace the stack top with methref
            }
            break;
        case IL_ldiface:
            {
                // expect the object instance pointer on the stack
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                Type* ot1 = deref(lhsT->getType());
                if( !(lhsT->kind == Type::Pointer && (ot1->kind == Type::Object || ot1->kind == Type::Struct)) )
                {
                    error(e, "expecting a pointer to object or record on the stack");
                    break;
                }
                if( e->d && (e->d->kind != Declaration::TypeDecl || deref(e->d->getType())->kind != Type::Interface) )
                    error(e, "expecting an interface");

                e->setType(e->d->getType());
                stack.back() = e; // replace the stack top with ldiface
            }
            break;
        case IL_sizeof:
            e->setType(mdl->getBasicType(Type::INT32));
            stack.push_back(e);
            break;
        case IL_conv_i1:
        case IL_conv_i2:
        case IL_conv_i4:
        case IL_conv_u1:
        case IL_conv_u2:
        case IL_conv_u4:
        case IL_cast_i4:
            if( !expectN(1,e) )
                break;
            e->lhs = stackAt(-1);
            if( e->kind == IL_cast_i4 && deref(e->lhs->getType())->getByteSize(8) > 4 )
                error(e, "value on stack has a different byte size than 4");
            e->setType(mdl->getBasicType(Type::INT32));
            stack.back() = e;
            break;
        case IL_conv_i8:
        case IL_conv_u8:
        case IL_cast_i8:
            if( !expectN(1,e) )
                break;
            e->lhs = stackAt(-1);
            if( e->kind == IL_cast_i8 && deref(e->lhs->getType())->getByteSize(8) != 8)
                error(e, "value on stack has a different byte size than 8");
            e->setType(mdl->getBasicType(Type::INT64));
            stack.back() = e;
            break;
        case IL_conv_r4:
        case IL_cast_r4:
            if( !expectN(1,e) )
                break;
            e->lhs = stackAt(-1);
            if( e->kind == IL_cast_r4 && deref(e->lhs->getType())->getByteSize(8) > 4 )
                error(e, "value on stack has a different byte size than 4");
            e->setType(mdl->getBasicType(Type::FLOAT32));
            stack.back() = e;
            break;
        case IL_conv_r8:
        case IL_cast_r8:
            if( !expectN(1,e) )
                break;
            e->lhs = stackAt(-1);
            if( e->kind == IL_cast_r8 && deref(e->lhs->getType())->getByteSize(8) != 8)
                error(e, "value on stack has a different byte size than 8");
            e->setType(mdl->getBasicType(Type::FLOAT64));
            stack.back() = e;
            break;
        case IL_castptr:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                if( lhsT->kind != Type::Pointer && !lhsT->isInteger() )
                {
                    error(e, "expecting a pointer or integer on the stack");
                    break;
                }
                Type* ptr = new Type();
                ptr->kind = Type::Pointer;
                if( e->d )
                    ptr->setType(e->d->getType());
                e->setType(ptr);
                stack.back() = e;
            }
            break;
#if 0
            // obsolete
        case IL_initobj:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                Type* t1 = deref(lhsT->getType());
                if( lhsT->kind != Type::Pointer ||
                        !(t1->kind == Type::Struct || t1->kind == Type::Union ||
                            t1->kind != Type::Object || t1->kind != Type::Array) ||
                         (t1->kind == Type::Array && t1->len == 0) )
                {
                    error(e, "expecting a pointer to struct, union, object or fixed size array on the stack");
                    break;
                }
                Type* t2 = deref(e->d);
                if( !equal(t2, t1) )
                {
                    error(e, "initobj type not compatible with type on the stack");
                    break;
                }
                stack.pop_back();
            }
            break;
#endif
        case IL_ceq:
        case IL_cgt_un:
        case IL_cgt:
        case IL_clt_un:
        case IL_clt:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2);
                e->rhs = stackAt(-1);
                Type* lhs = deref(e->lhs->getType());
                Type* rhs = deref(e->rhs->getType());
                Type* t = 0;
                if( (lhs->isInt64() && rhs->isInt64()) ||
                        (isInt32(lhs) && isInt32(rhs)) ||
                        (lhs->kind == Type::FLOAT32 && rhs->kind == Type::FLOAT32) ||
                        (lhs->kind == Type::FLOAT64 && rhs->kind == Type::FLOAT64) ||
                        (isInt32(lhs) && isPointer(rhs)) ||
                        (isPointer(lhs) && isInt32(rhs)) ||
                        (isPointer(lhs) && isPointer(rhs)) ||
                        (isInterface(lhs) && isInterface(rhs)) ||
                        (isFunc(lhs) && isFunc(rhs)) ||
                        (isMeth(lhs) && isMeth(rhs)))
                    t = mdl->getBasicType(Type::INT32);
                else
                    error(e, QString("the values on the stack are not compatible with the operation '%1'").arg(s_opName[e->kind]));
                e->setType(t);
                stack.pop_back();
                stack.last() = e;
            }
            break;
        case IL_getreg:
            switch( (e->id >> 16) & 0xff )
            {
            case 0:
                e->setType(mdl->getBasicType(Type::INTPTR));
                break;
            case 1:
                e->setType(mdl->getBasicType(Type::UINT8));
                break;
            case 2:
                e->setType(mdl->getBasicType(Type::UINT16));
                break;
            case 4:
                e->setType(mdl->getBasicType(Type::UINT32));
                break;
            case 8:
                e->setType(mdl->getBasicType(Type::UINT64));
                break;
            default:
                error(e, QString("operation '%1' has invalid argument %2").arg(s_opName[e->kind]).arg(e->id));
                break;
            }
            stack.push_back(e);
            break;
        case IL_ldarg_0:
        case IL_ldarg_1:
        case IL_ldarg_2:
        case IL_ldarg_3:
        case IL_ldarg_s:
        case IL_ldarg:
        case IL_ldarga_s:
        case IL_ldarga:
            {
                DeclList params = curProc->getParams();
                if( e->id >= params.size() )
                {
                    error(e, "the referenced parameter does not exist");
                    break;
                }
                Type* paramType = params[e->id]->getType();
                if( e->kind == IL_ldarga_s || e->kind == IL_ldarga )
                {
                    Type* ptr = new Type();
                    ptr->kind = Type::Pointer;
                    ptr->setType(paramType);
                    e->setType(ptr);
                }else
                    e->setType(paramType);
                stack.push_back(e);
            }
            break;
        case IL_ldloc_0:
        case IL_ldloc_1:
        case IL_ldloc_2:
        case IL_ldloc_3:
        case IL_ldloc_s:
        case IL_ldloc:
        case IL_ldloca_s:
        case IL_ldloca:
            {
                DeclList locals = curProc->getLocals();
                if( e->id >= locals.size() )
                {
                    error(e, "the referenced local variable does not exist");
                    break;
                }
                if( e->kind == IL_ldloca_s || e->kind == IL_ldloca )
                {
                    Type* ptr = new Type();
                    ptr->kind = Type::Pointer;
                    ptr->setType(locals[e->id]->getType());
                    e->setType(ptr);
                }else
                    e->setType(locals[e->id]->getType());
                stack.push_back(e);
            }
            break;
        case IL_ldelem_i1:
        case IL_ldelem_i2:
        case IL_ldelem_i4:
        case IL_ldelem_i8:
        case IL_ldelem_ip:
        case IL_ldelem_ipp:
        case IL_ldelem_r4:
        case IL_ldelem_r8:
        case IL_ldelem_u1:
        case IL_ldelem_u2:
        case IL_ldelem_u4:
        case IL_ldelem_u8:
        case IL_ldelem:
        case IL_ldelema:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2); // pointer to array
                e->rhs = stackAt(-1); // index
                Type* lhsT = deref(e->lhs->getType());
                Type* rhsT = deref(e->rhs->getType());
                Type* array = deref(lhsT->getType());
                if( lhsT->kind != Type::Pointer || array->kind != Type::Array || !rhsT->isInteger() )
                {
                    error(e, "expecting a pointer to array and an integer index on the stack");
                    break;
                }
                Type* et1 = tokToBasicType(mdl, e->kind);
                if( e->kind == IL_ldelem )
                    et1 = deref(e->d);
                Type* et2 = deref(array->getType());
                if( et1 && !equal(et1,et2) )
                {
                    error(e, "ldelem type not compatible with array element type on the stack");
                    break;
                }
                if( e->kind == IL_ldelema )
                {
                    Type* ptr = new Type();
                    ptr->kind = Type::Pointer;
                    ptr->setType(et2);
                    e->setType(ptr);
                }else
                    e->setType(et2);
                stack.pop_back();
                stack.back() = e;
            }
            break;
        case IL_ldfld:
        case IL_ldflda:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                Type* ot1 = deref(lhsT->getType());
                if( lhsT->kind != Type::Pointer ||
                        !(ot1->kind == Type::Struct || ot1->kind == Type::Union || ot1->kind == Type::Object) )
                {
                    error(e, "expecting a pointer to struct, union or object on the stack");
                    break;
                }
                Type* ft = deref(e->d);
                Q_ASSERT(e->d->outer);
                Type* ot2 = deref(e->d ? e->d->outer : 0);
                if( !equal(ot2, ot1) && !Type::isA(ot1, ot2) )
                {
                    error(e, "ldfld type not compatible with type on the stack");
                    break;
                }

                if( e->kind == IL_ldflda )
                {
                    Type* ptr = new Type();
                    ptr->kind = Type::Pointer;
                    ptr->setType(ft);
                    e->setType(ptr);
                }else
                    e->setType(ft);
                stack.back() = e;
            }
            break;
        case IL_ldvar:
        case IL_ldvara:
            {
                Type* varType = deref(e->d);
                if( e->kind == IL_ldvara )
                {
                    Type* ptr = new Type();
                    ptr->kind = Type::Pointer;
                    ptr->setType(varType);
                    e->setType(ptr);
                }else
                    e->setType(varType);
                stack.push_back(e);
            }
            break;
        case IL_ptroff:
            if( expectN(2,e) )
            {
                e->lhs = stackAt(-2); // pointer
                e->rhs = stackAt(-1); // offset
                Type* lhsT = deref(e->lhs->getType());
                Type* rhsT = deref(e->rhs->getType());
                if( lhsT->kind != Type::Pointer || !(rhsT->isInteger() || isInt32(rhsT) ) )
                {
                    error(e, "expecting a pointer and an integer offset on the stack");
                    break;
                }
                e->setType(lhsT);
                stack.pop_back();
                stack.back() = e;
            }
            break;
        case IL_ldind_i1:
        case IL_ldind_i2:
        case IL_ldind_i4:
        case IL_ldind_i8:
        case IL_ldind_ip:
        case IL_ldind_ipp:
        case IL_ldind_r4:
        case IL_ldind_r8:
        case IL_ldind_u1:
        case IL_ldind_u2:
        case IL_ldind_u4:
        case IL_ldind_u8:
        case IL_ldind:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // ptr
                Type* ptrT = deref(e->lhs->getType());
                if( ptrT->kind != Type::Pointer && ptrT->kind != Type::StringLit ) {
                    error(e, "expecting a pointer on the stack"); break;
                }
                Type* baseOnStack = deref(ptrT->getType());
                Type* baseInOp = tokToBasicType(mdl, e->kind);
                if( e->kind == IL_ldind )
                    baseInOp = deref(e->d);

                if( e->kind == IL_ldind &&
                        (baseOnStack->kind == Type::Array && baseOnStack->len == 0 &&
                            deref(baseOnStack->getType())->kind == Type::CHAR ||
                            ptrT->kind == Type::StringLit ) &&
                        baseInOp->kind == Type::Array && baseInOp->len != 0 &&
                            deref(baseInOp->getType())->kind == Type::CHAR )
                {
                    ; // ok to store an open char array or strlit in a non-open char array on stack.
                }else if( !equal(baseInOp, baseOnStack) )
                {
                    error(e, "ldind type not compatible with type on the stack");
                    break;
                }
                if( e->kind == IL_ldind )
                    e->setType(baseInOp);
                else
                    e->setType(baseOnStack);
                stack.back() = e;
            }
            break;
        case IL_newobj:
        case IL_newobj0:
        case IL_newobjgc:
            {
                Type* t = deref(e->d);
                Type* ptr = new Type();
                ptr->kind = Type::Pointer;
                ptr->setType(t);
                if( t->kind != Type::Struct && t->kind != Type::Union && t->kind != Type::Object &&
                        t->kind == Type::Array && t->len == 0)
                    error(e, "expecting a structured type of fixed size");
                ptr->objectInit = t->objectInit;
                ptr->pointerInit = t->pointerInit;
                e->setType(ptr);
                stack.push_back(e);
            }
            break;
        case IL_newarr:
        case IL_newarr0:
        case IL_newarrgc:
        case IL_newvla:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // numElems
                Type* lhsT = deref(e->lhs->getType());
                if( !isInt32(lhsT) )
                    error(e, "expecing an 32 bit integer on stack");
                Type* t = deref(e->d);
                Type* array = new Type();
                array->kind = Type::Array;
                array->objectInit = t->objectInit;
                array->pointerInit = t->pointerInit;
                array->setType(t);
                Type* ptr = new Type();
                ptr->kind = Type::Pointer;
                ptr->setType(array);
                ptr->objectInit = t->objectInit;
                ptr->pointerInit = t->pointerInit;
                e->setType(ptr);
                stack.back() = e;
            }
            break;
        case IL_isinst:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // ptr
                Type* lhsT = deref(e->lhs->getType());
                Type* obj = deref(lhsT->getType());
                if( lhsT->kind != Type::Pointer || !(obj->kind == Type::Object || obj->kind == Type::Struct) )
                {
                    error(e, "expecting a pointer to object on the stack");
                    break;
                }
                e->setType(mdl->getBasicType(Type::INT32));
                stack.back() = e;
            }
            break;
        case IL_dup:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1);
                e->setType(e->lhs->getType());
                stack.push_back(e);
            }
            break;
        case IL_nop:
            break;
        case IL_pcall:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1);
                stack.pop_back();
                Type* proc = 0;
                DeclList params;
                if( e->d && e->d->kind == Declaration::TypeDecl )
                {
                    proc = deref(e->d->getType());
                    if( proc->kind != Type::Proc || proc->typebound )
                    {
                        error(e, "expecting an unbound procedure type");
                        break;
                    }
                    if( proc->getType() )
                    {
                        error(e, "pcall requires a proper procedure");
                        break;
                    }
                    params = proc->subs;
                }else if( e->d && e->d->kind == Declaration::Procedure && !e->d->typebound )
                {
                    if( e->d->getType() )
                    {
                        error(e, "pcall requires a proper procedure");
                        break;
                    }
                    params = e->d->getParams();
                }else
                {
                    error(e, "expecting an unbound procedure type or procedure");
                    break;
                }
                Type* ftn = deref(e->lhs->getType());
                if( ftn->kind != Type::Proc || ftn->typebound )
                {
                    error(e, "expecting an unbound procedure type");
                    break;
                }
                if( ftn->getType() )
                {
                    error(e, "pcall requires a proper procedure");
                    break;
                }
                const int numOfParams = params.size();
                if( !expectN(numOfParams, e) )
                    break;
                for( int i = 0; i < numOfParams; ++i )
                    if( !assigCompat(deref(params[i]->getType()), stackAt(-numOfParams + i)) )
                        error(e, "actual argument not compatible with formal parameter");
                e->rhs = eatStack(numOfParams);
                e->setType(mdl->getBasicType(Type::INTPTR));
                stack.push_back(e);
            }
            break;
        case IL_calli:
        case IL_callmi:
            if( expectN(1,e) )
            {
                e->lhs = stackAt(-1); // func/methref
                stack.pop_back();
                Type* proc = deref(e->lhs->getType());
                if( e->kind == IL_callmi && !proc->typebound )
                {
                    // callmi got a synthetic bound proc type by ldmeth
                    error(e, "expecting a methref on the stack");
                    break;
                }else if(e->kind == IL_calli && proc->typebound)
                {
                    error(e, "expecting a function pointer on the stack");
                    break;
                }
                const int numOfParams = proc->subs.size();
                if( !expectN(numOfParams, e) )
                    break;

                e->rhs = eatStack(numOfParams);
                // TODO: check param compat?

                if(proc->getType())
                {
                    e->setType(proc->getType());
                    stack.push_back(e);
                }else // we're in a ExprStat which needs to be split
                    return e;
            }
            break;
        case IL_call:
        case IL_callvirt:
        case IL_callinst:
            {
                Declaration* proc = e->d;
                if( proc == 0 )
                    break; // reported elsewhere
                DeclList params = proc->getParams();
                const int numOfParams = params.size();
                if( !expectN(numOfParams, e) )
                    break;
                // TODO: check param compat? Check obj on stack compatible with method decl?

                if(e->kind == IL_callvirt || e->kind == IL_callinst )
                {

                    e->rhs = eatStack(numOfParams-1); // all true params without self
                    if( !stack.isEmpty() )
                        e->lhs = stack.takeLast(); // self
                    // else error already reported
                }else
                    e->rhs = eatStack(numOfParams);


                if(proc->getType())
                {
                    e->setType(proc->getType());
                    stack.push_back(e);
                }else // we're in a ExprStat which needs to be split
                    return e;
            }
            break;
        case IL_iif:
            {
                Expression* if_ = e->e;

                if( if_ == 0 || if_->next == 0 || if_->next->next == 0 || if_->next->next->next)
                    return 0; // already reported
                Q_ASSERT(if_ && if_->kind == IL_if && if_->next->kind == IL_then &&
                         if_->next->next->kind == IL_else &&
                         if_->next->next->next == 0); // no IL_end

                Expression* then_ = if_->next;
                Expression* else_ = if_->next->next;

                visitExpr(if_->e);
                if( !expectN(1, if_) )
                    break;
                if_->lhs = eatStack(1);
                if( !isInt32(deref(if_->lhs->getType())) )
                    error(e,"expecting a 32 bit result of boolean expression");

                visitExpr(then_->e);
                if( !expectN(1, then_) )
                    break;
                then_->lhs = eatStack(1);

                visitExpr(else_->e);
                if( !expectN(1, else_) )
                    break;
                else_->lhs = eatStack(1);

                e->setType(then_->lhs->getType());
                stack.push_back(e);
            }
            break;
        default:
            error(e, QString("unexpected expression operator '%1'").arg(s_opName[e->kind]));
            break;
        }

        if( e->next == 0 )
            return e;
        e = e->next;
    }
    return 0;
}

void Validator::error(Node *n, const QString & str)
{
    Error e;
    e.msg = str;
    switch(n->meta)
    {
    case Node::D:
        e.where = static_cast<Declaration*>(n)->toPath();
        break;
    case Node::S:
    case Node::E:
        Q_ASSERT(curProc);
        e.where = curProc->toPath();
        e.pc = calcPc(n);
        break;
    }
    errors << e;
}

static bool count(Expression* e, Node * n, int& pc)
{
    while(e)
    {
        pc++;
        if( e == n ) return true;
        if( e->kind == IL_iif )
        {
            Expression* if_ = e->e;
            if( count(if_->e, n, pc) ) return true;
            pc++; // then
            Expression* then_ = if_->next;
            if( then_ == n ) return true;
            if( count(then_->e, n, pc) ) return true;
            pc++; // elxe
            Expression* else_ = if_->next->next;
            if( else_ == n ) return true;
            if( count(else_->e, n, pc) ) return true;
            pc++; // end
        }

        e = e->next;
    }
    return false;
}

static bool count(Statement* s, Node * n, int& pc)
{
    while(s)
    {
        if( s->kind == Statement::ExprStat )
        {
            if( count(s->e, n, pc) ) return true;
        }else
        {
            pc++;
            if( s == n ) return true;
            switch( s->kind )
            {
            case IL_while:
                if( count(s->e, n, pc) ) return true;
                pc++; // do
                if( count(s->body, n, pc) ) return true;
                pc++; // end
                break;
            case IL_repeat:
                if( count(s->body, n, pc) ) return true;
                pc++; // until
                if( count(s->e, n, pc) ) return true;
                pc++; // end
                break;
            case IL_loop:
                if( count(s->body, n, pc) ) return true;
                pc++; // end
                break;
            case IL_if:
                if( count(s->e, n, pc) ) return true;
                pc++; // then
                if( count(s->body, n, pc) ) return true;
                if( s->next && s->next->kind == IL_else )
                {
                    s = s->next;
                    pc++; // else
                    if( s == n ) return true;
                    if( count(s->body, n, pc) ) return true;
                }
                pc++; // end
                break;
            case IL_switch:
                if( count(s->e, n, pc) ) return true;
                while( s->next && s->next->kind == IL_case )
                {
                    s = s->next;
                    pc++; // case
                    if( s == n ) return true;
                    if( count(s->body, n, pc) ) return true;
                }
                if( s->next && s->next->kind == IL_else )
                {
                    s = s->next;
                    pc++; // else
                    if( s == n ) return true;
                    if( count(s->body, n, pc) ) return true;
                }
                pc++; // end
                break;
            default:
                break;
            }
        }
        s = s->next;
    }
    return false;
}

int Validator::calcPc(Node * n)
{
    Q_ASSERT(curProc);
    int pc = 0;
    // first operation has pc 1!
    if( !count(curProc->body, n, pc) )
        pc = 0;
    return pc;
}

bool Validator::expectN(quint32 n, Expression* e)
{
    if( stack.size() < n )
    {
        error(e,QString("expecting %1 values on expression stack").arg(n));
        return false;
    }else
        return true;
}

bool Validator::expectN(quint32 n, Statement* stat)
{
    if( stack.size() < n )
    {
        error(stat,QString("expecting %1 values on expression stack").arg(n));
        return false;
    }else
    {
        stat->args = eatStack(n);
        return true;
    }
}

Expression*Validator::stackAt(int i) const
{
    if( i < 0 )
    {
        return stack[ stack.size() + i ];
    }else
        return stack[i];
}

Expression* Validator::eatStack(quint32 n)
{
    if( n == 1 )
    {
        // direct expression
        if( !stack.isEmpty() )
            return stack.takeLast();
        else
            return 0;
    }

    Expression* res = 0;

    // using one Argument expression for one or two arguments
    // stack: ..., arg1, arg2, arg3 (top)
    // statement->args->exp1{rhs=arg3, lhs=arg2}->exp2{rhs=arg1}
    while( !stack.isEmpty() && n > 0 )
    {
        Expression* a = new Expression();
        a->kind = (IL_op)Expression::Argument;
        a->rhs = stack.takeLast();
        n--;
        if( n && !stack.isEmpty() )
        {
           a->lhs = stack.takeLast();
           n--;
        }
        if( res == 0 )
        {
            res = a;
            newExprs.append(a);
        }else
            res->append(a);
    }

    return res;
}

Type*Validator::tokToBasicType(AstModel* mdl, int t)
{
    switch(t)
    {
    case IL_ldelem_i1:
    case IL_stelem_i1:
    case IL_ldind_i1:
    case IL_stind_i1:
    case IL_conv_i1:
        return mdl->getBasicType(Type::INT8);
    case IL_ldelem_i2:
    case IL_stelem_i2:
    case IL_ldind_i2:
    case IL_stind_i2:
    case IL_conv_i2:
        return mdl->getBasicType(Type::INT16);
    case IL_ldelem_i4:
    case IL_stelem_i4:
    case IL_ldind_i4:
    case IL_stind_i4:
    case IL_conv_i4:
    case IL_ldc_i4_0:
    case IL_ldc_i4_1:
    case IL_ldc_i4_2:
    case IL_ldc_i4_3:
    case IL_ldc_i4_4:
    case IL_ldc_i4_5:
    case IL_ldc_i4_6:
    case IL_ldc_i4_7:
    case IL_ldc_i4_8:
    case IL_ldc_i4_m1:
    case IL_ldc_i4_s:
    case IL_ldc_i4:
    case IL_cast_i4:
        return mdl->getBasicType(Type::INT32);
    case IL_ldelem_i8:
    case IL_stelem_i8:
    case IL_ldind_i8:
    case IL_stind_i8:
    case IL_conv_i8:
    case IL_ldc_i8:
    case IL_cast_i8:
        return mdl->getBasicType(Type::INT64);
    case IL_ldelem_ip:
    case IL_stelem_ip:
    case IL_ldind_ip:
    case IL_stind_ip:
        return mdl->getBasicType(Type::INTPTR);
    case IL_ldind_ipp:
    case IL_stind_ipp:
        return mdl->getBasicType(Type::DBLINTPTR);
    case IL_ldelem_r4:
    case IL_stelem_r4:
    case IL_ldind_r4:
    case IL_stind_r4:
    case IL_conv_r4:
    case IL_ldc_r4:
    case IL_cast_r4:
        return mdl->getBasicType(Type::FLOAT32);
    case IL_ldelem_r8:
    case IL_stelem_r8:
    case IL_ldind_r8:
    case IL_stind_r8:
    case IL_conv_r8:
    case IL_ldc_r8:
    case IL_cast_r8:
        return mdl->getBasicType(Type::FLOAT64);
    case IL_ldelem_u1:
    case IL_ldind_u1:
    case IL_conv_u1:
        return mdl->getBasicType(Type::UINT8);
    case IL_ldelem_u2:
    case IL_ldind_u2:
    case IL_conv_u2:
        return mdl->getBasicType(Type::UINT16);
    case IL_ldelem_u4:
    case IL_ldind_u4:
    case IL_conv_u4:
        return mdl->getBasicType(Type::UINT32);
    case IL_ldelem_u8:
    case IL_ldind_u8:
    case IL_conv_u8:
        return mdl->getBasicType(Type::UINT64);
    case IL_ldnull:
        return mdl->getBasicType(Type::NIL);
    case IL_ldnull_ipp:
        return mdl->getBasicType(Type::DBLNIL);
    case IL_ldstr:
        return mdl->getBasicType(Type::StringLit);
    default:
        return 0;
    }
}

static int is_float_range(double d) {
    return (fabs(d) <= FLT_MAX) && (fabs(d) >= FLT_MIN);
}

static int is_representable_as_float(double d) {
    if (!is_float_range(d))
        return 0;
    return (d == (double)(float)d);
}

void Validator::checkConstType(Declaration* d)
{
    Type* t = deref(d->getType());
    if( t == 0 || d->c == 0 || t->kind == Type::Generic )
        return;
    switch( d->c->kind )
    {
    case Constant::I:
        if( t->kind != Type::BOOL && t->kind != Type::CHAR )
            error(d, "the explicit type of an integer constant must be bool or char");
        break;
    case Constant::D:
    case Constant::S:
    case Constant::P:
        error(d, "a real, string or pointer constant cannot have an explicit type");
        break;
    default:
        break;
    }
}

Type*Validator::toType(Constant* c)
{
    if( c == 0 )
        return 0;
    switch( c->kind )
    {
    case Constant::D:
        if( is_representable_as_float(c->d) )
            return mdl->getBasicType(Type::FLOAT32);
        else
            return mdl->getBasicType(Type::FLOAT64);
    case Constant::I:
        if( c->i <= std::numeric_limits<qint32>::max() && c->i >= std::numeric_limits<qint32>::min())
            return mdl->getBasicType(Type::INT32);
        else
            return mdl->getBasicType(Type::INT64);
    case Constant::S:
        return mdl->getBasicType(Type::StringLit);
    case Constant::B:
        return mdl->getBasicType(Type::ByteArrayLit);
    case Constant::P:
        return mdl->getBasicType(Type::INTPTR);
    case Constant::R:
        return deref(c->r->getType());
    case Constant::C:
        return deref(c->c->type);
    default:
        return 0;
   }
}

bool Validator::equal(Type* lhs, Type* rhs)
{
    if( lhs == 0 || rhs == 0 )
        return false;
    if( lhs == rhs )
        return true;
    if( isInt32(lhs) && isInt32(rhs) )
        return true;
    if( lhs->isInt64() && rhs->isInt64() )
        return true;
    if( lhs->kind == Type::CHAR && rhs->kind == Type::CHAR )
        return true;
    if( lhs->kind == Type::FLOAT32 && rhs->kind == Type::FLOAT32 )
        return true;
    if( (lhs->kind == Type::INTPTR && rhs->kind == Type::INTPTR) ||
            (lhs->kind == Type::Pointer && rhs->kind == Type::INTPTR) ||
            (lhs->kind == Type::INTPTR && rhs->kind == Type::Pointer) ||
            (lhs->kind == Type::Proc && !lhs->typebound && rhs->kind == Type::INTPTR) ||
            (lhs->kind == Type::INTPTR && rhs->kind == Type::Proc && !rhs->typebound) )
        return true; // happens for ldind_ip, stind_ip, which we cannot check more precisely
    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer )
        return lhs->volatile_ == rhs->volatile_ && equal(deref(lhs->getType()), deref(rhs->getType()));
    if( lhs->kind == Type::Array && rhs->kind == Type::Array && lhs->len == rhs->len )
        return equal(deref(lhs->getType()), deref(rhs->getType()));
    if( (lhs->kind == Type::DBLINTPTR && rhs->kind == Type::Interface) ||
            (lhs->kind == Type::Interface && rhs->kind == Type::DBLINTPTR) )
        return true;
    if( (lhs->kind == Type::DBLINTPTR && rhs->kind == Type::Proc && rhs->typebound) ||
            (lhs->kind == Type::Proc && lhs->typebound && rhs->kind == Type::DBLINTPTR) )
        return true;
    if( lhs->kind == Type::Proc && rhs->kind == Type::Proc )
    {
        // TODO: this is not yet specified! see "Matching formal parameter lists" and "Matching result types" in MIC spec
        if( lhs->typebound != rhs->typebound )
            return false;
        if( lhs->subs.size() != rhs->subs.size() )
            return false;
        for( int i = 0; i < lhs->subs.size(); i++ )
            if( !equal(deref(lhs->subs[i]->getType()), deref(rhs->subs[i]->getType()) ) )
                return false;
        if( !equal(deref(lhs->getType()),deref(rhs->getType() ) ) )
            return false;
        return true;
    }
    return false;
}

bool Validator::assigCompat(Type* lhs, Type* rhs)
{
    if( lhs == 0 || rhs == 0 )
        return false;
    if( equal(lhs,rhs) )
        return true;
    if( (lhs->kind == Type::Pointer || lhs->kind == Type::INTPTR || (lhs->kind == Type::Proc && !lhs->typebound)) && rhs->kind == Type::NIL )
        return true;
    if( (lhs->kind == Type::Interface || lhs->kind == Type::DBLINTPTR || (lhs->kind == Type::Proc && lhs->typebound)) && rhs->kind == Type::DBLNIL )
        return true;

    if( lhs->kind == Type::Pointer && deref(lhs->getType())->kind == Type::Struct &&
            rhs->kind == Type::Pointer && deref(rhs->getType())->kind == Type::Struct )
    {
        Type* lstruct = deref(lhs->getType());
        Type* rstruct = deref(rhs->getType());
        while( rstruct && !rstruct->subs.isEmpty() && deref(rstruct->subs.first()->getType())->kind == Type::Struct )
        {
            Type* sub = deref(rstruct->subs.first()->getType());
            if( equal(lstruct, sub) )
                return true;
            rstruct = sub;
        }
    }

    if( lhs->kind == Type::Proc && rhs->kind == Type::Proc )
    {
        if( lhs->typebound != rhs->typebound )
            return false;
        if( lhs->subs.size() != rhs->subs.size() )
            return false;
        for( int i = 0; i < lhs->subs.size(); i++ )
            if( !equal(deref(lhs->subs[i]->getType()), deref(rhs->subs[i]->getType()) ) )
                return false;
        if( !equal(deref(lhs->getType()),deref(rhs->getType() ) ) )
            return false;
        return true;
    }

    if( lhs->kind == Type::Object && rhs->kind == Type::Object && Type::isA(rhs, lhs) )
        return true;

    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer )
    {
        Type* lhsT = deref(lhs->getType());
        Type* rhsT = deref(rhs->getType());
        if( lhsT->kind == Type::Any )
            return true;
        if( rhs->volatile_ && !lhs->volatile_ )
            return false; // a pointer to volatile only goes to a pointer to volatile
        if( lhsT->kind == Type::Array && rhsT->kind == Type::Array && lhsT->len == 0 && equal(deref(lhsT->getType()), deref(rhsT->getType()) ) )
            return true;
        return assigCompat(lhsT, rhsT );
    }
    if( lhs->kind == Type::Pointer && rhs->kind == Type::StringLit )
    {
        Type* lhsT = deref(lhs->getType());
        return lhsT->kind == Type::Array && lhsT->len == 0 &&
                deref(lhsT->getType())->kind == Type::CHAR;
    }

    return false;
}

bool Validator::assigCompat(Type* lhs, Expression* rhs)
{
    switch( rhs->kind )
    {
    case IL_ldproc:
    case IL_ldmeth:
    case IL_ldiface:
        return assigCompat(lhs, rhs->d);
    case IL_castptr:
    case IL_call:
    case IL_calli:
    case IL_callvirt:
    case IL_callinst:
    case IL_callmi:
    case IL_isinst:
    case IL_ldelem:
    case IL_ldelema:
    case IL_ldfld:
    case IL_ldflda:
    case IL_ldind:
    case IL_ldvar:
    case IL_ldvara:
    case IL_newarr:
    case IL_newarr0:
    case IL_newarrgc:
    case IL_newvla:
    case IL_newobj:
    case IL_newobj0:
    case IL_newobjgc:
    case IL_sizeof:
    case IL_ptroff:
    default:
        return assigCompat(lhs, deref(rhs->getType()));
    }
}

bool Validator::assigCompat(Type* lhs, Declaration* rhs)
{
    if( lhs->kind == Type::Proc && rhs->kind == Declaration::Procedure )
    {
        if( lhs->typebound != rhs->typebound )
            return false;
        DeclList params = rhs->getParams(false);
        if( lhs->subs.size() != params.size() )
            return false;
        for( int i = 0; i < params.size(); i++ )
            if( !equal(deref(lhs->subs[i]->getType()), deref(params[i]->getType()) ) )
                return false;
        if( !equal(deref(lhs->getType()),deref(rhs->getType() ) ) )
            return false;
        return true;
    }
    return assigCompat(lhs, deref(rhs->getType() ) );
}

bool Validator::checkIfObjectInit(Type* t)
{
    switch(t->kind)
    {
    case Type::Array:
        if( deref(t->getType())->kind == Type::Object )
            return true;
        break;
    case Type::Struct:
        foreach( Declaration* d, t->subs )
        {
            if( d->kind == Declaration::Field && deref(d->getType())->kind == Type::Object )
                return true;
        }
        return false;
    case Type::Union:
        return false;
    case Type::Object:
        return true;
    case Type::NameRef: {
        Type* t2 = deref(t);
        if( t == t2 )
            return false;
        return checkIfObjectInit(t2);
    }
    default:
        return false;
    }
    return false;
}

bool Validator::checkIfPointerInit(Type* t)
{
    if( !needsPointerInit )
        return false;
    switch(t->kind)
    {
    case Type::Array:
        if( deref(t->getType())->kind == Type::Pointer )
            return true;
        break;
    case Type::Struct:
    case Type::Union:
    case Type::Object:
        foreach( Declaration* d, t->subs )
        {
            if( d->kind == Declaration::Field && deref(d->getType())->kind == Type::Pointer )
                return true;
        }
        return false;
    case Type::NameRef:
        return checkIfObjectInit(deref(t)); // TODO: looks like a bug!
    default:
        return false;
    }
    return false;
}

int Validator::findLabel(const char* name) const
{
    for( int i = 0; i < labels.size(); i++ )
    {
        if( labels[i].name->name == name )
            return i;
    }
    return -1;
}

bool Validator::fallsThrough(Statement* stat)
{
    bool reachable = true;
    while(stat)
    {
        if( stat->kind == IL_label )
            reachable = true;

        if( reachable )
        {
            switch( stat->kind )
            {
            case IL_ret:
            case IL_raise:
            case IL_goto:
                reachable = false;
                break;
            case IL_exit:
                reachable = false;
                break;
            case IL_if: {
                const bool thenFalls = fallsThrough(stat->body);
                bool elseFalls = true;

                Statement* nextStat = stat->next;
                if (nextStat && nextStat->kind == IL_else) {
                    elseFalls = fallsThrough(nextStat->body);
                    stat = nextStat;
                }
                reachable = thenFalls || elseFalls;
                break;
            }
            case IL_switch: {
                bool anyCaseFalls = false;
                bool hasElse = false;
                Statement* nextStat = stat->next;

                while (nextStat && nextStat->kind == IL_case) {
                    if (fallsThrough(nextStat->body)) anyCaseFalls = true;
                    stat = nextStat;
                    nextStat = stat->next;
                }
                if (nextStat && nextStat->kind == IL_else) {
                    hasElse = true;
                    if (fallsThrough(nextStat->body)) anyCaseFalls = true;
                    stat = nextStat;
                }
                reachable = anyCaseFalls || !hasElse;
                break;
            }
            case IL_loop:
                reachable = stat->hasExit;
                break;
            case IL_while:
            case IL_repeat:
                fallsThrough(stat->body);
                reachable = true;
                break;
            default:
                break;
            }
        }else
        {
            if( stat->kind == IL_if )
            {
                Statement* nextStat = stat->next;
                if (nextStat && nextStat->kind == IL_else)
                    stat = nextStat;
            }else if( stat->kind == IL_switch )
            {
                Statement* nextStat = stat->next;
                while (nextStat && nextStat->kind == IL_case) {
                    stat = nextStat;
                    nextStat = stat->next;
                }
                if( nextStat && nextStat->kind == IL_else )
                    stat = nextStat;
            }
        }

        stat = stat->next;
    }
    return reachable;
}

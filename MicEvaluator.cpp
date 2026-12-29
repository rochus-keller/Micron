/*
** Copyright (C) 2024 Rochus Keller (me@rochus-keller.ch)
**
** This file is part of the Micron language project.
**
**
** GNU Lesser General Public License Usage
** This file may be used under the terms of the GNU Lesser
** General Public License version 2.1 or version 3 as published by the Free
** Software Foundation and appearing in the file LICENSE.LGPLv21 and
** LICENSE.LGPLv3 included in the packaging of this file. Please review the
** following information to ensure the GNU Lesser General Public License
** requirements will be met: https://www.gnu.org/licenses/lgpl.html and
** http://www.gnu.org/licenses/old-licenses/lgpl-2.1.html.
*/

#include "MicEvaluator.h"
#include "MilEmitter.h"
#include "MicBuiltins.h"
#include "MicToken.h"
#include <bitset>
#include <QtDebug>
using namespace Mic;

static bool isPointerOrProc(Type* t)
{
    return t && (t->kind == Type::Pointer || t->kind == Type::Proc);
}

bool Evaluator::evaluate(Expression* e, bool assureOnMilStack)
{
    err.clear();
    if( e == 0 )
        return true; // ok, error reported earlier
    if( !recursiveRun(e) )
        return false;
    if(assureOnMilStack)
        assureTopOnMilStack(false, e->pos);
    return err.isEmpty();
}

bool Evaluator::unaryOp(quint8 op, const RowCol& pos)
{
    err.clear();
    if( stack.isEmpty() )
        return error("nothing on the stack",pos);

    Value& v = stack.back();
    switch( op )
    {
    case Expression::Not:
        notOp(v, pos);
        break;
    case Expression::Plus:
        // this is a no-op; if a number conversion is required, it is done by preceding autoconv
        // unaryPlusOp(v, pos);
        break;
    case Expression::Minus:
        unaryMinusOp(v, pos);
        break;
    default:
        Q_ASSERT(false);
        // NOTE: @ is directly handled in the parser
        break;
    }
    return err.isEmpty();
}

Type*Evaluator::smallestUIntType(const QVariant& v) const
{
    const quint64 u = v.toULongLong();
    if( u <= Type::getMax(Type::UINT8).toULongLong() )
        return mdl->getType(Type::UINT8);
    else if( u <= Type::getMax(Type::UINT16).toULongLong() )
        return mdl->getType(Type::UINT16);
    else if( u <= Type::getMax(Type::UINT32).toULongLong() )
        return mdl->getType(Type::UINT32);
    else
        return mdl->getType(Type::UINT64);
}

Type*Evaluator::smallestIntType(const QVariant& v) const
{
    const qint64 i = v.toLongLong();
    if( i >= Type::getMin(Type::INT8).toLongLong() && i <= Type::getMax(Type::INT8).toLongLong() )
        return mdl->getType(Type::INT8);
    else if( i >= Type::getMin(Type::INT16).toLongLong() && i <= Type::getMax(Type::INT16).toLongLong() )
        return mdl->getType(Type::INT16);
    else if( i >= Type::getMin(Type::INT32).toLongLong() && i <= Type::getMax(Type::INT32).toLongLong() )
        return mdl->getType(Type::INT32);
    else
        return mdl->getType(Type::INT64);
}

bool Evaluator::bindUniInt(Expression * e, bool isSigned) const
{
    if( e && e->hasConstValue() && e->getType() && e->getType()->kind == Type::UniInt )
    {
        const QVariant v = e->getConstValue(); // val holds a Declaration* if e is a ConstDecl
        e->setType(isSigned ? smallestIntType(v) : smallestUIntType(v));
        return true;
    }else
        return false;
}

bool Evaluator::binaryOp(quint8 op, const RowCol& pos)
{
    err.clear();
    if( stack.size() < 2 )
    {
        return error("expecting two values on the stack",pos);
    }
    Value rhs = stack.takeLast();
    Value lhs = stack.takeLast();

    switch( op )
    {
    // Arith
    case Expression::Mul:
    case Expression::Fdiv:
    case Expression::Div:
    case Expression::Mod:
    case Expression::Add:
    case Expression::Sub:
        stack.push_back(arithOp(op,lhs,rhs, pos));
        break;
    // Logic
    case Expression::And:
    case Expression::Or:
        stack.push_back(logicOp(op,lhs,rhs, pos));
        break;
    // Relation
    case Expression::Eq:
    case Expression::Neq:
    case Expression::Lt:
    case Expression::Leq:
    case Expression::Gt:
    case Expression::Geq:
        stack.push_back(relationOp(op, lhs,rhs, pos));
        break;
    case Expression::In:
        stack.push_back(inOp(lhs,rhs, pos));
        break;
    case Expression::Is:
        stack.push_back(isOp(lhs,rhs, pos));
        break;
    default:
        Q_ASSERT(false);
    }
    return err.isEmpty();
}

bool Evaluator::prepareRhs(Type* lhs, bool assig, const RowCol& pos)
{
    err.clear();
    if( stack.size() < 1 )
    {
        return error("expecting a value on the stack",pos);
    }

    const Value& rhs = stack.back();

    if( rhs.mode == Value::TypeDecl )
    {
        return error("a type declaration cannot be used as a value",pos);
    }

    // make sure also a string literal is put on the stack by value
    if( !assig && lhs && lhs->kind == Type::Array && lhs->len && lhs->getType()->kind == Type::CHAR &&
            (rhs.type->kind == Type::StrLit ||
             rhs.ref && rhs.type->kind == Type::Array && rhs.type->len == 0 &&
                rhs.type->getType()->kind == Type::CHAR))
    {
        // Tv is a non-open array of CHAR, Te is a string literal, or an open array of CHAR;
        if( !assureTopOnMilStack(false, pos) )
            return false;
        out->line_(pos);
        out->ldind_(toQuali(lhs));
    }else if( lhs && lhs->kind == Type::Array && lhs->len &&
              rhs.type->kind == Type::Array && rhs.type->len > 0 && rhs.ref )
    {
        // copy rhs non-open array ref by value to stack to copy to non-open lhs array
        Q_ASSERT( lhs->len == rhs.type->len );
        if( !assureTopOnMilStack(false, pos) )
            return false;
        out->line_(pos);
        out->ldind_(toQuali(lhs));
    }else if( lhs && lhs->kind == Type::CHAR && rhs.type->kind == Type::StrLit )
    {
        out->line_(pos);
        out->ldc_i4(quint8(dequote(rhs.val.toByteArray())[0]));
    }else if( lhs && lhs->isByteArray() && rhs.type->kind == Type::ByteArrayLit )
    {
        // a byte array literal is saved on the stack the same way as an array constructor
        Mil::ConstrLiteral obj;
        obj.typeRef = toQuali(lhs);
        QVector<QVariant> arr(lhs->len); // automatically zeroed
        const QByteArray str = rhs.val.toByteArray();
        if(str.size() > arr.size())
            return false; // already reported
        for( int i = 0; i < str.size(); i++ )
            arr[i] = QVariant::fromValue((char)str[i]);
        for( int i = str.size(); i < arr.size(); i++ )
            arr[i] = QVariant::fromValue((char)0);
        obj.data = QVariant::fromValue(arr.toList());
        out->line_(pos);
        out->ldc_obj(obj);
    }else if( lhs && lhs->kind == Type::Proc && rhs.mode == Value::Procedure )
    {
        Declaration* proc = rhs.val.value<Declaration*>();
        Q_ASSERT(proc);
        if( proc->inline_ )
        {
            return error("cannot take address of INLINE procedure", pos);
        }
        out->line_(pos);
        out->ldproc_(toQuali(proc));
    }else if( lhs && lhs->kind == Type::Proc && (rhs.mode == Value::Method || rhs.mode == Value::IntfMeth) )
    {
        Declaration* proc = rhs.val.value<Declaration*>();
        Q_ASSERT(proc);
        if( proc->inline_ )
        {
            return error("cannot take address of INLINE procedure", pos);
        }
        if( !lhs->typebound )
        {
            return error( "cannot assign method to procedure type", pos);
        }
        const Mil::Trident trident = qMakePair(toQuali(proc->outer),proc->name);
        out->line_(pos);
        out->ldmeth_(trident);
    }else if( lhs && lhs->kind == Type::Interface && rhs.type && rhs.type->kind == Type::Nil )
    {
        assureTopOnMilStack(false, pos); // this is required otherwise ldnull_ipp is missing in the output
    }else if( lhs && lhs->kind == Type::Interface && rhs.type && rhs.type->kind != Type::Interface )
    {
        if( rhs.type->kind != Type::Pointer || rhs.type->getType() == 0
                || !(rhs.type->getType()->kind == Type::Object || rhs.type->getType()->kind == Type::Record) )
        {
            return error("expecting pointer to object or record",pos);
        }
        out->line_(pos);
        out->ldiface_(toQuali(lhs));
    }else
    {
        Q_ASSERT( &rhs == &stack.back() );
        Type* t = rhs.type;
        if( !assureTopOnMilStack(false, pos) ) // modifies stack.back() i.e. rhs
            return false;
        adjustNumType(t,lhs);
    }

    return true;
}

static inline Mil::Quali coreName(const QByteArray& proc)
{
    Mil::Quali res;
    res.first = Token::getSymbol("MIC$");
    res.second = Token::getSymbol(proc);
    return res;
}

bool Evaluator::assign(const RowCol& pos)
{
    err.clear();
    if( stack.size() < 2 )
    {
        return error("expecting two values on the stack",pos);
    }

    if( !prepareRhs( stack[stack.size()-2].type, true, pos ) )
        return false;

    Value rhs = stack.takeLast();
    Value lhs = stack.takeLast();

    if( !lhs.ref && lhs.type && lhs.type->kind == Type::Pointer )
    {
        lhs.ref = true;
        lhs.type = lhs.type->getType();
    }

    if( !lhs.ref )
        return false; // error reported elsewhere

    out->line_(pos);

    if( lhs.type->kind == Type::Array )
    {
        if( lhs.type->getType()->kind == Type::CHAR && lhs.type->len != 0 )
        {
            // special case: lhs is non-open char array and rhs is either open char array or string literal
            if( rhs.type->kind == Type::Array && rhs.type->getType()->kind == Type::CHAR && rhs.type->len == 0 )
            {
                Q_ASSERT(rhs.ref);
                out->strcpy_();
                return err.isEmpty();
            }else if( rhs.type->kind == Type::StrLit )
            {
                out->strcpy_();
                return err.isEmpty();
            }
        } // else copy memory block TODO
    }

    stind(lhs.type, pos);

    return err.isEmpty();
}

bool Evaluator::assign(Expression* lhs, Expression* rhs, const RowCol& pos)
{
    if( rhs == 0 )
        return true; // reported elswhere

    Declaration* cp = getCurProc();
    if( lhs->kind == Expression::ModuleVar && cp && cp->invar )
        return error("INVAR procedures cannot access module variables", lhs->pos);

    if( lhs->getType() && lhs->getType()->isCharArray() && lhs->getType()->len != 0  &&
            ( (rhs->getType() && rhs->getType()->isCharArray() && rhs->getType()->len == 0) ||
               rhs->getType()->kind == Type::StrLit ) )
        return stind(lhs, rhs, pos);

    if( rhs->getType() && rhs->getType()->kind == Type::Nil && lhs->getType() && lhs->getType()->isCompoundPointer())
        Q_ASSERT( rhs->val.toInt() == 2 ); // set in Parser2::literal

    switch( lhs->kind )
    {
    case Expression::Index:
        return stelem(lhs, rhs, pos);
    case Expression::FieldSelect:
        return stfld(lhs, rhs, pos);
    case Expression::LocalVar:
        if( !evaluate(rhs) ) // value
            return false;
        if( !prepareRhs( lhs->getType(), true, pos ) )
            return false;
        stack.takeLast();
        out->line_(pos);
        out->stloc_(lhs->val.toUInt());
        break;
    case Expression::Param:
        if( !evaluate(rhs) ) // value
            return false;
        if( !prepareRhs( lhs->getType(), true, pos ) )
            return false;
        stack.takeLast();
        out->line_(pos);
        out->starg_(lhs->val.toUInt());
        break;
    case Expression::ModuleVar:
        if( !evaluate(rhs) ) // value
            return false;
        if( !prepareRhs( lhs->getType(), true, pos ) )
            return false;
        stack.takeLast();
        out->line_(pos);
        out->stvar_(lhs->val.value<Qualident>());
        break;
    default:
        return stind(lhs, rhs, pos);
    }
    return true;
}

bool Evaluator::derefPointer(bool byVal, const RowCol& pos)
{
    err.clear();
    if( stack.isEmpty() )
    {
        return error("expecting a value on the stack",pos);
    }

    Value v = stack.takeLast();

    if( v.type == 0 || v.type->kind != Type::Pointer || v.ref )
    {
        qCritical() << "Evaluator::derefPointer value on stack is not a pointer or is a value reference";
        return false; // already reported
    }

    if( v.isConst() )
    {
        // here we only come from a pointer literal
        Q_ASSERT( v.val.canConvert<Mil::PointerLiteral>() );
        if( !byVal )
        {
            // keep the verbatim pointer literal on stack
            stack.push_back(v);
            return err.isEmpty(); // just leave pointer literal on stack
        }
        // else push the pointer and let derefValue fetch
        pushMilStack(v, pos);
        v.mode = Value::Val;
    }

    v.type = v.type->getType();
    v.ref = true;

    // don't copy char arrays to stack by value eagerly to support relation ops
    if( v.type->isCharArray() && byVal )
        byVal = false;

    stack.push_back(v);

    if( byVal )
        derefValue(pos); // actually do it, because we need a value, not an lvalue

    return err.isEmpty();
}

bool Evaluator::derefValue(const RowCol& pos)
{
    err.clear();
    if( stack.isEmpty() )
    {
        return error("expecting a value on the stack", pos);
    }
    Value v = stack.takeLast();
    if( v.isConst() || !v.ref || v.type == 0 )
    {
        return error("expecting a non const reference on the stack",pos);
    }
    Q_ASSERT(!v.isConst());
    Q_ASSERT(v.ref && v.type);
    v.ref = false;
    switch(v.type->kind)
    {
    case Type::BOOL:
    case Type::CHAR:
    case Type::UINT8:
        out->ldind_(Mil::EmiTypes::U1);
        break;
    case Type::UINT16:
        out->ldind_(Mil::EmiTypes::U2);
        break;
    case Type::UINT32:
    case Type::SET:
        out->ldind_(Mil::EmiTypes::U4);
        break;
    case Type::UINT64:
        out->ldind_(Mil::EmiTypes::U8);
        break;
    case Type::INT8:
        out->ldind_(Mil::EmiTypes::I1);
        break;
    case Type::INT16:
        out->ldind_(Mil::EmiTypes::I2);
        break;
    case Type::INT32:
    case Type::ConstEnum:
        out->ldind_(Mil::EmiTypes::I4);
        break;
    case Type::INT64:
        out->ldind_(Mil::EmiTypes::I8);
        break;
    case Type::FLT32:
        out->ldind_(Mil::EmiTypes::R4);
        break;
    case Type::FLT64:
        out->ldind_(Mil::EmiTypes::R8);
        break;
    case Type::Pointer:
        out->ldind_(Mil::EmiTypes::IntPtr);
        break;
    case Type::Proc:
        if( v.type->typebound )
            out->ldind_(Mil::EmiTypes::IPP);
        else
            out->ldind_(Mil::EmiTypes::IntPtr);
        break;
    case Type::Interface:
        out->ldind_(Mil::EmiTypes::IPP);
        break;
    case Type::Record:
    case Type::Object:
    case Type::Array:
    case Type::Generic:
        out->ldind_(toQuali(v.type));
        break;
    default:
        return false;
    }

    stack.push_back(v);
    return err.isEmpty();
}

void Evaluator::assureTopIsValue(const RowCol& pos)
{
    if( stack.isEmpty() )
        return;
    Value& v = stack.back();
    if( v.ref )
        derefValue(pos);
}

bool Evaluator::desigField(Declaration* field, bool byVal, const RowCol& pos)
{
    err.clear();
    if( stack.size() < 1 )
    {
        return error("expecting a value on the stack",pos);
    }
    Value lhs = stack.takeLast(); // record reference

    // TODO: desig const record

    if( !(lhs.ref && lhs.type && (lhs.type->kind == Type::Record || lhs.type->kind == Type::Object)) )
        return false;

    Q_ASSERT(field);
    out->line_(pos);
    Mil::Trident td;
    if( field->kind == Declaration::Variant )
    {
        // add indirection via $ field which represents the variant part of the record
        td = qMakePair(toQuali(lhs.type),Token::getSymbol("$"));
        out->ldflda_(td);
        Qualident q = toQuali(lhs.type);
        q.second = Token::getSymbol(q.second+"$Var$");
        td = qMakePair( q,field->name);
    }else
        td = qMakePair(toQuali(lhs.type),field->name);

#if 1
    // don't copy char arrays to stack by value eagerly to support relation ops
    if( byVal && field->getType() && field->getType()->isCharArray() )
        byVal = false;
#endif

    if( byVal )
        out->ldfld_(td);
    else
        out->ldflda_(td);

    Value res;
    res.ref = !byVal;
    res.type = field->getType();
    res.visi = 0;
    res.mode = Value::Val;
    stack.push_back(res);

    return err.isEmpty();
}

bool Evaluator::desigVar(bool byVal, const RowCol& pos)
{
    err.clear();
    if( stack.isEmpty() )
    {
        return error("expecting a value on the stack",pos);
    }
    Value v = stack.takeLast();

#if 1
    // don't copy char arrays to stack by value eagerly to support relation ops
    if( byVal && v.type && v.type->isCharArray() )
        byVal = false;
#endif

    out->line_(pos);
    if( byVal )
        switch( v.mode )
        {
        case Value::VarDecl:
            out->ldvar_(v.val.value<Qualident>());
            break;
        case Value::LocalDecl:
            out->ldloc_(v.val.toInt());
            break;
        case Value::ParamDecl:
            out->ldarg_(v.val.toInt());
            break;
        default:
            Q_ASSERT(false);
        }
    else
        switch( v.mode )
        {
        case Value::VarDecl:
            out->ldvara_(v.val.value<Qualident>());
            break;
        case Value::LocalDecl:
            out->ldloca_(v.val.toInt());
            break;
        case Value::ParamDecl:
            out->ldarga_(v.val.toInt());
            break;
        default:
            Q_ASSERT(false);
        }

    v.ref = !byVal;
    stack.push_back(v);

    return err.isEmpty();
}

bool Evaluator::desigIndex(bool byVal, const RowCol& pos)
{
    err.clear();

    Value rhs = stack.takeLast(); // index
    Value lhs = stack.takeLast(); // array reference

    if( !lhs.ref || lhs.type == 0 || lhs.type->kind != Type::Array)
        return false;
    Q_ASSERT(lhs.ref && lhs.type && lhs.type->kind == Type::Array);

    if( rhs.isConst() )
    {
        const qint64 idx = rhs.val.toLongLong();
        if( idx < 0  || lhs.type->len && lhs.type->len <= idx )
        {
            return error("index out of range",pos);
        }
        pushMilStack(rhs, pos);
    }

#if 1
    // don't copy char arrays to stack by value eagerly to support relation ops
    if( byVal && lhs.type->getType()->isCharArray() )
        byVal = false;
#endif

    const Qualident elemType = toQuali(lhs.type->getType());
    out->line_(pos);
    if( byVal )
        out->ldelem_(elemType);
    else
        out->ldelema_(elemType);

    Value res;
    res.ref = !byVal;
    res.type = lhs.type->getType();
    res.visi = 0;
    res.mode = Value::Val;
    stack.push_back(res);

    return err.isEmpty();
}

bool Evaluator::call(int nArgs, const RowCol& pos)
{
    err.clear();
    if( stack.size() < nArgs + 1 )
    {
        return error(QString("expecting %1 values on the stack").arg(nArgs+1), pos);
    }

    Value callee = stack.takeLast();
    if( callee.type == 0 )
        callee.type = mdl->getType(Type::NoType);

    Type* ret = 0;
    bool hasReceiver = false;
    switch( callee.mode )
    {
    case Value::Builtin:
        {
            Builtins bi(this);
            bi.callBuiltin(callee.val.toInt(),nArgs, pos);
            return err.isEmpty();
        }

    case Value::Procedure:
        {
            Declaration* proc = callee.val.value<Declaration*>();
            Q_ASSERT(proc);
            if( !checkInlineCall(proc, pos) )
                return false;
            ret = proc->getType();
            out->line_(pos);
            out->call_(toQuali(proc),nArgs, ret != 0);
        }
        break;
    case Value::Super:
        {
            Declaration* proc = callee.val.value<Declaration*>();
            Q_ASSERT(proc);
            if( !checkInlineCall(proc, pos) )
                return false;
            ret = proc->getType();
            out->line_(pos);
            const Mil::Trident trident = qMakePair(toQuali(proc->outer),proc->name);
            out->callinst_(trident,nArgs, ret != 0);
            hasReceiver = true;
        }
        break;
    case Value::Method:
        {
            Declaration* proc = callee.val.value<Declaration*>();
            Q_ASSERT(proc);
            if( !checkInlineCall(proc, pos) )
                return false;
            ret = proc->getType();
            const Mil::Trident trident = qMakePair(toQuali(proc->outer),proc->name);
            out->line_(pos);
            if( proc->dynamic )
                out->callvirt_(trident,nArgs, ret != 0);
            else
                out->callinst_(trident,nArgs, ret != 0);
            hasReceiver = true;
        }
        break;
    case Value::IntfMeth:
        {
            Declaration* proc = callee.val.value<Declaration*>();
            Q_ASSERT(proc);
            if( !checkInlineCall(proc, pos) )
                return false;
            ret = proc->getType();
            const Mil::Trident trident = qMakePair(toQuali(proc->outer),proc->name);
            out->line_(pos);
            out->ldmeth_(trident);
            out->callmi_(trident, nArgs, ret != 0);
        }
        break;
    case Value::VarDecl:
    case Value::LocalDecl:
    case Value::ParamDecl:
    case Value::Val:
        ret = callee.type->getType();
        if( callee.type->kind == Type::Proc )
        {
            out->line_(pos);
            if( callee.type->typebound )
                out->callmi_(toQuali(callee.type), nArgs, ret != 0);
            else
                out->calli_(toQuali(callee.type), nArgs, ret != 0);
            break;
        }
        // else fall through
    default:
        return error("this expression cannot be called",pos);
    }

    for( int i = 0; i < nArgs; i++ )
        stack.pop_back();
    if( hasReceiver )
        stack.pop_back();

    Value tmp;
    tmp.mode = Value::Val;
    if( ret )
        tmp.type = ret;
    else
        tmp.type = mdl->getType(Type::NoType);
    stack.push_back(tmp);

    return err.isEmpty();
}

bool Evaluator::checkInlineCall(Declaration* proc, const RowCol& pos)
{
    if( !proc )
        return true;

    Declaration* target = proc->deforward();
    if( isInlineProcedure(target) && isParsingProc(target) )
        return error("INLINE procedures cannot be recursive", pos);

    Declaration* caller = getCurProc();
    if( isInlineProcedure(caller) )
        inlineCalls[caller].append(proc);

    return true;
}

bool Evaluator::inlineCallReaches(Declaration* proc, Declaration* target, QSet<Declaration*>& visited) const
{
    if( proc )
        proc = proc->deforward();
    if( proc == 0 )
        return false;
    if( proc == target )
        return true;
    if( visited.contains(proc) )
        return false;
    visited.insert(proc);

    const QList<Declaration*> callees = inlineCalls.value(proc);
    foreach( Declaration* callee, callees )
    {
        if( inlineCallReaches(callee, target, visited) )
            return true;
    }
    return false;
}

bool Evaluator::checkInlineRecursion(Declaration* proc)
{
    if( !isInlineProcedure(proc) )
        return true;

    QSet<Declaration*> visited;
    const QList<Declaration*> callees = inlineCalls.value(proc);
    foreach( Declaration* callee, callees )
    {
        if( inlineCallReaches(callee, proc, visited) )
            return error("INLINE procedures cannot be recursive", proc->pos);
    }
    return true;
}

bool Evaluator::castPtr(Type* to, const RowCol& pos)
{
    err.clear();
    if( stack.size() < 1 )
        return error("expecting a value on the stack", pos);
    if( to == 0 || to->kind != Type::Pointer)
        return error("can only cast to pointer types", pos);
    Value lhs = stack.takeLast(); // object
    // TODO
    out->line_(pos);
    out->castptr_(toQuali(to->getType()));
    // TODO restrict to pointers, add to MIL
    lhs.type = to;
    stack.push_back(lhs);
    return err.isEmpty();
}

bool Evaluator::convNum(Type* to, const RowCol& pos)
{
    // Q_ASSERT( to && to->isNumber() );
    err.clear();
    if( stack.size() < 1 )
    {
        return error("expecting a value on the stack", pos);
    }
    if( stack.back().isConst() )
    {
        stack.back().type = to;
    }else
    {
        Mil::EmiTypes::Basic tt;
        switch(to->kind)
        {
        case Type::BOOL:
        case Type::CHAR:
        case Type::UINT8:
            tt = Mil::EmiTypes::U1;
            break;
        case Type::UINT16:
            tt = Mil::EmiTypes::U2;
            break;
        case Type::UINT32:
        case Type::SET:
            tt = Mil::EmiTypes::U4;
            break;
        case Type::UINT64:
            tt = Mil::EmiTypes::U8;
            break;
        case Type::INT8:
            tt = Mil::EmiTypes::I1;
            break;
        case Type::INT16:
            tt = Mil::EmiTypes::I2;
            break;
        case Type::INT32:
            tt = Mil::EmiTypes::I4;
            break;
        case Type::INT64:
            tt = Mil::EmiTypes::I8;
            break;
        case Type::FLT32:
            tt = Mil::EmiTypes::R4;
            break;
        case Type::FLT64:
            tt = Mil::EmiTypes::R8;
            break;
        default:
            Q_ASSERT(false);
        }

        out->line_(pos);
        out->conv_(tt);
        stack.back().type = to;
    }
    return err.isEmpty();
}

template <typename Out, typename In>
bool bitCast(QVariant &v) {
    Out result; In tmp;
    // Determine the internal storage format to avoid value-altering conversions
    switch( v.type() )
    {
    case QMetaType::LongLong:
        tmp = v.toLongLong();
        break;
    case QMetaType::ULongLong:
        tmp = v.toULongLong();
        break;
    case QMetaType::Double:
        tmp = v.toDouble();
        break;
    case QMetaType::Int:
    case QMetaType::Long:
        tmp = v.toInt();
        break;
    case QMetaType::UInt:
    case QMetaType::ULong:
        tmp = v.toUInt();
        break;
    default: {
        const char* tn = v.typeName();
        const int t = v.type();
        Q_ASSERT(false);
    }
    }
    memcpy(&result, &tmp, sizeof(In));
    v = result;
    return true;
}

static inline bool bitCast(QVariant &v, Type* out, Type* in)
{
    if( out == 0 || in == 0 || out->getByteSize() != in->getByteSize() )
        return false;
    if( in->kind == out->kind )
        return true;
    switch(out->kind)
    {
    case Type::UINT8:
        return bitCast<quint8,qint8>(v);
    case Type::INT8:
        return bitCast<qint8,quint8>(v);
    case Type::UINT16:
        return bitCast<quint16,qint16>(v);
    case Type::INT16:
        return bitCast<qint16,quint16>(v);
    case Type::UINT32:
        if(in->kind == Type::INT32)
            return bitCast<quint32,qint32>(v);
        else if( in->kind == Type::FLT32 )
            return bitCast<quint32,float>(v);
        else
            Q_ASSERT(false);
    case Type::INT32:
        if(in->kind == Type::UINT32)
            return bitCast<qint32,quint32>(v);
        else if( in->kind == Type::FLT32 )
            return bitCast<qint32,float>(v);
        else
            Q_ASSERT(false);
    case Type::FLT32:
        if(in->kind == Type::UINT32)
            return bitCast<float,quint32>(v);
        else if( in->kind == Type::INT32 )
            return bitCast<float,qint32>(v);
        else
            Q_ASSERT(false);
    case Type::UINT64:
        if(in->kind == Type::INT64)
            return bitCast<quint64,qint64>(v);
        else if( in->kind == Type::FLT64 )
            return bitCast<quint64,double>(v);
        else
            Q_ASSERT(false);
    case Type::INT64:
        if(in->kind == Type::UINT64)
            return bitCast<qint64,quint64>(v);
        else if( in->kind == Type::FLT64 )
            return bitCast<qint64,double>(v);
        else
            Q_ASSERT(false);
    case Type::FLT64:
        if(in->kind == Type::UINT64)
            return bitCast<double,quint64>(v);
        else if( in->kind == Type::INT64 )
            return bitCast<double,qint64>(v);
        else
            Q_ASSERT(false);
    default:
        break;
    }
    return false;
}

bool Evaluator::castNum(Type* to, const RowCol& pos)
{
    err.clear();
    if( to == 0 || !to->isNumber() )
    {
        Type* t = to ? to : mdl->getType(Type::NoType);
        return error(QString("cannot cast to this type (%1)").arg(Type::name[t->kind]),pos);
    }
    if( stack.size() < 1 )
        return error("expecting a value on the stack",pos);
    if( stack.back().isConst() )
    {
        bitCast(stack.back().val, to, stack.back().type);
        stack.back().type = to;
    }else
    {
        Mil::EmiTypes::Basic tt;
        switch(to->kind)
        {
        case Type::BOOL:
        case Type::CHAR:
        case Type::UINT8:
            tt = Mil::EmiTypes::U1;
            break;
        case Type::UINT16:
            tt = Mil::EmiTypes::U2;
            break;
        case Type::UINT32:
        case Type::SET:
            tt = Mil::EmiTypes::U4;
            break;
        case Type::UINT64:
            tt = Mil::EmiTypes::U8;
            break;
        case Type::INT8:
            tt = Mil::EmiTypes::I1;
            break;
        case Type::INT16:
            tt = Mil::EmiTypes::I2;
            break;
        case Type::INT32:
            tt = Mil::EmiTypes::I4;
            break;
        case Type::INT64:
            tt = Mil::EmiTypes::I8;
            break;
        case Type::FLT32:
            tt = Mil::EmiTypes::R4;
            break;
        case Type::FLT64:
            tt = Mil::EmiTypes::R8;
            break;
        default:
            Q_ASSERT(false);
        }

        out->line_(pos);
        out->cast_(tt);
    }
    return err.isEmpty();
}

Value Evaluator::pop()
{
    Value res;
    if( !stack.isEmpty() )
        res = stack.takeLast();
    return res;
}

Value Evaluator::top()
{
    Value res;
    if( !stack.isEmpty() )
        res = stack.last();
    return res;
}

Value& Evaluator::topRef()
{
    Q_ASSERT(!stack.isEmpty());
    return stack.back();
}

bool Evaluator::assureTopOnMilStack(bool pop, const RowCol& pos)
{
    bool res = true;
    if( top().isConst() )
    {
        Value v = stack.takeLast();
        res = pushMilStack(v, pos);
        v.mode = Value::Val;
        stack.push_back(v);
    }
    if(pop)
        this->pop();
    return res;
}

bool Evaluator::shortCircuitAnd(Expression* e)
{
#if 0
    recursiveRun(e->lhs);
    if( e->lhs->isConst() && !e->rhs->isConst() )
        assureTopOnMilStack();
    recursiveRun(e->rhs);
    if( !e->lhs->isConst() && e->rhs->isConst() )
        assureTopOnMilStack();
    binaryOp(e->kind);
#else
    if( e->lhs->isConst() && e->rhs->isConst() )
    {
        if( !recursiveRun(e->lhs) )
            return false;
        if( !recursiveRun(e->rhs) )
            return false;
        if( !binaryOp(e->kind,e->pos) )
            return false;
    }else
    {
        // p and q : if p then q, else FALSE
        out->line_(e->pos);
        out->iif_();
        if( !recursiveRun(e->lhs) )
            return false;
        if( !assureTopOnMilStack(true, e->lhs->pos) )
            return false;
        out->line_(e->pos);
        out->then_();
        if( !recursiveRun(e->rhs) )
            return false;
        if( !assureTopOnMilStack(false, e->rhs->pos) ) // leave the bool result on the stack
            return false;
        out->line_(e->pos);
        out->else_();
        out->ldc_i4(0); // push FALSE
        out->end_();
    }
#endif
    return true;
}

bool Evaluator::shortCircuitOr(Expression* e)
{
#if 0
    recursiveRun(e->lhs);
    if( e->lhs->isConst() && !e->rhs->isConst() )
        assureTopOnMilStack();
    recursiveRun(e->rhs);
    if( !e->lhs->isConst() && e->rhs->isConst() )
        assureTopOnMilStack();
    binaryOp(e->kind);
#else
    if( e->lhs->isConst() && e->rhs->isConst() )
    {
        if( !recursiveRun(e->lhs) )
            return false;
        if( !recursiveRun(e->rhs) )
            return false;
        if( !binaryOp(e->kind, e->pos) )
            return false;
    }else
    {
        // p or q : if p then TRUE, else q
        out->line_(e->pos);
        out->iif_();
        if( !recursiveRun(e->lhs) )
        {
            out->then_();
            out->else_();
            out->end_();
            return false;
        }
        if( !assureTopOnMilStack(true, e->lhs->pos) )
            return false;
        out->line_(e->pos);
        out->then_();
        out->ldc_i4(1); // push TRUE
        out->line_(e->pos);
        out->else_();
        if( !recursiveRun(e->rhs) )
        {
            out->end_();
            return false;
        }
        if( !assureTopOnMilStack(false, e->rhs->pos) ) // leave the bool result on the stack
            return false;
        out->end_();
    }
#endif
    return true;
}

bool Evaluator::pushMilStack(const Value& v, const RowCol& pos)
{
    err.clear();
    switch( v.mode )
    {
    case Value::Const:
        if( v.type->isSimple() || v.type->kind == Type::ConstEnum )
        {
            out->line_(pos);
            switch( v.type->kind )
            {
            case Type::StrLit:
                out->ldstr_( v.val.toByteArray() );
                break;
            case Type::Nil:
                out->ldnull_( v.val.toInt() == 2 );
                break;
            case Type::UINT8:
            case Type::UINT16:
            case Type::UINT32:
            case Type::BOOL:
            case Type::CHAR:
            case Type::SET:
                out->ldc_i4(v.val.toUInt());
                //v.type = mdl->getType(Type::INT32);
                break;
            case Type::UINT64:
                out->ldc_i8(v.val.toULongLong());
                break;
            case Type::INT8:
            case Type::INT16:
            case Type::INT32:
#if 0
                // TODO: doesn't work, e.g. BitBlt.mic val(int16, 0ffffh) gives an error
                {
                    // check here because the positive signed int can be 1 larger than max due to lexer undecidability
                    const qint64 i = v.val.toLongLong();
                    const qint64 lower = Type::getMin((Type::Kind)v.type->kind).toLongLong();
                    const qint64 upper = Type::getMax((Type::Kind)v.type->kind).toLongLong();
                    if( i > upper || i < lower )
                        return error("the given integer constant value is outside of its domain", pos);
                }
#endif
                out->ldc_i4(v.val.toInt());
                break;
            case Type::ConstEnum:
                out->ldc_i4(v.val.toInt());
                //v.type = mdl->getType(Type::INT32);
                break;
            case Type::INT64:
                out->ldc_i8(v.val.toLongLong());
                break;
            case Type::FLT32:
                out->ldc_r4(v.val.toFloat());
                break;
            case Type::FLT64:
                out->ldc_r8(v.val.toDouble());
                break;
            case Type::UniInt: {
                    Declaration* module = curProcs.back()->getModule();
                    qWarning() << "pushMilStack cannot handle universal integer" << module->name << pos.d_row << pos.d_col; // TODO
                    Value vv = v;
                    vv.type = smallestUIntType(vv.val);
                    pushMilStack(vv, pos);
                }
                break;
            case Type::ByteArrayLit: {
                Declaration* module = curProcs.back()->getModule();
                qWarning() << "WARNING: load byte array literals not yet implemented" << module->name << pos.d_row << pos.d_col;
                //out->ldstr_( v.val.toByteArray().toHex() );
                Mil::ConstrLiteral obj;
                obj.data = v.val;
                out->ldc_obj(obj);
            } break;

            default:
                Q_ASSERT(false);
            }
        }else
        {
            Mil::ConstrLiteral obj;
            obj.typeRef = toQuali(v.type);
            obj.data = v.val;
            out->line_(pos);
            out->ldc_obj(obj);
        }
        break;
    case Value::VarDecl:
    case Value::LocalDecl:
    case Value::ParamDecl:
        {
            qWarning() << "TODO: Evaluator::pushMilStack value not yet supported";
        }
        break;
    default:
        return error("not supported for this kind of declaration",pos);
    }
    return true;
}

void Evaluator::emitRelOp(quint8 op, bool unsig, const RowCol& pos)
{
    out->line_(pos);
    switch(op)
    {
    case Expression::Eq:
        out->ceq_();
        break;
    case Expression::Neq: // not eq
        out->ceq_();
        out->ldc_i4(0);
        out->ceq_();
        break;
    case Expression::Geq: // not lt
        out->clt_(unsig);
        out->ldc_i4(0);
        out->ceq_();
        break;
    case Expression::Gt:
        out->cgt_(unsig);
        break;
    case Expression::Leq: // not gt
        out->cgt_(unsig);
        out->ldc_i4(0);
        out->ceq_();
        break;
    case Expression::Lt:
        out->clt_(unsig);
        break;
    default:
        Q_ASSERT(false);
        break;
    }
}

void Evaluator::emitArithOp(quint8 op, bool unsig, bool i64, const RowCol &pos)
{
    out->line_(pos);
    switch(op)
    {
    case Expression::Mul:
        out->mul_();
        break;
    case Expression::Fdiv:
        out->div_();
        break;
    case Expression::Div:
        out->div_(unsig);
        break;
    case Expression::Mod:
        out->rem_(unsig);
        break;
    case Expression::Add:
        out->add_();
        break;
    case Expression::Sub:
        out->sub_();
        break;
    default:
        Q_ASSERT(false);
    }

}

void Evaluator::adjustNumType(Type* me, Type* other)
{
    if( me && me->isNumber() && other && other->isNumber() )
    {
        if( me->isInt() && other->isInt() &&
                other->kind == Type::INT64 && me->kind < Type::INT64 )
            out->conv_(Mil::EmiTypes::I8);
        else if( me->isUInt() && other->isUInt() &&
                 other->kind == Type::UINT64 && me->kind < Type::UINT64 )
            out->conv_(Mil::EmiTypes::U8);
        else if( me->isUInt() && other->isInt() )
        {
            // Tv is a signed integer and e is an unsigned integer constant, and Tv includes the
            // smallest integer type necessary to represent e.
            if( other->kind == Type::INT64 && me->kind < Type::UINT64 )
                out->conv_(Mil::EmiTypes::I8);
            else
                out->conv_(Mil::EmiTypes::I4);
        }
        else if( me->isReal() && other->isReal() &&
                 other->kind == Type::FLT64 && me->kind < Type::FLT64 )
            out->conv_(Mil::EmiTypes::R8);
    }
}

bool Evaluator::error(const QString &msg, const RowCol &pos)
{
    err = msg;
    errPos = pos;
    return false;
}

Qualident Evaluator::toQuali(Type * t)
{
    return qualiOfType(t, mdl->getTopModule());
}

Qualident Evaluator::toQuali(Declaration * d)
{
    if( d && (d->kind == Declaration::Procedure || d->kind == Declaration::ForwardDecl) && d->typebound )
        return Qualident(QByteArray(), d->name); // bound procs are type members, i.e. quali of type '.' name (trident), here only name
    return qualiOfDecl(d, mdl->getTopModule());
}

void Evaluator::notOp(Value& v, const RowCol& pos)
{
    Q_ASSERT( v.type->isBoolean() );
    if( v.isConst() )
        v.val = !v.val.toBool();
    else
    {
        // logic not
        out->line_(pos);
        out->ldc_i4(0);
        out->ceq_();
    }
}

Value Evaluator::logicOp(quint8 op, const Value& lhs, const Value& rhs, const RowCol& pos)
{
    Value res;
    if( lhs.type == 0 || rhs.type == 0 )
    {
        error("invalid operands of logical operator", pos);
        return res;
    }
    if( lhs.type->isBoolean() && rhs.type->isBoolean() )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            res.mode = lhs.mode;
            res.type = lhs.type;
            if( op == Expression::And )
                res.val = lhs.val.toBool() && rhs.val.toBool();
            else
                res.val = lhs.val.toBool() || rhs.val.toBool();
        }else
        {
            // this supports SIZE of a structured type
            if( lhs.isConst() )
                out->ldc_i4(lhs.val.toBool() ? 1 : 0);
            else if( rhs.isConst() )
                out->ldc_i4(rhs.val.toBool() ? 1 : 0);
            res.mode = Value::Val;
            res.type = lhs.type;
            out->line_(pos);
            if( op == Expression::And )
                out->and_();
            else
                out->or_();
        }
    }else
        Q_ASSERT(false);
    return res;
}

static inline Type* maxType(Type* lhs, Type* rhs)
{
    if( lhs->kind >= rhs->kind )
        return lhs;
    else
        return rhs;
}

Value Evaluator::arithOp(quint8 op, const Value& lhs, const Value& rhs, const RowCol& pos)
{
    Value res;
    res.mode = Value::Val;
    res.type = lhs.type;

    if( lhs.type == 0 || rhs.type == 0 )
        return Value();

    if( lhs.type->isNumber() && rhs.type->isNumber() )
    {
        res.type = maxType(lhs.type,rhs.type);
        if( lhs.type->isInt() && rhs.type->isInt() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                const qint64 a = lhs.val.toLongLong();
                const qint64 b = rhs.val.toLongLong();
                switch(op)
                {
                case Expression::Mul:
                    res.val = qint64(a * b);
                    break;
                case Expression::Div:
                    if (b == 0) {
                        error("division by zero", pos); return res;
                    }
                    res.val = (qint64)(a < 0 ? (a - b + 1) / b : a / b);
                    break;
                case Expression::Mod:
                    if (b == 0) {
                        error("modulo by zero", pos); return res;
                    }
                    res.val = qint64(a < 0 ? (b - 1) + ((a - b + 1)) % b : a % b);
                    break;
                case Expression::Add:
                    res.val = qint64(a + b);
                    break;
                case Expression::Sub:
                    res.val = qint64(a - b);
                    break;
                default:
                    Q_ASSERT(false);
                    break;
                }
            }else
            {
                emitArithOp(op,false, res.type->kind == Type::INT64, pos );
            }
        }else if( lhs.type->isUInt() && rhs.type->isUInt() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                const quint64 a = lhs.val.toULongLong();
                const quint64 b = rhs.val.toULongLong();
                switch(op)
                {
                case Expression::Mul:
                    res.val = (quint64)(a * b);
                    break;
                case Expression::Div:
                    if (b == 0) {
                        error("division by zero", pos); return res;
                    }
                    res.val = (quint64)(a / b);
                    break;
                case Expression::Mod:
                    if (b == 0) {
                        error("modulo by zero", pos); return res;
                    }
                    res.val = (quint64)(a % b);
                    break;
                case Expression::Add:
                    res.val = (quint64)(a + b);
                    break;
                case Expression::Sub:
                    res.val = (quint64)(a - b);
                    break;
                default:
                    Q_ASSERT(false);
                    break;
                }
            }else
            {
                emitArithOp(op,true, res.type->kind == Type::UINT64, pos);
            }
        }else if( lhs.type->isReal() && rhs.type->isReal() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                switch(op)
                {
                case Expression::Mul:
                    res.val = lhs.val.toDouble() * rhs.val.toDouble();
                    break;
                case Expression::Fdiv:
                    res.val = lhs.val.toDouble() / rhs.val.toDouble();
                    break;
                case Expression::Add:
                    res.val = lhs.val.toDouble() + rhs.val.toDouble();
                    break;
                case Expression::Sub:
                    res.val = lhs.val.toDouble() - rhs.val.toDouble();
                    break;
                default:
                    Q_ASSERT(false);
                    break;
                }
            }else
            {
                emitArithOp(op, false, false, pos );
            }
        }else
            error(QString("operation '%1' not supported for these operands: %2, %3").arg(Expression::getName(op))
                    .arg(lhs.type->getName()).arg(rhs.type->getName()), pos);
    }else if( lhs.type->isSet() && rhs.type->isSet() )
    {
        // + - * /
        if( lhs.isConst() && rhs.isConst() )
        {
            res.mode = Value::Const;
            switch(op)
            {
            case Expression::Mul:
                res.val = lhs.val.toUInt() & rhs.val.toUInt();
                break;
            case Expression::Fdiv:
                res.val = ~(lhs.val.toUInt() & rhs.val.toUInt()) & (lhs.val.toUInt() | rhs.val.toUInt());
                break;
            case Expression::Add:
                res.val = lhs.val.toUInt() | rhs.val.toUInt();
                break;
            case Expression::Sub:
                res.val = lhs.val.toUInt() & ~rhs.val.toUInt();
                break;
            default:
                Q_ASSERT(false);
                break;
            }
        }else
        {
            out->line_(pos);
            switch(op)
            {
            case Expression::Mul:
                out->and_();
                break;
            case Expression::Fdiv:
                out->call_(coreName("SetDiv"),2,1);
                break;
            case Expression::Add:
                out->or_();
                break;
            case Expression::Sub:
                out->not_();
                out->and_();
                break;
            default:
                Q_ASSERT(false);
                break;
            }
        }
    }else if( (lhs.type->kind == Type::StrLit || lhs.type->kind == Type::CHAR) &&
              (rhs.type->kind == Type::StrLit || rhs.type->kind == Type::CHAR) )
    {
        // + only
        res.type = mdl->getType(Type::StrLit);
        Q_ASSERT( op == Expression::Add );
        Q_ASSERT( lhs.isConst() && rhs.isConst() );
        QByteArray tmp;
        if (lhs.type->kind == Type::CHAR) {
            tmp.append(lhs.val.value<char>());
        } else {
            tmp = lhs.val.toByteArray();
            if( !tmp.isEmpty() && tmp[tmp.size()-1] == '\0' ) tmp.chop(1);
        }

        if (rhs.type->kind == Type::CHAR) {
            tmp.append(rhs.val.value<char>());
        } else {
            QByteArray rTmp = rhs.val.toByteArray();
            if( !rTmp.isEmpty() && rTmp[rTmp.size()-1] == '\0' ) rTmp.chop(1);
            tmp += rTmp;
        }
        res.val = tmp;
        res.mode = Value::Const;
    }else
        error(QString("operation '%1' not supported for these operands: %2, %3").arg(Expression::getName(op))
                .arg(lhs.type->getName()).arg(rhs.type->getName()), pos);

    return res;
}

static inline void checkCharArrayIsRef(const Value& v)
{
    if( v.type && v.type->isCharArray() && !v.ref )
        qWarning() << "!!!! relation on char array by value";
}

Value Evaluator::relationOp(quint8 op, const Value& lhs, const Value& rhs, const RowCol& pos)
{
    Value res;
    res.mode = Value::Val;
    res.type = mdl->getType(Type::BOOL);

    if( lhs.type == 0 || rhs.type == 0 )
        return res;

    static const char* msg = "INTERNAL ERROR: operation not supported for given operands"; // should not happen due to Parser::checkRelOp
    if( lhs.type->isNumber() && rhs.type->isNumber() )
    {
        if( lhs.type->isInt() && rhs.type->isInt() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                switch(op)
                {
                case Expression::Geq:
                    res.val = lhs.val.toLongLong() >= rhs.val.toLongLong();
                    break;
                case Expression::Gt:
                    res.val = lhs.val.toLongLong() > rhs.val.toLongLong();
                    break;
                case Expression::Eq:
                    res.val = lhs.val.toLongLong() == rhs.val.toLongLong();
                    break;
                case Expression::Leq:
                    res.val = lhs.val.toLongLong() <= rhs.val.toLongLong();
                    break;
                case Expression::Neq:
                    res.val = lhs.val.toLongLong() != rhs.val.toLongLong();
                    break;
                case Expression::Lt:
                    res.val = lhs.val.toLongLong() < rhs.val.toLongLong();
                    break;
                default:
                    error(msg, pos);
                    return res;
                }
            }else
            {
                emitRelOp(op,false, pos);
            }
        }else if( lhs.type->isUInt() && rhs.type->isUInt() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                switch(op)
                {
                case Expression::Geq:
                    res.val = lhs.val.toULongLong() >= rhs.val.toULongLong();
                    break;
                case Expression::Gt:
                    res.val = lhs.val.toULongLong() > rhs.val.toULongLong();
                    break;
                case Expression::Eq:
                    res.val = lhs.val.toULongLong() == rhs.val.toULongLong();
                    break;
                case Expression::Leq:
                    res.val = lhs.val.toULongLong() <= rhs.val.toULongLong();
                    break;
                case Expression::Neq:
                    res.val = lhs.val.toULongLong() != rhs.val.toULongLong();
                    break;
                case Expression::Lt:
                    res.val = lhs.val.toULongLong() < rhs.val.toULongLong();
                    break;
                default:
                    error(msg, pos);
                    return res;
                }
            }else
            {
                emitRelOp(op,true, pos);
            }
        }else if( lhs.type->isReal() && rhs.type->isReal() )
        {
            if( lhs.isConst() && rhs.isConst() )
            {
                res.mode = Value::Const;
                switch(op)
                {
                case Expression::Geq:
                    res.val = lhs.val.toDouble() >= rhs.val.toDouble();
                    break;
                case Expression::Gt:
                    res.val = lhs.val.toDouble() > rhs.val.toDouble();
                    break;
                case Expression::Eq:
                    res.val = lhs.val.toDouble() == rhs.val.toDouble();
                    break;
                case Expression::Leq:
                    res.val = lhs.val.toDouble() <= rhs.val.toDouble();
                    break;
                case Expression::Neq:
                    res.val = lhs.val.toDouble() != rhs.val.toDouble();
                    break;
                case Expression::Lt:
                    res.val = lhs.val.toDouble() < rhs.val.toDouble();
                    break;
                default:
                    error(msg, pos);
                    return res;
                }
            }else
            {
                emitRelOp(op,false, pos);
            }
        }else
        {
            error(QString("operands not compatible: %1 %3 %2").arg(Type::name[lhs.type->kind]).
                    arg(Type::name[rhs.type->kind]).arg(Expression::getName(op)),pos);
            return res;
        }
    }else if( lhs.type->isText() && rhs.type->isText() )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            res.mode = Value::Const;
            const int cmp = strcmp(lhs.val.toByteArray().constData(), rhs.val.toByteArray().constData());
            switch(op)
            {
            case Expression::Geq:
                res.val = cmp >= 0;
                break;
            case Expression::Gt:
                res.val = cmp > 0;
                break;
            case Expression::Eq:
                res.val = cmp == 0;
                break;
            case Expression::Neq:
                res.val = cmp != 0;
                break;
            case Expression::Leq:
                res.val = cmp <= 0;
                break;
            case Expression::Lt:
                res.val = cmp < 0;
                break;
            default:
                error(msg, pos);
                return res;
            }
            return res;
        } // else
        switch(op)
        {
        case Expression::Geq:
            out->line_(pos);
            out->ldc_i4(6);
            break;
        case Expression::Gt:
            out->line_(pos);
            out->ldc_i4(5);
            break;
        case Expression::Eq:
            out->line_(pos);
            out->ldc_i4(1);
            break;
        case Expression::Leq:
            out->line_(pos);
            out->ldc_i4(4);
            break;
        case Expression::Neq:
            out->line_(pos);
            out->ldc_i4(2);
            break;
        case Expression::Lt:
            out->line_(pos);
            out->ldc_i4(3);
            break;
        default:
            error(msg, pos);
            return res;
        }
        if( lhs.type->kind == Type::CHAR && rhs.type->kind == Type::CHAR )
            out->call_(coreName("relop4"),3,true);
        else if( lhs.type->kind == Type::CHAR ) {
            checkCharArrayIsRef(rhs);
            out->call_(coreName("relop3"),3,true);
        }else if( rhs.type->kind == Type::CHAR ) {
            checkCharArrayIsRef(lhs);
            out->call_(coreName("relop2"),3,true);
        }else {
            checkCharArrayIsRef(lhs);
            checkCharArrayIsRef(rhs);
            out->call_(coreName("relop1"),3,true);
        }
    }else if( lhs.type->kind == Type::Pointer && rhs.type->kind == Type::Pointer ||
              lhs.type->kind == Type::Pointer && rhs.type->kind == Type::Nil ||
              lhs.type->kind == Type::Nil && rhs.type->kind == Type::Pointer ||
              lhs.type->kind == Type::Nil && rhs.type->kind == Type::Nil )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            // Micron supports pointer literals!
            res.mode = Value::Const;
            switch(op)
            {
            case Expression::Geq:
                res.val = lhs.val.toULongLong() >= rhs.val.toULongLong();
                break;
            case Expression::Gt:
                res.val = lhs.val.toULongLong() > rhs.val.toULongLong();
                break;
            case Expression::Eq:
                res.val = lhs.val.toULongLong() == rhs.val.toULongLong();
                break;
            case Expression::Leq:
                res.val = lhs.val.toULongLong() <= rhs.val.toULongLong();
                break;
            case Expression::Neq:
                res.val = lhs.val.toULongLong() != rhs.val.toULongLong();
                break;
            case Expression::Lt:
                res.val = lhs.val.toULongLong() < rhs.val.toULongLong();
                break;
            default:
                error(msg, pos);
                return res;
            }
        }else
        {
            emitRelOp(op,true,pos);
        }
    }else if( lhs.type->kind == Type::ConstEnum  && rhs.type->kind == Type::ConstEnum )
    {
        // Q_ASSERT( lhs.type == rhs.type );
        if( lhs.isConst() && rhs.isConst() )
        {
            res.mode = Value::Const;
            switch(op)
            {
            case Expression::Geq:
                res.val = lhs.val.toLongLong() >= rhs.val.toLongLong();
                break;
            case Expression::Gt:
                res.val = lhs.val.toLongLong() > rhs.val.toLongLong();
                break;
            case Expression::Eq:
                res.val = lhs.val.toLongLong() == rhs.val.toLongLong();
                break;
            case Expression::Leq:
                res.val = lhs.val.toLongLong() <= rhs.val.toLongLong();
                break;
            case Expression::Neq:
                res.val = lhs.val.toLongLong() != rhs.val.toLongLong();
                break;
            case Expression::Lt:
                res.val = lhs.val.toLongLong() < rhs.val.toLongLong();
                break;
            default:
                error(msg,pos);
                return res;
            }
        }else
        {
            emitRelOp(op,false,pos);
        }
    }else if( ( lhs.type->isSet() && rhs.type->isSet() ) ||
              (lhs.type->isBoolean() && rhs.type->isBoolean()) )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            res.mode = Value::Const;
            switch(op)
            {
            case Expression::Eq:
                res.val = lhs.val.toUInt() == rhs.val.toUInt();
                break;
            case Expression::Neq:
                res.val = lhs.val.toUInt() != rhs.val.toUInt();
                break;
            default:
                error(msg, pos);
                return res;
            }
        }else
        {
            emitRelOp(op,true, pos);
        }
    }else if( lhs.type->kind == Type::Proc && rhs.type->kind == Type::Proc ||
              lhs.type->kind == Type::Proc && rhs.type->kind == Type::Nil ||
              lhs.type->kind == Type::Nil && rhs.type->kind == Type::Proc )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            // TODO: actual generic module parameters could be proc type literals
        }else
        {
            emitRelOp(op,true, pos);
        }
    }else if( lhs.type->kind == Type::Interface && rhs.type->kind == Type::Interface ||
              lhs.type->kind == Type::Interface && rhs.type->kind == Type::Nil ||
              lhs.type->kind == Type::Nil && rhs.type->kind == Type::Interface )
    {
        // there are no const interface values
        emitRelOp(op,true, pos);
    }else
    {
        error(QString("operands not compatible: %1 %3 %2").arg(Type::name[lhs.type->kind]).
                arg(Type::name[rhs.type->kind]).arg(Expression::getName(op)),pos);
    }

    return res;
}

Value Evaluator::inOp(const Value& lhs, const Value& rhs, const RowCol& pos)
{
    Value res;
    res.mode = Value::Val;
    res.type = mdl->getType(Type::BOOL);

    if( lhs.type->isInteger() && rhs.type->isSet() )
    {
        if( lhs.isConst() && rhs.isConst() )
        {
            const int index = lhs.val.toInt();
            if( index < 0 || index > 31 )
                error("left side must be between 0 and 31", pos);
            else
            {
                const quint32 set = rhs.val.toUInt();
                res.val = ((1 << index) & set) != 0;
            }
            res.mode = Value::Const;
        }else
        {
            out->line_(pos);
            out->call_(coreName("SetIn"),2,1);
        }

    }else
        error("operation not compatible with given operands", pos);
    return res;
}

Value Evaluator::isOp(const Value& lhs, const Value& rhs, const RowCol& pos)
{
    Value res;
    res.mode = Value::Val;
    res.type = mdl->getType(Type::BOOL);


    if( lhs.type->kind == Type::Pointer && lhs.type->getType() && lhs.type->getType()->kind == Type::Object
            && ( rhs.type->kind == Type::Object ||
                (rhs.type->kind == Type::Pointer && rhs.type->getType() && rhs.type->getType()->kind == Type::Object) ) )
    {
        Type* t = rhs.type;
        if( t->kind == Type::Pointer )
            t = t->getType();
        const Qualident type = toQuali(t);
        out->line_(pos);
        out->isinst_(type);
    }else
        error("operation not compatible with given operands", pos);
    return res;
}

void Evaluator::unaryMinusOp(Value& v, const RowCol& pos)
{
    if( v.type->isNumber() )
    {
        if( v.type->isUInt() )
        {
            qWarning() << "Evaluator::unaryMinusOp: unexpected unsigned type on stack";
            if( v.isConst() )
                v.val = -v.val.toLongLong();
            else
            {
                out->line_(pos);
                if( v.type->is64() )
                {
                    out->conv_(Mil::EmiTypes::I8);
                    v.type = mdl->getType(Type::INT64);
                }else
                {
                    out->conv_(Mil::EmiTypes::I4);
                    v.type = mdl->getType(Type::INT32);
                }
                out->neg_();
            }
        }else if( v.type->isInteger() )
        {
            if( v.isConst() )
                v.val = -v.val.toLongLong();
            else
            {
                out->line_(pos);
                out->neg_();
            }
            // no type change
        }else if( v.type->isReal() )
        {
            if( v.isConst() )
                v.val = -v.val.toDouble();
            else
            {
                out->line_(pos);
                out->neg_();
            }
            // no type change
        }else
            Q_ASSERT(false);
#if 0
        // unnecessary. there must have been a preceding auto cast!
        Type* to = 0;
        switch(v.type->kind)
        {
        case Type::UINT8:
            to = mdl->getType(Type::INT8);
            break;
        case Type::UINT16:
            to = mdl->getType(Type::INT16);
            break;
        case Type::UINT32:
            to = mdl->getType(Type::INT32);
            break;
        case Type::UINT64:
            to = mdl->getType(Type::INT64);
            break;
        default:
            //Q_ASSERT(false);
            break;
        }
        if( to )
        {
            castNum(to, pos);
            v.type = to;
        }
#endif
    }else if( v.type->isSet() )
    {
        if( v.isConst() )
            v.val = ~v.val.toUInt();
        else
        {
            out->line_(pos);
            out->not_();
        }
    }else
        Q_ASSERT(false);
}

void Evaluator::unaryPlusOp(Value& v, const RowCol& pos)
{
    Type* to = 0;
    switch(v.type->kind)
    {
    case Type::UINT8:
        to = mdl->getType(Type::INT8);
        break;
    case Type::UINT16:
        to = mdl->getType(Type::INT16);
        break;
    case Type::UINT32:
        to = mdl->getType(Type::INT32);
        break;
    case Type::UINT64:
        to = mdl->getType(Type::INT64);
        break;
    default:
        //Q_ASSERT(false);
        break;
    }
    if( to )
    {
        castNum(to, pos);
        v.type = to;
    }
}

Qualident Evaluator::qualiOfDecl(Declaration* d, Declaration *module)
{
    Q_ASSERT( d && d->kind != Declaration::Field ); // use toTriple for fields

    QByteArray desig;
    Declaration* last = 0;
    bool getSymbol = false;
    while( d && d->kind != Declaration::Module )
    {
        Q_ASSERT(d->kind != Declaration::Field);
        if( d->kind == Declaration::LocalDecl || d->kind == Declaration::ParamDecl )
            return qMakePair(QByteArray(),d->name); // locals and params have no desig
#if 0
        // this is now done directly in toQuali(Decl*)
        if( (d->kind == Declaration::Procedure || d->kind == Declaration::ForwardDecl) && d->typebound )
            return qMakePair(QByteArray(),d->name);
#endif
        if( d->kind == Declaration::TypeDecl && d->outer == 0 && last == 0 )
            return qualiOfType(d->getType(), module); // this is a built-in type
        if( !desig.isEmpty() )
        {
            desig = "$" + desig;
            getSymbol = true;
        }
        desig = d->name + desig;
        last = d;
        d = d->outer;
    }
    if( getSymbol )
        desig = Token::getSymbol(desig);

    Q_ASSERT( d && d->kind == Declaration::Module );
    if( d == module )
        return qMakePair(QByteArray(),desig); // local symbol
    if( d == 0 )
        return Qualident();
    // else imported symbol
    ModuleData md = d->data.value<ModuleData>();
    return qMakePair(md.fullName, desig);
}

Qualident Evaluator::qualiOfType(Type* t, Declaration *module)
{
    static QByteArray symbols[Type::MaxBasicType];

    if( t == 0 )
        return Qualident();

    if( t->kind == Type::Undefined )
        return qMakePair(QByteArray(),QByteArray("?"));
    if( t->isSimple() )
    {
        if( symbols[Type::Any].isEmpty() )
        {
            symbols[Type::Any] = Token::getSymbol("any");
            symbols[Type::Nil] = Token::getSymbol("nil");
            symbols[Type::BOOL] = Token::getSymbol("bool");
            symbols[Type::CHAR] = Token::getSymbol("char");
            symbols[Type::UINT8] = Token::getSymbol("uint8");
            symbols[Type::UINT16] = Token::getSymbol("uint16");
            symbols[Type::UINT32] = symbols[Type::SET] = Token::getSymbol("uint32");
            symbols[Type::UINT64] = Token::getSymbol("uint64");
            symbols[Type::INT8] = Token::getSymbol("int8");
            symbols[Type::INT16] = Token::getSymbol("int16");
            symbols[Type::INT32] = Token::getSymbol("int32");
            symbols[Type::INT64] = Token::getSymbol("int64");
            symbols[Type::FLT32] = Token::getSymbol("float32");
            symbols[Type::FLT64] = Token::getSymbol("float64");
        }
        return qMakePair(QByteArray(),symbols[t->kind]);
    }else if( t->decl)
    {
        Q_ASSERT( t && t->decl );
        return qualiOfDecl(t->decl, module);
    }
    return Qualident();
}

QByteArray Evaluator::dequote(const QByteArray& str)
{
    QByteArray res;
    if( str.startsWith('\'') && str.endsWith('\'') ||
            str.startsWith('"') && str.endsWith('"') )
        res = str.mid(1,str.size()-2);
    else
        res = str;
    res += '\0'; // make terminating zero explicit in value
    return res;
}

QByteArray Evaluator::quote(const QByteArray &str)
{
    QByteArray q = str.contains('"') ? "'" : "\"";
    return q + str + q;
}

Type *Evaluator::enumFoundationalType(Type * t)
{
    Q_ASSERT( t && t->kind == Type::ConstEnum);
    QList<qint64> vals;
    foreach( Declaration* d, t->subs )
    {
        vals << d->data.toLongLong();
    }
    qSort(vals);
    if( vals.isEmpty() )
        return mdl->getType(Type::UINT8);
    else if( vals.size() == 1 )
        return vals.first() < 0 ? smallestIntType(vals.first()) : smallestUIntType(vals.first());
    // else
    if( vals.first() < 0 )
    {
        Type* low = smallestIntType(vals.first());
        Type* high = smallestIntType(vals.last());
        return maxType(low, high);
    }else
        return smallestUIntType(vals.last());
}

bool Evaluator::recursiveRun(Expression* e)
{
    if( e == 0 )
        return false;

    switch( e->kind )
    {
    case Expression::Plus:
    case Expression::Minus:
    case Expression::Not: // Unary
        if( !recursiveRun(e->lhs) )
            return false;
        unaryOp(e->kind, e->pos);
        break;
    case Expression::Eq:
    case Expression::Neq:
    case Expression::Lt:
    case Expression::Leq:
    case Expression::Gt:
    case Expression::Geq:
    case Expression::Is:
    case Expression::In: // Relation
    case Expression::Add:
    case Expression::Sub: // AddOp
    case Expression::Mul:
    case Expression::Fdiv:
    case Expression::Div:
    case Expression::Mod: // MulOp
        if( !recursiveRun(e->lhs) )
            return false;
        if( e->lhs->isConst() && !e->rhs->isConst() )
            if( !assureTopOnMilStack(false, e->lhs->pos) )
                return false;
        if( !recursiveRun(e->rhs) )
            return false;
        if( !e->lhs->isConst() && e->rhs->isConst() )
            if( !assureTopOnMilStack(false, e->rhs->pos) )
                return false;
        if( !binaryOp(e->kind, e->pos) )
            return false;
        break;
    case Expression::Or:
        if( !shortCircuitOr(e) )
            return false;
        break;
    case Expression::And:
        if( !shortCircuitAnd(e) )
            return false;
        break;
    case Expression::FieldSelect:
        if( !recursiveRun(e->lhs) )
            return false;
        Q_ASSERT(e->decl);
        desigField(e->decl, e->byVal, e->pos);
        break;
    case Expression::Index:
        if( !recursiveRun(e->lhs) )
            return false;
        if( !recursiveRun(e->rhs) )
            return false;
        desigIndex(e->byVal, e->pos);
        break;
    case Expression::Cast:
        if( !recursiveRun(e->lhs) )
            return false;
        castPtr(e->getType(), e->pos);
        break;
    case Expression::AutoConv:
        if( !recursiveRun(e->lhs) )
            return false;
        convNum(e->getType(), e->pos);
        break;
    case Expression::Deref:
        if( !recursiveRun(e->lhs) )
            return false;
        derefPointer(e->byVal, e->pos);
        break;
    case Expression::Addr:
        // also works for @typename
        if( !recursiveRun(e->lhs) )
            return false;

        // TODO: consider that @constructor creates a temporary variable

        // '@' results in a pointer to type(lhs).
        // Since lhs could be a variable fetch, the result is a ref of type(variable)
        // So we also have to clear ref when we instead provide a pointer to type(variable)
        stack.back().type = e->getType();
        stack.back().ref = false;
        break;
    case Expression::Literal:
        stack.push_back(Value(e->getType(),e->val,Value::Const));
        break;
    case Expression::LocalVar:
        stack.push_back(Value(e->getType(),e->val,Value::LocalDecl));
        desigVar(e->byVal, e->pos);
        break;
    case Expression::Param:
        stack.push_back(Value(e->getType(),e->val,Value::ParamDecl));
        desigVar(e->byVal, e->pos);
        break;
    case Expression::ModuleVar:
        {
            Declaration* cp = getCurProc();
            if( cp && cp->invar )
                return error("INVAR procedures cannot access module variables", e->pos);
            stack.push_back(Value(e->getType(),e->val,Value::VarDecl));
            desigVar(e->byVal, e->pos);
        }
        break;
    case Expression::ProcDecl:
        stack.push_back(Value(e->getType(),e->val,Value::Procedure));
        break;
    case Expression::MethSelect:
        if( e->lhs )
        {
            // e->lhs for a call is evaluated in the call op before the arguments;
            // here we evaluate in case of pointer to method assignment
            if( !recursiveRun(e->lhs) )
                return false;
            stack.pop_back();
            // we have to remove it here, otherwise prepareRhs sees the wrong stack element;
            // logically removing this element would be a concern of out->ldmeth_
        } // else already reported
        stack.push_back(Value(e->getType(),e->val,Value::Method));
        break;
    case Expression::IntfSelect:
        if( e->lhs )
        {
            Q_ASSERT( e->lhs->getType()->kind == Type::Interface );

            e->lhs->setByVal(); // we need an interface reference by value, not a pointer to it
            if( !recursiveRun(e->lhs) )
                return false;
            stack.pop_back();
            stack.push_back(Value(e->getType(),e->val,Value::IntfMeth));
        } // else already reported
        break;
    case Expression::Builtin:
        stack.push_back(Value(e->getType(),e->val,Value::Builtin));
        break;
    case Expression::ConstDecl:
        {
            Value tmp;
            tmp.mode = Value::Const;
            Q_ASSERT(e->decl);
            tmp.val = e->decl->data;
            tmp.type = e->getType();
            stack.push_back(tmp);
        }
        break;
    case Expression::TypeDecl:
        stack.push_back(Value(e->getType(),e->val,Value::TypeDecl)); // for import meta actuals or cast(type,v)
        break;
    case Expression::Call:
        {
            const int bi = e->lhs->kind == Expression::Builtin ? e->lhs->val.toInt() : 0;
            Declaration* cp = getCurProc();
            ExpList args = e->val.value<ExpList>();
            if( e->lhs->kind == Expression::ProcDecl )
            {
                Declaration* proc = e->lhs->val.value<Declaration*>();
                if( proc && proc->kind == Declaration::ForwardDecl )
                    proc = proc->deforward();
                const Type* returnType = proc ? proc->getType() : 0;
                const bool invarFunction = proc && proc->invar && returnType &&
                        returnType->kind != Type::NoType;
                if( invarFunction && e->isConst() )
                {
                    if( proc->kind == Declaration::ForwardDecl || isParsingProc(proc) )
                        return error(QString("the body of INVAR procedure %1 is not yet declared")
                                     .arg(QString::fromUtf8(proc->name)), e->pos);

                    for( int i = 0; i < args.size(); ++i )
                    {
                        Type* type = args[i]->getType();
                        const bool basic = type &&
                                ((type->kind >= Type::BOOL && type->kind <= Type::SET) ||
                                 type->kind == Type::UniInt || type->kind == Type::ConstEnum);
                        const bool stringLiteral = type && type->kind == Type::StrLit &&
                                args[i]->kind == Expression::Literal;
                        if( !basic && !stringLiteral )
                            return error("compile-time call requires basic, enumeration or string literal arguments", e->pos);
                    }
                    if( invarRunner == 0 )
                        return error("compile-time evaluation is not available", e->pos);

                    const DeclList formals = proc->getParams();
                    if( formals.size() != args.size() )
                        return error("number of actual and formal arguments don't fit", e->pos);

                    const int stackBase = stack.size();
                    QList<Value> values;
                    for( int i = 0; i < args.size(); ++i )
                    {
                        Type* formalType = formals[i]->getType();
                        bindUniInt(args[i], formalType && formalType->isInt());
                        if( !recursiveRun(args[i]) )
                        {
                            while( stack.size() > stackBase )
                                stack.pop_back();
                            return false;
                        }
                        if( stack.size() != stackBase + 1 || !stack.back().isConst() )
                        {
                            while( stack.size() > stackBase )
                                stack.pop_back();
                            return error("compile-time call requires basic, enumeration or string literal arguments", e->pos);
                        }
                        Value value = stack.takeLast();
                        value.type = formalType;
                        if( args[i]->getType() && args[i]->getType()->kind == Type::StrLit )
                            value.val = Evaluator::dequote(value.val.toByteArray());
                        values << value;
                    }

                    Value result;
                    QString evaluationError;
                    if( !invarRunner->run(proc, values, result, evaluationError) )
                        return error(QString("compile-time evaluation of %1 failed: %2")
                                     .arg(QString::fromUtf8(proc->name)).arg(evaluationError), e->pos);
                    result.mode = Value::Const;
                    result.type = e->getType();
                    stack.push_back(result);
                    return true;
                }
            }
            if( cp && cp->invar )
            {
                if( e->lhs->kind != Expression::ProcDecl && e->lhs->kind != Expression::Builtin )
                    return error("INVAR procedures cannot call procedure variables or type-bound procedures", e->pos);
                if( e->lhs->kind == Expression::ProcDecl )
                {
                    Declaration* proc = e->lhs->val.value<Declaration*>();
                    if( proc->kind == Declaration::ForwardDecl )
                        proc = proc->deforward();
                    if( !proc->invar )
                        return error("INVAR procedures can only call INVAR procedures", e->pos);
                }else
                {
                    const char* name = Builtin::name[bi];
                    switch( bi )
                    {
                    case Builtin::PTROFF:
                    case Builtin::CLI:
                    case Builtin::GETREG:
                    case Builtin::NOP:
                    case Builtin::PUTREG:
                    case Builtin::STI:
                    case Builtin::NEW:
                    case Builtin::NEWINIT:
                    case Builtin::DISPOSE:
                    case Builtin::NEWGC:
                    case Builtin::PCALL:
                    case Builtin::RAISE:
                    case Builtin::PRINT:
                    case Builtin::PRINTLN:
                        return error(QString("%1 cannot be used in an INVAR procedure").arg(name), e->pos);
                    default:
                        break;
                    }

                    if( bi == Builtin::SIZE && !args.isEmpty() && args[0]->getType() &&
                            args[0]->getType()->kind >= Type::MaxBasicType )
                        return error("target-dependent operations are not allowed in INVAR procedures", e->pos);
                    if( bi == Builtin::ORD && !args.isEmpty() && isPointerOrProc(args[0]->getType()) )
                        return error("target-dependent operations are not allowed in INVAR procedures", e->pos);
                    if( bi == Builtin::CAST && args.size() == 2 &&
                            (isPointerOrProc(args[0]->getType()) || isPointerOrProc(args[1]->getType())) )
                        return error("target-dependent operations are not allowed in INVAR procedures", e->pos);
                    if( (bi == Builtin::DEC || bi == Builtin::INC) && !args.isEmpty() &&
                            args[0]->getType() && args[0]->getType()->kind == Type::Pointer )
                        return error("target-dependent operations are not allowed in INVAR procedures", e->pos);
                }
            }
            if( bi == Builtin::PCALL || bi == Builtin::RAISE )
            {
                const int depth = stack.size();
                ExpList args = e->val.value<ExpList>();
                if( bi == Builtin::PCALL )
                {
                    if( !recursiveRun(args[0]) )
                        return false;
                    DeclList formals = args[1]->getFormals();
                    for( int i = 0; i < formals.size(); ++i )
                    {
                        bindUniInt(args[i + 2], formals[i]->getType()->isInt());
                        if( !recursiveRun(args[i + 2]) ||
                                !prepareRhs(formals[i]->getType(), false, args[i + 2]->pos) )
                            return false;
                    }

                    Declaration* procDecl = args[1]->kind == Expression::ProcDecl ? args[1]->decl : 0;
                    if( procDecl )
                    {
                        if( procDecl->kind == Declaration::ForwardDecl )
                            procDecl = procDecl->deforward();
                        out->line_(args[1]->pos);
                        out->ldproc_(toQuali(procDecl));
                        out->pcall_(toQuali(procDecl), formals.size());
                    }else
                    {
                        if( !recursiveRun(args[1]) ||
                                !assureTopOnMilStack(false, args[1]->pos) )
                            return false;
                        out->pcall_(toQuali(args[1]->getType()), formals.size());
                    }
                    out->stind_(Mil::EmiTypes::IntPtr);
                }else
                {
                    if( args.isEmpty() )
                    {
                        out->line_(e->pos);
                        out->ldnull_(false);
                    }else
                    {
                        if( !recursiveRun(args.first()) ||
                                !assureTopOnMilStack(false, args.first()->pos) )
                            return false;
                    }
                    out->raise_();
                }
                while( stack.size() > depth )
                    stack.pop_back();
                Value result;
                result.mode = Value::Val;
                result.type = mdl->getType(Type::NoType);
                stack.push_back(result);
                break;
            }

            if( e->lhs->lhs && (e->lhs->kind == Expression::MethSelect || e->lhs->kind == Expression::Super) &&
                    e->lhs->lhs->getType()->kind != Type::Interface )
            {
                // assure that in a virtual call via designator like a.b(), 'a' is evaluated before the args
                Expression* proc = e->lhs;
                if( proc->kind == Expression::Super )
                    proc = proc->lhs;
                if( !recursiveRun(proc->lhs) ) // fetch self
                    return false;
                proc->lhs = 0; // to avoid yet another evaluation
            }

            const DeclList formals = e->lhs->kind == Expression::Super && e->lhs->lhs
                    ? e->lhs->lhs->getFormals()
                    : e->lhs->getFormals(); // no receiver here because args doesn't include it
            if( bi == 0 && args.size() != formals.size() )
                return error("number of actual and formal arguments don't fit", e->pos);

            bool allConst = true;
            for(int i = 0; i < args.size(); i++ )
            {
                if( !args[i]->isConst() && args[i]->kind != Expression::TypeDecl )
                {
                    allConst = false;
                    break;
                }
            }

            for(int i = 0; i < args.size(); i++ )
            {
                Type* ft = i < formals.size() ? formals[i]->getType() : 0;
                bindUniInt(args[i], ft ? ft->isInt() : false);

                if( bi == Builtin::LEN && i == 0 )
                {
                    // we need a special treatment of LEN because we have to avoid that in case of LEN(variable) anything is pushed to MIL stack.
                    // we cannot get rid of the unused stack element because pop is a statement, not an expression
                    stack.push_back(Value(args[0]->getType(), QVariant::fromValue(toQuali(args[0]->getType())), Value::TypeDecl));
                }else
                {
                    if( ft && ft->isCompoundPointer() && args[i]->getType()->kind == Type::Nil )
                        Q_ASSERT( args[i]->val.toInt() == 2 ); // set in Parser2::literal

                    if( !recursiveRun(args[i]) )
                        return false;
                }

                if( i < formals.size() )
                {
                    Q_ASSERT( bi == Builtin::Invalid );
                    prepareRhs(ft, false, args[i]->pos);
                }else if( bi != Builtin::Invalid )
                {
                    // in case of built-ins, either all args or none are pushed to MIL-stack.
                    // otherwise we get in trouble with the order. If none is pushed, Builtins::callBuiltin will do so

                    if( bi == Builtin::PUTREG || bi == Builtin::GETREG )
                        allConst = true; // require special treatment, don't push register value to mil stack; in contrast, second arg is pushed

                    if( !allConst )
                    {
                        if( i == 0 && bi == Builtin::ORD && args[i]->getType()->kind == Type::StrLit )
                        {
                            // this is a fix because we need the first char of the string literal here, not a string
                            stack.back().val = (char)stack.back().val.toByteArray()[0];
                            stack.back().type = mdl->getType(Type::CHAR);
                        }
                        if( !assureTopOnMilStack(false, args[i]->pos) ) // effects builtin args and variable args
                            return false;
                    }
                }else
                    return error("more actual than formal arguments", e->pos);
            }
            if( !recursiveRun(e->lhs) ) // here 'b' of "a.b()" is evaluated in case of proc type calls;
                return false;
            call(args.size(), e->pos);
        }
        break;

    case Expression::Range:
    case Expression::NameValue:
    case Expression::IndexValue:
    case Expression::Value:
        break;
    case Expression::Constructor:
        constructor(e);
        break;

    case Expression::Super: {
            Q_ASSERT(e->lhs && e->lhs->kind == Expression::MethSelect);

            Declaration* method = e->lhs->decl;
            Q_ASSERT(method);

            if( curProcs.isEmpty() || curProcs.back() != method )
            {
                return error("invalid super call (wrong method)", e->pos);
            }
            method = method->data.value<Declaration*>(); // super
            if( method == 0 )
            {
                return error("there is no overridden method", e->pos);
            }
            stack.push_back(Value(e->getType(),QVariant::fromValue(method),Value::Super));
        } break;

    default:
    case Expression::Invalid:
        Q_ASSERT(false);
        break;
    }
    return err.isEmpty();
}

bool Evaluator::dynamicSetConstructor(Expression* e)
{
    out->line_(e->pos);
    out->ldc_i4(0);

    Expression* c = e->rhs;
    while( c )
    {
        if( c->kind == Expression::Range )
        {
            // Evaluate lower bound

            bindUniInt(c->lhs, false);
            if( !evaluate(c->lhs) )
                return false;
            if( !assureTopOnMilStack(true, c->lhs->pos) )
                return false;

            // Evaluate upper bound
            bindUniInt(c->rhs, false);
            if( !evaluate(c->rhs) )
                return false;
            if( !assureTopOnMilStack(true, c->rhs->pos) )
                return false;
            out->line_(c->pos);
            out->call_(coreName("SetRange"), 2, true);
            out->or_();
        } else
        {
            out->line_(c->pos);
            out->ldc_i4(1); // the value to be shifted, the element is the shift count
            bindUniInt(c, false);
            if( !evaluate(c) )
                return false;
            if( !assureTopOnMilStack(true, c->pos) )
                return false;
            out->shl_();
            out->or_();
        }
        c = c->next;
    }

    Value v;
    v.mode = Value::Val;
    v.type = e->getType(); // Type::SET
    stack.push_back(v);

    return true;
}

bool Evaluator::dynamicStructConstructor(Expression* e)
{
    // TODO: this code is new with little testing so far!

    // Allocate the shared temporary local variable
    Declaration* temp = addTemp(e->getType(), e->pos);
    quint32 temp_id = temp->id;

    // TODO: initialize temp with zero by constant constructor and ldc_obj

    // Iterate through the constructor components and populate the temp
    Expression* c = e->rhs;
    while( c )
    {
        // Load the address of the temp variable to prepare for stfld / stelem
        out->line_(c->pos);
        out->ldloca_(temp_id);

        if( e->getType()->kind == Type::Record || e->getType()->kind == Type::Object )
        {
            Q_ASSERT( c->kind == Expression::NameValue || c->kind == Expression::Value );
            Declaration* field = c->decl;
            Q_ASSERT(field);

            if( !evaluate(c->rhs) )
                return false;
            if( !assureTopOnMilStack(true, c->rhs->pos) )
                return false;

            // Copy of Variant/Field logic from stfld()
            Mil::Trident td;
            if( field->kind == Declaration::Variant )
            {
                td = qMakePair(toQuali(e->getType()), Token::getSymbol("$"));
                out->ldflda_(td);
                Qualident q = toQuali(e->getType());
                q.second = Token::getSymbol(q.second + "$Var$");
                td = qMakePair(q, field->name);
            }else
                td = qMakePair(toQuali(e->getType()), field->name);

            out->line_(c->pos);
            out->stfld_(td);
        }else if( e->getType()->kind == Type::Array )
        {
            Q_ASSERT( c->kind == Expression::IndexValue || c->kind == Expression::Value );

            // Push index (const, pre-calculated)
            out->line_(c->pos);
            out->ldc_i4(c->val.toUInt());

            if( !evaluate(c->rhs) )
                return false;
            if( !assureTopOnMilStack(true, c->rhs->pos) )
                return false;

            out->line_(c->pos);
            out->stelem_(toQuali(e->getType()->getType()));
        }

        c = c->next;
    }

    Value res;
    res.type = e->getType();

    // If anonymous (@), or if it's evaluated as an L-value
    if( e->anonymous || !e->byVal )
    {
        out->line_(e->pos);
        out->ldloca_(temp_id); // get the address of the temporary
        res.ref = true;
        res.mode = Value::LocalDecl; // treat it as a local reference
        res.val = temp_id;
    }else
    {
        out->line_(e->pos);
        out->ldloc_(temp_id); // get the value of the temporary
        res.ref = false;
        res.mode = Value::Val;
    }

    stack.push_back(res);
    return true;
}

void Evaluator::constructor(Expression* e)
{
    if( e->getType()->isSet() )
    {
        if( e->isConst() )
            recurseConstConstructor(e);
        else if( !dynamicSetConstructor(e) )
            error("error calculating SET constructor", e->pos);
        return;
    }

    // Constant Array/Record constructors
    if( e->isConst() )
    {
        if( !e->anonymous )
        {
            // Normal value literal: No local variable needed.
            recurseConstConstructor(e);
        }else
        {
            // @Constructor (Address required), but purely constant.
            Declaration* temp = addTemp(e->getType(), e->pos);

            // Push the destination address of the new local
            out->line_(e->pos);
            out->ldloca_(temp->id);

            // Generate the constant blob and emit ldc_obj to load it
            recurseConstConstructor(e);
            Value blob = stack.takeLast();
            pushMilStack(blob, e->pos);

            // Copy the blob directly into the local variable
            out->stind_(toQuali(e->getType()));

            // Yield the address of the local back to the expression
            out->line_(e->pos);
            out->ldloca_(temp->id);

            Value res;
            res.type = e->getType();
            res.ref = true;
            res.mode = Value::LocalDecl;
            res.val = temp->id;
            stack.push_back(res);
        }
        return;
    }

    // Fully dynamic Array/Record constructors
    // Contains variables/runtime expressions, requires field-by-field construction
    if( !dynamicStructConstructor(e) )
        error("error calculating dynamic constructor", e->pos);
}

Declaration* Evaluator::addTemp(Type* t, const RowCol& pos)
{
    Q_ASSERT( !curProcs.isEmpty() );
    Declaration* decl = mdl->addDecl(mdl->getTempName());
    decl->kind = Declaration::LocalDecl;
    decl->setType(t);
    decl->pos = pos;
    decl->id = out->addLocal(toQuali(t), decl->name, decl->pos);
    return decl;
}

bool Evaluator::recurseConstConstructor(Expression* e)
{
    switch( e->getType()->kind )
    {
    case Type::Record:
    case Type::Object: {
            Mil::StructuredLiteral rec;
            Expression* c = e->rhs;
            while( c )
            {
                Q_ASSERT( c->kind == Expression::NameValue || c->kind == Expression::Value );
                if( !evaluate(c->rhs) )
                    return false;
                Value v = stack.takeLast();
                Q_ASSERT( v.isConst() && c->decl );
                rec.append(qMakePair(c->decl->name, v.val));
                c = c->next;
            }
            Value v;
            v.mode = Value::Const;
            v.val = QVariant::fromValue(rec); // v.val = Mil::StructuredLiteral
            v.type = e->getType();
            stack.push_back(v);
            break;
        }
    case Type::Array: {
            Q_ASSERT( e->getType()->len > 0 );
            Value res;
            res.mode = Value::Const;
            Expression* c = e->rhs;
            if( (e->getType()->isCharArray() && c->getType()->kind == Type::StrLit) ||
                    (e->getType()->isByteArray() && c->getType() && c->getType()->kind == Type::ByteArrayLit))
            {
                // special case: char array constructor initialized with string literal
                QVector<QVariant> arr(e->getType()->len);
                const QByteArray str = c->val.toByteArray();
                for( int i = 0; i < str.size(); i++ )
                    arr[i] = QVariant::fromValue((char)str[i]);
                res.val = QVariant::fromValue(arr.toList()); // v.val = QVariantList
            }else
            {
                Mil::StructuredLiteral arr;
                while( c )
                {
                    Q_ASSERT( c->kind == Expression::IndexValue || c->kind == Expression::Value );
                    if( !evaluate(c->rhs) )
                        return false;
                    Value v = stack.takeLast();
                    Q_ASSERT( v.isConst() );
                    arr.append(qMakePair(c->val.toByteArray(), v.val));
                    c = c->next;
                }
                res.val = QVariant::fromValue(arr);
            }
            res.type = e->getType();
            stack.push_back(res);
            break;
        }
    case Type::Pointer:
    case Type::Proc: {
            if(e->rhs == 0 )
                break; // reported elsewhere
            Q_ASSERT(!e->getType()->typebound);
            if( !evaluate(e->rhs) )
                return false;
            Value v;
            v.mode = Value::Const;
            v.val = QVariant::fromValue(Mil::PointerLiteral(stack.takeLast().val.toULongLong()));
            v.type = e->getType();
            stack.push_back(v);
            break;
        }
    case Type::SET: {
            std::bitset<32> set;
            Expression* c = e->rhs;
            while( c )
            {
                if( c->kind == Expression::Range )
                {
                    if( !evaluate(c->lhs) )
                        return false;
                    const qint64 lhs = stack.takeLast().val.toLongLong();
                    if( !evaluate(c->rhs) )
                        return false;
                    const qint64 rhs = stack.takeLast().val.toLongLong();
                    if( lhs < 0 || lhs >= set.size() )
                    {
                        return error(QString("element %1 out of range").arg(lhs), e->pos);
                    }else if( rhs < 0 || rhs >= set.size() )
                    {
                        return error(QString("element %1 out of range").arg(rhs), e->pos);
                    }else
                    {
                        if( lhs <= rhs )
                            for( int i = lhs; i <= rhs; i++ )
                            {
                                if( set.test(i) )
                                {
                                    return error(QString("element %1 already included").arg(i), e->pos);
                                }else
                                    set.set(i);
                            }
                        else
                            for( int i = rhs; i <= lhs; i++ )
                            {
                                if( set.test(i) )
                                {
                                    return error(QString("element %1 already included").arg(i), e->pos);
                                }else
                                    set.set(i);
                            }
                    }
                }else
                {
                    if( !evaluate(c) )
                        return false;
                    const qint64 i = stack.takeLast().val.toLongLong();
                    if( i < 0 || i >= set.size() )
                    {
                        return error(QString("element %1 out of range").arg(i), e->pos);
                    }else if(set.test(i))
                    {
                        return error(QString("element %1 already included").arg(i), e->pos);
                    }else
                        set.set(i);
                }
                c = c->next;
            }
            Value v;
            v.mode = Value::Const;
            v.val = (quint64)set.to_ulong(); // v.val = quint32
            v.type = e->getType();
            stack.push_back(v);
            break;
        }
    }
    return true;
}

bool Evaluator::stind(Expression* lhs, Expression* rhs, const RowCol& pos)
{
    if( !evaluate(lhs, true) )
        return false;

    if( rhs->getType()->kind == Type::Nil && lhs->getType()->isCompoundPointer() )
        Q_ASSERT( rhs->val.toInt() == 2 ); // set in Parser2::literal

    if( rhs && !evaluate(rhs) ) // don't assure milonstack here because ch := " " pushes a string otherwise
        return false;         // value is pushed in assign
    if( rhs && !assign(pos) )
        return false;
    return true;
}

bool Evaluator::stind(Type *lhs, const RowCol &pos)
{
    switch(lhs->kind)
    {
    case Type::BOOL:
    case Type::CHAR:
    case Type::UINT8:
    case Type::INT8:
        out->stind_(Mil::EmiTypes::I1);
        break;
    case Type::UINT16:
    case Type::INT16:
        out->stind_(Mil::EmiTypes::I2);
        break;
    case Type::UINT32:
    case Type::INT32:
    case Type::SET:
    case Type::ConstEnum:
        out->stind_(Mil::EmiTypes::I4);
        break;
    case Type::UINT64:
    case Type::INT64:
        out->stind_(Mil::EmiTypes::I8);
        break;
    case Type::FLT32:
        out->stind_(Mil::EmiTypes::R4);
        break;
    case Type::FLT64:
        out->stind_(Mil::EmiTypes::R8);
        break;
    case Type::Nil:
    case Type::StrLit:
    case Type::Pointer:
        out->stind_(Mil::EmiTypes::IntPtr);
        break;
    case Type::Proc:
        if( lhs->typebound )
            out->stind_(Mil::EmiTypes::IPP);
        else
            out->stind_(Mil::EmiTypes::IntPtr);
        break;
    case Type::Interface:
        out->stind_(Mil::EmiTypes::IPP);
        break;
    case Type::Record:
    case Type::Object:
    case Type::Array:
    case Type::Generic:
        out->stind_(toQuali(lhs));
        break;
    default:
        return false; // already reported
    }
    return true;
}

bool Evaluator::stelem(Expression* lhs, Expression* rhs, const RowCol& pos)
{
    err.clear();
    if( lhs == 0 || lhs->lhs == 0 || lhs->rhs == 0 || rhs == 0 )
        return false;

    if( !evaluate(lhs->lhs) ) // array
        return false;
    Value array = stack.takeLast();
    if( !array.ref || array.type == 0 || array.type->kind != Type::Array)
        return false;
    Q_ASSERT(array.ref && array.type && array.type->kind == Type::Array);

    if( !evaluate(lhs->rhs) ) // index
        return false;
    Value index = stack.takeLast();
    if( index.isConst() )
    {
        const qint64 idx = index.val.toLongLong();
        if( idx < 0  || array.type->len && array.type->len <= idx )
            return error("index out of range",pos);

        pushMilStack(index, pos);
    }

    if( !evaluate(rhs) ) // value
        return false;

    if( !prepareRhs( array.type->getType(), true, pos ) )
        return false;

    Value value = stack.takeLast();

    out->line_(pos);
    out->stelem_(toQuali(array.type->getType()));

    return err.isEmpty();
}

bool Evaluator::stfld(Expression* lhs, Expression* rhs, const RowCol &pos)
{
    err.clear();
    if( lhs == 0 || lhs->lhs == 0 || rhs == 0 )
        return false;

    Q_ASSERT(lhs->kind == Expression::FieldSelect);
    Declaration* field = lhs->decl;
    Q_ASSERT(field);

    if( !evaluate(lhs->lhs) ) // pointer to record
            return false;

    Mil::Trident td;

    if( field->kind == Declaration::Variant )
    {
        // add indirection via $ field which represents the variant part of the record
        td = qMakePair(toQuali(lhs->lhs->getType()),Token::getSymbol("$"));
        out->ldflda_(td);
        Qualident q = toQuali(lhs->lhs->getType());
        q.second = Token::getSymbol(q.second+"$Var$");
        td = qMakePair( q,field->name);
        Value pointer = stack.takeLast(); // union reference
    }else
    {
        Value pointer = stack.takeLast(); // record reference
        td = qMakePair(toQuali(pointer.type),field->name);
        Q_ASSERT(pointer.ref && pointer.type && (pointer.type->kind == Type::Record || pointer.type->kind == Type::Object));
    }

    if( !evaluate(rhs) ) // value
        return false;

    if( !prepareRhs( field->getType(), true, pos ) )
        return false;

    Value value = stack.takeLast();

    out->line_(pos);
    out->stfld_(td);

    return err.isEmpty();
}

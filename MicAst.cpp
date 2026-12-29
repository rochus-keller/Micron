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

#include "MicAst.h"
#include "MicToken.h"
#include <limits>
#include <QtDebug>
#include <QCryptographicHash>
#include <QSet>
#include <string.h>
using namespace Mic;

Declaration AstModel::globalScope;
Type* AstModel::types[Type::MaxBasicType] = {0};

const char* Builtin::name[] = {
    "?",
    "ABS", "CAP", "BAND", "ASR", "BNOT", "BOR", "BSET", "SHL", "SHR",
    "BXOR", "CAST", "CHR", "DEFAULT", "FLOOR", "FLT", "GETENV", "LEN", "MAX",
    "MIN", "ODD", "ORD", "SIZE", "STRLEN", "VAL", "SIGC", "USIG", "PTROFF",
    "OBDIV", "OBMOD", "SIGL",
    "ASSERT", "DEC", "DISPOSE", "EXCL", "HALT", "INC",
    "INCL", "NEW", "PCALL", "PRINT", "PRINTLN", "RAISE",
    "CLI", "GETREG", "NEWGC", "NEWINIT", "NOP", "PUTREG", "STI",
    "COPY",
};

const char* Type::name[] = {
    "Undefined",
    "NoType",
    "String",
    "ByteArray",
    "universal integer",
    "Any",
    "Nil",
    "BOOL",
    "CHAR",
    "UINT8", "UINT16", "UINT32", "UINT64",
    "INT8", "INT16", "INT32", "INT64",
    "FLT32", "FLT64",
    "SET",
    "?",
    "Pointer", "ProcType", "Array", "Record", "Object", "Interface", "ConstEnum", "Generic"
};

static const int byte_sizes[] = {
    -1, // Undefined,
    -1, // NoType,
    -1, // String,
    -1, // ByteArray
    -1, // UniInt, // universal integer literal
    -1, // Any,
    -1, // Nil,
    1, // BOOL,
    1, // CHAR,
    1, // UINT8,
    2, // UINT16,
    4, // UINT32,
    8, // UINT64,
    1, // INT8,
    2, // INT16,
    4, // INT32,
    8, // INT64,
    4, // FLT32,
    8, // FLT64,
    4, // SET,
};

AstModel::AstModel():helper(0),helperId(0)
{
    openScope(&globalScope);

    if( globalScope.kind == Declaration::NoMode )
    {
        globalScope.kind = Declaration::Scope;
        types[Type::Undefined] = newType(Type::Undefined);
        types[Type::NoType] = newType(Type::NoType);
        types[Type::StrLit] = newType(Type::StrLit);
        types[Type::ByteArrayLit] = newType(Type::ByteArrayLit);
        types[Type::UniInt] = newType(Type::UniInt);
        types[Type::Nil] = newType(Type::Nil);
        types[Type::Any] = addType("ANY", Type::Any);

        types[Type::BOOL] = addType("BOOL", Type::BOOL);
        addTypeAlias("BOOLEAN", types[Type::BOOL] );

        types[Type::CHAR] = addType("CHAR", Type::CHAR);

        types[Type::UINT8] = addType("UINT8", Type::UINT8);
        addTypeAlias("BYTE", types[Type::UINT8] );
        addTypeAlias("U1", types[Type::UINT8] );

        types[Type::INT8] = addType("INT8", Type::INT8);
        addTypeAlias("I1", types[Type::INT8] );

        types[Type::INT16] = addType("INT16", Type::INT16);
        addTypeAlias("SHORTINT", types[Type::INT16] );
        addTypeAlias("I2", types[Type::INT16] );

        types[Type::UINT16] = addType("UINT16", Type::UINT16);
        addTypeAlias("U2", types[Type::UINT16] );

        types[Type::INT32] = addType("INT32", Type::INT32);
        addTypeAlias("INTEGER", types[Type::INT32] );
        addTypeAlias("I4", types[Type::INT32] );

        types[Type::UINT32] = addType("UINT32", Type::UINT32);
        addTypeAlias("U4", types[Type::UINT32] );

        types[Type::INT64] = addType("INT64", Type::INT64);
        addTypeAlias("LONGINT", types[Type::INT64] );
        addTypeAlias("I8", types[Type::INT64] );

        types[Type::UINT64] = addType("UINT64", Type::UINT64);
        addTypeAlias("U8", types[Type::UINT64] );

        types[Type::FLT32] = addType("FLT32", Type::FLT32);
        addTypeAlias("REAL", types[Type::FLT32] );
        addTypeAlias("R4", types[Type::FLT32] );

        types[Type::FLT64] = addType("FLT64", Type::FLT64);
        addTypeAlias("LONGREAL", types[Type::FLT64] );
        addTypeAlias("R8", types[Type::FLT64] );

        types[Type::SET] = addType("SET", Type::SET);

        addBuiltin(Builtin::ABS);
        addBuiltin(Builtin::CAP);
        addBuiltin(Builtin::BAND);
        addBuiltin(Builtin::ASR);
        addBuiltin(Builtin::BNOT);
        addBuiltin(Builtin::BOR);
        addBuiltin(Builtin::BSET);
        addBuiltin(Builtin::SHL);
        addBuiltin(Builtin::SHR);
        addBuiltin(Builtin::BXOR);
        addBuiltin(Builtin::CHR);
        addBuiltin(Builtin::DEFAULT);
        addBuiltin(Builtin::FLOOR);
        addBuiltin(Builtin::FLT);
        addBuiltin(Builtin::GETENV);
        addBuiltin(Builtin::LEN);
        addBuiltin(Builtin::MAX);
        addBuiltin(Builtin::MIN);
        addBuiltin(Builtin::ODD);
        addBuiltin(Builtin::ORD);
        addBuiltin(Builtin::SIZE);
        addBuiltin(Builtin::STRLEN);
        addBuiltin(Builtin::CAST);
        addBuiltin(Builtin::VAL);
        addBuiltin(Builtin::SIGC);
        addBuiltin(Builtin::SIGL);
        addBuiltin(Builtin::USIG);
        addBuiltin(Builtin::PTROFF);
        addBuiltin(Builtin::OBDIV);
        addBuiltin(Builtin::OBMOD);
        addBuiltin(Builtin::ASSERT);
        addBuiltin(Builtin::DEC);
        addBuiltin(Builtin::DISPOSE);
        addBuiltin(Builtin::EXCL);
        addBuiltin(Builtin::HALT);
        addBuiltin(Builtin::INC);
        addBuiltin(Builtin::INCL);
        addBuiltin(Builtin::NEW);
        addBuiltin(Builtin::PCALL);
        addBuiltin(Builtin::PRINT);
        addBuiltin(Builtin::PRINTLN);
        addBuiltin(Builtin::RAISE);
        addBuiltin(Builtin::CLI);
        addBuiltin(Builtin::GETREG);
        addBuiltin(Builtin::NEWGC);
        addBuiltin(Builtin::NEWINIT);
        addBuiltin(Builtin::NOP);
        addBuiltin(Builtin::PUTREG);
        addBuiltin(Builtin::STI);
        addBuiltin(Builtin::COPY);
    }
}

AstModel::~AstModel()
{
    clear();
}

void AstModel::clear()
{
    for( int i = 1; i < scopes.size(); i++ ) // start with 1, 0 is globalScope
        delete scopes[i];
    scopes.clear();
    if( helper )
        delete helper;
    helper = 0;
    helperId = 0;
    openScope(&globalScope); // establish the same status as the constructor
}

void AstModel::openScope(Declaration* scope)
{
    if( scope == 0 )
    {
        scope = new Declaration();
        scope->kind = Declaration::Scope;
        scope->next = 0;
    }
    scopes.push_back(scope);
}

Declaration* AstModel::closeScope(bool takeMembers)
{
    Declaration* res = 0;

    if( takeMembers )
    {
        res = scopes.back()->link;
        scopes.back()->link = 0;
        delete scopes.back();
    }else if( scopes.back()->kind == Declaration::Module )
    {
        Q_ASSERT(scopes.back()->next == 0);
        scopes.back()->next = helper;
        helper = 0;
    }
    scopes.pop_back();
    return res;
}

Declaration*AstModel::addDecl(const QByteArray& name, bool* doublette)
{
    if( doublette )
        *doublette = false;
    Declaration* scope = scopes.back();
    Declaration** obj = &scope->link;

    if( !name.isEmpty() )
        while(*obj != 0 && (*obj)->name.constData() != name.constData() )
            obj = &((*obj)->next);
    else // if there is no name, just add a decl to the end
        while(*obj != 0 )
            obj = &((*obj)->next);
    if((*obj) == 0 )
    {
        Declaration* decl = new Declaration();
        decl->link = 0;
        decl->next = 0;
        decl->name = name;
        if( scope->kind != Declaration::Scope )
            decl->outer = scope;
        else
            decl->outer = getTopModule(); // TODO: check
        *obj = decl;
        return decl;
    }else
    {
        if( doublette  )
            *doublette = true;
        return (*obj);
    }
}

Declaration*AstModel::addHelper()
{
    Declaration* decl = new Declaration();
    decl->link = 0;
    decl->next = helper;
    helper = decl;
    decl->name = Token::getSymbol("_$" + QByteArray::number(++helperId));
    decl->outer = getTopModule();
    return decl;
}

void AstModel::removeDecl(Declaration* del)
{
    Declaration* scope = scopes.back();
    Declaration** obj = &scope->link;
    while( (*obj) && (*obj) != del )
        obj = &((*obj)->next);
    *obj = del->next;
    del->next = 0;
    delete del;
}

Declaration*AstModel::findDecl(const QByteArray& id, bool recursive) const
{
    for( int i = scopes.size() - 1; i >= 0; i-- )
    {
        Declaration* cur = scopes[i]->link;
        while( cur != 0 )
        {
            if( cur->name.constData() == id.constData() )
                return cur;
            else
            {
                if( cur == cur->next )
                {
                    qWarning() << "AstModel::findDecl: declaration follows itself:" << id;
                    break;
                }
                cur = cur->next;
            }
        }
        if( !recursive )
            return 0;
    }
    return 0;
}

bool Type::isObjectPointer() const
{
    if( kind == Pointer && getType() && getType()->kind == Object )
        return true;
    else
        return false;
}

Declaration*AstModel::findDecl(Declaration* import, const QByteArray& id) const
{
    if( import == 0 )
        return findDecl(id);
    Q_ASSERT(import && import->kind == Declaration::Import);
    Declaration* obj = import->link;
    while( obj != 0 && obj->name.constData() != id.constData() )
        obj = obj->next;
    return obj;
}

QByteArray AstModel::getTempName()
{
    return Token::getSymbol("_$" + QByteArray::number(++helperId));
}

Declaration*AstModel::getTopModule() const
{
#if 1
    for( int i = scopes.size()-1; i >= 0; i--)
        if( scopes[i]->kind == Declaration::Module )
            return scopes[i];
    return 0;
#else
    // TODO
    for( int i = 0; i < scopes.size(); i++)
        if( scopes[i]->kind == Declaration::Module )
            return scopes[i];
    return 0;
#endif
}

void AstModel::cleanupGlobals()
{
    if( globalScope.kind == Declaration::Scope )
    {
        if( globalScope.next )
            delete globalScope.next;
        globalScope.next = 0;
        if( globalScope.link )
            delete globalScope.link;
        globalScope.link = 0;
        globalScope.kind = Declaration::NoMode;
        for( int i = 0; i < Type::MaxBasicType; i++ )
        {
            delete types[i];
            types[i] = 0;
        }
    }
}

static bool typeSpec( Type* t, QTextStream& out );

static Declaration* s_dumpModule = 0; // the module currently dumped by AstModel::sourceDump

static Declaration* findImportOf( Declaration* module, Declaration* imported )
{
    if( module == 0 || imported == 0 )
        return 0;
    Declaration* d = module->link;
    while( d )
    {
        if( d->kind == Declaration::Import && d->data.value<Import>().resolved == imported )
            return d;
        d = d->next;
    }
    return 0;
}

static bool typeName( Type* t, QTextStream& out )
{
    if( t == 0 )
    {
        out << "?";
        return false;
    }
    if( t->kind < Type::MaxBasicType || t->anonymous || t->decl == 0 )
        return typeSpec(t, out);

    Declaration* mod = t->decl->getModule();
    if( mod && s_dumpModule && mod != s_dumpModule )
    {
        Declaration* imp = findImportOf(s_dumpModule, mod);
        if( imp )
            out << imp->name << ".";
        else
            out << mod->name << "."; // not imported directly; TODO
    }
    out << t->decl->name;
    return true;
}

static bool formalParams( const QList<Declaration*>& params, Type* ret, QTextStream& out )
{
    out << "(";
    for( int i = 0; i < params.size(); i++ )
    {
        if( i != 0 )
            out << "; ";
        if( params[i]->visi == Declaration::ReadOnly )
            out << "const ";
        out << params[i]->name << ": ";
        if( !typeName(params[i]->getType(), out) )
            return false;
    }
    out << ")";
    if( ret && ret->kind != Type::NoType )
    {
        out << ": ";
        if( !typeName(ret, out) )
            return false;
    }
    return true;
}

static bool visi(Declaration* d, QTextStream& out )
{
    if( d->kind != Declaration::ParamDecl )
    {
        switch(d->visi)
        {
        case Declaration::ReadWrite:
            out << "*";
            break;
        case Declaration::ReadOnly:
            out << "-";
            break;
        }
    }
    return true;
}

static bool varType( Declaration* p, QTextStream& out )
{
    out << p->name;
    visi(p, out);
    out << ": ";
    if( !typeName(p->getType(), out) )
        return false;
    return true;
}

static bool constDecl(Declaration* c, QTextStream& out )
{
    Type* t = c->getType();
    if( t == 0 )
        return false;
    if( t->kind == Type::ConstEnum )
        return true;
    out << "const " << c->name;
    visi(c, out);
    out << " = ";
    if( t->isInt() )
        out << c->data.toLongLong();
    else if( t->isUInt() || t->kind == Type::UniInt )
        out << c->data.toULongLong();
    else if( t->isReal() )
        out << c->data.toDouble();
    else if( t->isBoolean() )
        out << c->data.toBool();
    else if( t->isSet() )
        out << "bset(" << c->data.toUInt() << ")";
    else if( t->kind == Type::StrLit )
        out << c->data.toByteArray();
    else
        out << "TODO";
    out << endl;
    return true;
}

static bool importPath(const QByteArrayList& path, QTextStream& out )
{
    for( int i = 0; i < path.size(); i++ )
    {
        if( i != 0 )
            out << ".";
        out << path[i];
    }
    return true;
}

static bool importDecl(Declaration* i, QTextStream& out )
{
    Import imp = i->data.value<Import>();
    if( imp.path.isEmpty() )
    {
        qWarning() << "invalid import" << i->name;
        return false;
    }

    out << "import ";

    if( i->name != imp.path.last() )
        out << i->name << " := ";
    importPath(imp.path, out);

    out << endl;
    return true;
}

static bool typeSpec( Type* t, QTextStream& out )
{
    switch( t->kind )
    {
    case Type::BOOL:
        out << "boolean";
        break;
    case Type::CHAR:
        out << "char";
        break;
    case Type::UINT8:
        out << "uint8";
        break;
    case Type::UINT16:
        out << "uint16";
        break;
    case Type::UINT32:
        out << "uint32";
        break;
    case Type::UINT64:
        out << "uint64";
        break;
    case Type::INT8:
        out << "int8";
        break;
    case Type::INT16:
        out << "int16";
        break;
    case Type::INT32:
        out << "int32";
        break;
    case Type::INT64:
        out << "int64";
        break;
    case Type::FLT32:
        out << "real";
        break;
    case Type::FLT64:
        out << "longreal";
        break;
    case Type::SET:
        out << "set";
        break;
    case Type::Pointer:
        out << "pointer to ";
        typeName(t->getType(), out);
        break;
    case Type::Array:
        out << "array ";
        if(t->len)
            out << t->len << " ";
        out << "of ";
        typeName(t->getType(), out);
        break;
    case Type::Record:
        out << "record";
        foreach( Declaration* f, t->subs )
        {
            // TODO: variant part
            out << " ";
            varType(f, out);
        }
        out << " end";
        break;
    case Type::Object:
        out << "object";
        if( t->getType() )
        {
            out << " (";
            typeName(t->getType(), out);
            out << ")";
        }
        foreach( Declaration* f, t->subs )
        {
            if( f->kind != Declaration::Field )
                continue; // methods are dumped separately
            out << " ";
            varType(f, out);
        }
        out << " end";
        break;
    case Type::Proc:
        out << "procedure";
        if( t->typebound )
            out << "^";
        formalParams(t->subs, t->getType(), out);
        break;
    case Type::Interface:
        out << "interface TODO";
        break;
    case Type::ConstEnum:
        out << "(";
        foreach( Declaration* e, t->subs )
            out << e->name << " "; // TODO: check values not in 0..n
        out << ")";
        break;
    case Type::Generic:
        out << "generic TODO";
        break;
    default:
        out << "?" << t->getName();
        break;
    }
    return true;
}

static bool typeDecl(Declaration* d, QTextStream& out )
{
    out << "type " << d->name;
    visi(d, out);
    out << " = ";

    Type* t = d->getType();

    typeSpec(t, out);

    out << endl;
    return true;
}

static bool dumpProc( Declaration* proc, QTextStream & out)
{
    if( proc->init )
        return true;

    out << "procedure";
    if( proc->kind == Declaration::ForwardDecl )
        out << "^";
    out << " ";
    if( proc->typebound )
    {
        Declaration* self = proc->link;
        if( self && self->kind == Declaration::ParamDecl && self->typebound && self->getType() )
        {
            out << "(" << self->name << ": ";
            typeName(self->getType(), out);
            out << ") ";
        }
    }
    out << proc->name;
    visi(proc, out);
    if( !formalParams(proc->getParams(false), proc->getType(), out) )
        return false;
    out << endl;
    return true;
}

bool AstModel::sourceDump(Declaration *module, QTextStream & out)
{
    if( module == 0 || module->kind != Declaration::Module )
        return false;
    s_dumpModule = module;
    if( module->extern_ )
        out << "// this module was reconstructed from mil or mob" << endl;
    out << "module " << module->name << endl;

    Declaration* cur = module->link;
    while(cur)
    {
        switch( cur->kind )
        {
        case Declaration::TypeDecl:
            if( cur->getType() && !cur->getType()->anonymous )
                typeDecl(cur, out);
            break;
        case Declaration::ConstDecl:
            constDecl(cur, out);
            break;
        case Declaration::Import:
            importDecl(cur, out);
            break;
        case Declaration::VarDecl:
            out << "var ";
            varType(cur, out);
            out << endl;
            break;
        case Declaration::Procedure:
        case Declaration::ForwardDecl:
            if( !dumpProc(cur, out) )
            {
                s_dumpModule = 0;
                return false;
            }
            break;
        default:
            qCritical() << "AstModel::sourceDump: unexpected declaration type on module level";
            s_dumpModule = 0;
            return false;
        }

        cur = cur->next;
    }

    // type-bound procedures live in the subs of their receiver type, not in the module link list
    cur = module->link;
    while(cur)
    {
        if( cur->kind == Declaration::TypeDecl && cur->ownstype && cur->getType() &&
                (cur->getType()->kind == Type::Object || cur->getType()->kind == Type::Record) )
        {
            foreach( Declaration* m, cur->getType()->subs )
                if( m->kind == Declaration::Procedure && !dumpProc(m, out) )
                {
                    s_dumpModule = 0;
                    return false;
                }
        }
        cur = cur->next;
    }

    out << "end " << module->name << endl;
    s_dumpModule = 0;
    return true;
}

Type*AstModel::newType(Type::Kind form)
{
    Type* t = new Type();
    t->kind = form;
    t->owned = true; // avoid that someone takes ownership
    return t;
}

Type*AstModel::addType(const QByteArray& name, Type::Kind form)
{
    Type* t = newType(form);
    addTypeAlias(name, t);
    return t;
}

void AstModel::addTypeAlias(const QByteArray& name, Type* t)
{
    Declaration* d = addDecl(Token::getSymbol(name.toUpper()));
    d->kind = Declaration::TypeDecl;
    d->setType(t);
    t->decl = d;
    Declaration* d2 = addDecl(Token::getSymbol(name.toLower()));
    d2->kind = Declaration::TypeDecl;
    d2->setType(t);
}

void AstModel::addBuiltin(Builtin::Type t)
{
    const QByteArray name = Builtin::name[t];
    Declaration* d = addDecl(Token::getSymbol(name.toUpper()));
    d->kind = Declaration::Builtin;
    d->setType(types[Type::NoType]);
    d->id = t;
    d = addDecl(Token::getSymbol(name.toLower()));
    d->kind = Declaration::Builtin;
    d->setType(types[Type::NoType]);
    d->id = t;
}

Declaration*Type::findSub(const QByteArray& name) const
{
    // TODO: search also through inlined records
    foreach( Declaration* d, subs)
    {
        if(d->name.constData() == name.constData())
            return d;
    }
    return 0;
}

Declaration*Type::findMember(const QByteArray& name, bool recurseSuper) const
{
    Declaration* res = findSub(name);
    if( type && res == 0 && recurseSuper )
        res = type->findMember(name,recurseSuper);
    return res;
}

QList<Declaration*> Type::findInlined(const QByteArray &name, bool recurseSuper) const
{
    foreach( Declaration* d, subs)
    {
        if(d->inline_ && (d->kind == Declaration::Field || d->kind == Declaration::Variant || d->kind == Declaration::Procedure))
        {
            Type* t = d->getType();
            if( t == 0 )
                continue;
            Declaration* dd = t->findMember(name, recurseSuper);
            if( dd && (dd->kind == Declaration::Field || dd->kind == Declaration::Variant || dd->kind == Declaration::Procedure))
                return QList<Declaration*>() << d << dd;
            QList<Declaration*> res = t->findInlined(name, recurseSuper);
            if( !res.isEmpty() )
            {
                res.prepend(d);
                return res;
            }
        }
    }
    return QList<Declaration*>();
}

QPair<int, int> Type::getFieldCount() const
{
    QPair<int, int> res;
    foreach( Declaration* d, subs)
    {
        if( d->kind == Declaration::Field )
            res.first++;
        else if( d->kind == Declaration::Variant )
            res.second++;
        d = d->next;
    }
    return res;
}

int Type::getByteSize() const
{
    if( kind < BOOL || kind >= MaxBasicType )
        return -1;
    return byte_sizes[kind];
}

const char *Type::getName() const
{
    return name[kind];
}

Type::~Type()
{
    // all anonymous types are resolved, therefore base is no longer owned by a type
    //if( base )
    //    delete base;
    if( kind != ConstEnum )
        for( int i = 0; i < subs.size(); i++ )
            delete subs[i];
}

QVariant Type::getMax(Kind t)
{
    switch( t )
    {
    case BOOL:
        return true;
    case CHAR:
    case UINT8:
        return std::numeric_limits<quint8>::max();
    case UINT16:
        return std::numeric_limits<quint16>::max();
    case UINT32:
        return std::numeric_limits<quint32>::max();
    case UINT64:
        return std::numeric_limits<quint64>::max();
    case SET:
        return 31;
    case INT8:
        return std::numeric_limits<qint8>::max();
    case INT16:
        return std::numeric_limits<qint16>::max();
    case INT32:
        return std::numeric_limits<qint32>::max();
    case INT64:
        return std::numeric_limits<qint64>::max();
    case FLT32:
        return std::numeric_limits<float>::max();
    case FLT64:
        return std::numeric_limits<double>::max();
    default:
        break;
    }
    return QVariant();
}

QVariant Type::getMin(Kind t)
{
    switch( t )
    {
    case BOOL:
        return false;
    case CHAR:
    case UINT8:
        return std::numeric_limits<quint8>::min();
    case UINT16:
        return std::numeric_limits<quint16>::min();
    case UINT32:
        return std::numeric_limits<quint32>::min();
    case UINT64:
        return std::numeric_limits<quint64>::min();
    case SET:
        return 31;
    case INT8:
        return std::numeric_limits<qint8>::min();
    case INT16:
        return std::numeric_limits<qint16>::min();
    case INT32:
        return std::numeric_limits<qint32>::min();
    case INT64:
        return std::numeric_limits<qint64>::min();
    case FLT32:
        return std::numeric_limits<float>::min();
    case FLT64:
        return std::numeric_limits<double>::min();
    }
    return QVariant();
}

bool Type::isSubtype(Type* super, Type* sub)
{
    if( super == 0 || sub == 0 )
        return false;
    while( sub && super != sub )
    {
        sub = sub->type;
    }
    return super == sub;
}

const char* Declaration::s_mode[] = {
    "NoMode",
    "Scope", "Module", "TypeDecl", "Builtin", "ConstDecl", "Import", "Field", "Variant",
    "VarDecl", "LocalDecl",
    "Procedure", "ForwardDecl", "ParamDecl"
};

Declaration::~Declaration()
{
    if( next )
        delete next;
    if( link
            && kind != Declaration::Import  // imports are just referenced, not owned
            )
        delete link;
    if( type && ownstype )
        delete type;
}

QList<Declaration*> Declaration::getParams(bool includeReceiver) const
{
    Declaration* d = link;
    QList<Declaration*> res;
    while( d && d->kind == Declaration::ParamDecl )
    {
        if( !d->typebound || includeReceiver )
            res << d;
        d = d->next;
    }
    return res;
}

int Declaration::getIndexOf(Declaration* ref) const
{
    int idx = -1;
    Declaration* d = link;
    while( d )
    {
        if( d->kind == ref->kind )
            idx++;
        if( d == ref )
            return idx;
        d = d->next;
    }
    return -1;
}

Declaration *Declaration::getByIndex(int i, int kind) const
{
    int idx = -1;
    Declaration* d = link;
    while( d )
    {
        if( d->kind == kind )
            idx++;
        if( idx == i )
            return d;
        d = d->next;
    }
    return 0;
}

Declaration*Declaration::find(const QByteArray& name, bool recursive)
{
    Declaration* d = link;
    while( d )
    {
        if( d->name.constData() == name.constData() )
            return d;
        d = d->next;
    }
    if( recursive && outer )
        return outer->find(name);
    return 0;
}

Declaration *Declaration::deforward()
{
    if( kind == ForwardDecl )
    {
        Declaration* d = data.value<Declaration*>();
        if( d )
            return d->deforward();
    }
    return this;
}

void Declaration::append(Declaration *list, Declaration *next)
{
    while( list && list->next )
        list = list->next;
    if( list )
    {
        Q_ASSERT(list->next == 0);
        list->next = next;
    }
}

Declaration *Declaration::getModule()
{
    if( kind == Module )
        return this;
    else if( outer )
        return outer->getModule();
    else
        return 0;
}

bool Value::isCallable() const
{
    switch( mode )
    {
    case Declaration::Builtin:
    case Declaration::Procedure:
        return true;

    case Declaration::Field:
    case Declaration::Variant:
    case Declaration::VarDecl:
    case Declaration::LocalDecl:
    case Value::Val:
        return type && type->kind == Type::Proc;

    default:
        return false;
    }
}

static inline bool allConst( const ExpList& args )
{
    for( int i = 0; i < args.size(); i++ )
        if( !args[i]->isConst() )
            return false;
    return true;
}

bool Expression::isConst() const
{
    switch(kind)
    {
    case Addr:
    case Deref:
    case LocalVar:
    case ModuleVar:
    case Param:
        return false;
    case ConstDecl:
    case Literal:
        return true;
    }

    if( kind == Call )
    {
        ExpList args = val.value<ExpList>();

        if( lhs->kind == ProcDecl )
        {
            Declaration* d = lhs->val.value<Declaration*>();
            if( !d->invar || d->getType() == 0 || d->getType()->kind == Type::NoType )
                return false;
            return allConst(args);
        }else if( lhs->kind == Builtin )
        {
            // TODO
            switch( lhs->val.toInt() )
            {
            case Builtin::LEN:
                if( args.size() != 1 || args.first()->getType() == 0 )
                    return false;
		else
                {
                    Type* type = args.first()->getType();
                    if( type->kind == Type::Pointer )
                        type = type->getType();
                    return type && type->kind == Type::Array && type->len > 0;
                }
            case Builtin::MIN:
            case Builtin::MAX:
                return args.size() == 1 || allConst(args);
            case Builtin::GETENV:
                return true;
            case Builtin::DEFAULT:
                if( args.size() != 1 || args.first()->getType() == 0 )
                    return false;
                return (args.first()->getType()->kind >= Type::BOOL &&
                        args.first()->getType()->kind < Type::MaxBasicType) ||
                       args.first()->getType()->kind == Type::ConstEnum;
            case Builtin::SIZE:
                {
                    // the size of a structured type is only known to the linker
                    if( args.size() != 1 || args.first()->getType() == 0 )
                        return true;
                    return args.first()->kind != TypeDecl ?
                                args.first()->isConst() :
                                args.first()->getType()->kind < Type::MaxBasicType;
                }
            case Builtin::CAST:
                return args.size() == 2 && args[0]->getType() && args[1]->getType() &&
                       args[0]->getType()->kind != Type::Pointer &&
                       args[1]->getType()->kind != Type::Pointer && args[1]->isConst();
            case Builtin::ORD:
                return args.size() == 1 && args.first()->getType() &&
                       args.first()->getType()->kind != Type::Pointer &&
                       args.first()->getType()->kind != Type::Proc && allConst(args);
            default:
                return allConst(args);
            }
        }else
            return false;

        for( int i = 0; i < args.size(); i++ )
            if( !args[i]->isConst() )
                return false;
        return true;
    }

    if( lhs && !lhs->isConst() )
        return false;
    if( rhs && !rhs->isConst() )
        return false;
    if( next && !next->isConst() ) // recursively iterates over all next
        return false;
    return true;
}

bool Expression::hasConstValue() const
{
    return kind == Literal || kind == ConstDecl;
}

QVariant Expression::getConstValue() const
{
    if( kind == Literal )
        return val;
    else if( kind == ConstDecl )
        return val.value<Declaration*>()->data;
    else
        return QVariant();
}

DeclList Expression::getFormals(bool includeReceiver) const
{
    if( kind == ProcDecl || kind == MethSelect || kind == IntfSelect )
        return val.value<Declaration*>()->getParams(includeReceiver);
    else if( type && type->kind == Type::Proc )
        return type->subs; // subs doesn't include a receiver by definition
    else
        return DeclList();
}

bool Expression::isLvalue() const
{
    // no, we need this function as a barrier for byVal propagation
    //if( byVal )
    //    return false;
    return kind == LocalVar || kind == Param || kind == ModuleVar ||
            kind == FieldSelect || kind == MethSelect || // Select and MethDecl are equivalent here, both require the address
            kind == Index || kind == Deref;
}

bool Expression::isVariable() const
{
    return kind == LocalVar || kind == Param || kind == ModuleVar || kind == FieldSelect;
}

bool Expression::hasAddress() const
{
    if( kind == FieldSelect )
    {
        Declaration* f = decl;
        Q_ASSERT(f);
        return f->id == 0; // no BITS
    }
    return isAssignable();
}

bool Expression::isAssignable() const
{
    if( kind == LocalVar || kind == Param || kind == ModuleVar )
        return true; // TODO: check visibility
    switch( kind )
    {
    case Call:
        return false;
    case FieldSelect:
    case Index:
        return lhs->isAssignable();
    case Deref:
        return true;
    }
    return false;
}

int Expression::strLitLen() const
{
    if( getType() == 0 || getType()->kind != Type::StrLit )
        return -1;
    QByteArray str = val.toByteArray();
    if( kind == ConstDecl )
    {
        Declaration* d = val.value<Declaration*>();
        Q_ASSERT(d);
        str = d->data.toByteArray();
    }
    return strlen(str.constData());
}

void Expression::setByVal()
{
    // go back to the desig which leaves a ref to type on the stack and mark it to leave a value instead
    Expression* cur = this;
    while( cur && !cur->isLvalue() )
        cur = cur->lhs;
    if( cur )
        cur->byVal = true;
}

void Expression::appendRhs(Expression* e)
{
    if( rhs == 0 )
        rhs = e;
    else
        append(rhs,e);
}

void Expression::setType(Type * t)
{
    Node::setType(t);
}

const char *Expression::getName() const
{
    return getName(kind);
}

const char *Expression::getName(quint8 kind)
{
    const char* names[] {
        0,
        "+", // Plus,
        "-", // Minus,
        "~", // Not, // Unary
        "=", // Eq,
        "#", // Neq,
        "<", // Lt,
        "<=", // Leq,
        ">", // Gt,
        ">=", // Geq,
        "IN", // In,
        "IS", // Is, // Relation
        "+", // Add,
        "-", // Sub,
        "OR", // Or, // AddOp
        "*", // Mul,
        "/", // Fdiv,
        "DIV", // Div,
        "MOD", // Mod,
        "AND", // And, // MulOp
        "@", // Addr, // @, requires a ref to type and converts it to a pointer value to type
        "^", // Deref, // ^, requires a pointer value (not ref) and converts it to a ref of type.base
    };
    if( kind <= Deref )
        return names[kind];
    else
        return "?";
}

void Expression::append(Expression* list, Expression* elem)
{
    while( list && list->next )
        list = list->next;
    if( list )
    {
        Q_ASSERT(list->next == 0);
        list->next = elem;
    }
}

void Expression::lockArena()
{
    lock++;
}

void Expression::unlockArena()
{
    lock--;
}

Expression*Expression::createFromToken(quint16 tt, const RowCol& rc)
{
    Kind k = Invalid;
    if( tt == Tok_Eq ) {
        k = Eq;
    } else if( tt == Tok_Hash || tt == Tok_LtGt ) {
        k = Neq;
    } else if( tt == Tok_Lt ) {
        k = Lt;
    } else if( tt == Tok_Leq ) {
        k = Leq;
    } else if( tt == Tok_Gt ) {
        k = Gt;
    } else if( tt == Tok_Geq ) {
        k = Geq;
    } else if( tt == Tok_IN ) {
        k = In;
    }else if( tt == Tok_IS ) {
        k = Is;
    }else if( tt == Tok_Plus ) {
        k = Add;
    } else if( tt == Tok_Minus ) {
        k = Sub;
    } else if( tt == Tok_OR ) {
        k = Or;
    } else if( tt == Tok_Star ) {
        k = Mul;
    } else if( tt == Tok_Slash ) {
        k = Fdiv;
    } else if( tt == Tok_DIV ) {
        k = Div;
    } else if( tt == Tok_MOD ) {
        k = Mod;
    } else if( tt == Tok_Amp ) {
        k = And;
    } else if( tt == Tok_AND ) {
        k = And;
    }
    return create(k,rc);
}

struct Expression::Arena {
    enum { len = 100 };
    Expression arena[len];
    Arena* next;
    Arena():next(0){}
    ~Arena() { if( next ) delete next; }
};

Expression::Arena* Expression::arena = 0;
quint32 Expression::used = 0;
quint32 Expression::lock = 0;

Expression* Expression::create(Expression::Kind k, const RowCol& rc)
{
    Arena** cur = &arena;

    quint32 aidx = used;
    Expression* res = 0;
    while( true )
    {
        if( *cur == 0 )
            *cur = new Arena();
        if( aidx < Arena::len )
        {
            res = &(*cur)->arena[aidx];
            break;
        }
        aidx -= Arena::len;
        cur = &(*cur)->next;
    }
    used++;
    // use this instead of placement new because already initialized and destructor not called otherwise
    *res = Expression(k,rc);
    return res;
}

void Expression::deleteAllExpressions()
{
    if(lock)
        return;
    used = 0;
}

void Expression::killArena()
{
    if( lock )
        return;
    if( arena )
        delete arena;
    arena = 0;
}

Node::~Node()
{
    if( type && ownstype && meta == T )
    {
        // never called
        Q_ASSERT(meta!=E);
        delete type;
    }
}

void Node::setType(Type* t)
{
    if( type == t )
        return;
    // Q_ASSERT(type==0 || type->kind == Type::NameRef); // happens during resolveAndCheckType when NameRef is replaced by true type
    // can be violated e.g. by exchanging int by smallestIntType
    ownstype = false;
    if( t && !t->owned )
    {
        ownstype = true;
        t->owned = true;
        type = t;
    }else
        type = t;
}

static QByteArray declPath(Declaration* d)
{
    QByteArray desig;
    while( d && d->kind != Declaration::Module )
    {
        if( desig.isEmpty() )
            desig = d->name;
        else
            desig = d->name + "$" + desig;
        d = d->outer;
    }
    if( d == 0 )
        return desig;
    const ModuleData md = d->data.value<ModuleData>();
    return ( md.fullName.isEmpty() ? d->name : md.fullName ) + "." + desig;
}

static QByteArray canonType(Type* t, QSet<Type*>& visited);

static QByteArray canonParams(const QList<Declaration*>& params, QSet<Type*>& visited)
{
    QByteArray res;
    for( int i = 0; i < params.size(); i++ )
    {
        if( i != 0 )
            res += ",";
        if( params[i]->visi == Node::ReadOnly )
            res += "const ";
        else if( params[i]->visi == Node::ReadWrite )
            res += "var ";
        res += canonType(params[i]->getType(), visited);
    }
    return res;
}

static QByteArray canonType(Type* t, QSet<Type*>& visited)
{
    if( t == 0 )
        return "?";
    if( t->kind < Type::MaxBasicType )
        return t->getName();
    if( t->decl && !t->anonymous )
        return declPath(t->decl); // aliases share the Type*, so this is the ultimate name
    if( visited.contains(t) )
        return "@";
    visited.insert(t);
    QByteArray res;
    switch( t->kind )
    {
    case Type::Pointer:
        res = ( t->len ? "^var " : "^" ) + canonType(t->getType(), visited);
        break;
    case Type::Array:
        res = "[" + ( t->len ? QByteArray::number(t->len) : QByteArray() ) + "]" + canonType(t->getType(), visited);
        break;
    case Type::Proc:
        res = ( t->typebound ? "meth(" : "proc(" ) + canonParams(t->subs, visited) + "):" +
                canonType(t->getType(), visited);
        break;
    case Type::Record:
    case Type::Object:
    case Type::Interface:
        if( t->kind == Type::Object )
            res = "object(" + ( t->getType() ? canonType(t->getType(), visited) : QByteArray() ) + ")";
        else if( t->kind == Type::Interface )
            res = "interface";
        res += "{";
        for( int i = 0; i < t->subs.size(); i++ )
        {
            Declaration* f = t->subs[i];
            res += f->name + ":";
            if( f->kind == Declaration::Procedure || f->kind == Declaration::ForwardDecl )
                res += "proc(" + canonParams(f->getParams(), visited) + "):";
            res += canonType(f->getType(), visited) + ";";
        }
        res += "}";
        break;
    case Type::ConstEnum:
        res = "enum{";
        for( int i = 0; i < t->subs.size(); i++ )
            res += t->subs[i]->name + ";";
        res += "}";
        break;
    default:
        res = t->getName();
        break;
    }
    visited.remove(t);
    return res;
}

static QByteArray canonValue(const QVariant& v)
{
    switch( v.userType() )
    {
    case QVariant::Double:
        {
            const double d = v.toDouble();
            quint64 bits = 0;
            memcpy(&bits, &d, sizeof(bits));
            return "0x" + QByteArray::number(bits, 16);
        }
    case QVariant::Bool:
        return v.toBool() ? "1" : "0";
    case QVariant::ByteArray:
        return "#" + v.toByteArray().toHex();
    case QVariant::String:
        return "#" + v.toString().toUtf8().toHex();
    case QVariant::ULongLong:
        return QByteArray::number(v.toULongLong());
    case QVariant::Int:
    case QVariant::UInt:
    case QVariant::LongLong:
    case QMetaType::Char:
    case QMetaType::SChar:
    case QMetaType::UChar:
        return QByteArray::number(v.toLongLong());
    default:
        if( v.canConvert<Declaration*>() )
            return declPath(v.value<Declaration*>());
        return v.toString().toUtf8();
    }
}

QByteArray Import::canonicalOf(const MetaActualList& ma)
{
    QByteArray res;
    QSet<Type*> visited;
    for( int i = 0; i < ma.size(); i++ )
    {
        if( i != 0 )
            res += ";";
        const Value& v = ma[i];
        switch( v.mode )
        {
        case Value::TypeDecl:
            res += "T:" + canonType(v.type, visited);
            break;
        case Value::Const:
            res += "C:" + canonType(v.type, visited) + ":" + canonValue(v.val);
            break;
        case Value::Procedure:
            res += "P:" + canonValue(v.val);
            break;
        default:
            res += QByteArray::number(v.mode) + ":" + canonType(v.type, visited) + ":" + canonValue(v.val);
            break;
        }
    }
    return res;
}

QByteArray Import::suffixOf(const MetaActualList& ma)
{
    if( ma.isEmpty() )
        return QByteArray();
    const QByteArray hash = QCryptographicHash::hash(canonicalOf(ma), QCryptographicHash::Sha1);
    return "$$" + hash.toHex().left(12);
}

QByteArray Import::instanceOf(const QByteArray& milName)
{
    const int pos = milName.indexOf("$$");
    if( pos < 0 )
        return QByteArray();
    return milName.mid(pos);
}

QByteArrayList Import::pathOf(const QByteArray& milName)
{
    const int pos = milName.indexOf("$$");
    if( pos < 0 )
        return milName.split('$');
    return milName.left(pos).split('$');
}

Import Import::fromMilName(const QByteArray& milName)
{
    Import res;
    res.path = pathOf(milName);
    res.instance = instanceOf(milName);
    return res;
}

bool Import::operator==(const Import &rhs) const
{
    if( path != rhs.path )
        return false;
    if( !instance.isEmpty() || !rhs.instance.isEmpty() )
    {
        // an instance imported by name matches the one instantiated from the actuals
        const QByteArray a = instance.isEmpty() ? suffixOf(metaActuals) : instance;
        const QByteArray b = rhs.instance.isEmpty() ? suffixOf(rhs.metaActuals) : rhs.instance;
        return a == b;
    }
    if( metaActuals.size() != rhs.metaActuals.size() )
        return false;
    bool structural = false;
    for( int i = 0; i < metaActuals.size(); i++ )
    {
        if( metaActuals[i].mode != rhs.metaActuals[i].mode )
            return false;
        if( metaActuals[i].type != rhs.metaActuals[i].type )
            structural = true;
        if( metaActuals[i].mode != Value::TypeDecl &&
                metaActuals[i].val != rhs.metaActuals[i].val )
            return false;
    }
    if( structural )
        // distinct Type* with the same ultimate name are the same instance
        return canonicalOf(metaActuals) == canonicalOf(rhs.metaActuals);
    return true;
}

void Symbol::deleteAll(Symbol * first)
{
    if( first == 0 )
        return;
    Q_ASSERT( first->kind == Module || first->kind == Invalid );
    Symbol* s = first->next;
    while( s )
    {
        // symbols can build a circle
        if( s == first )
            break;
        Symbol* tmp = s->next;
        delete s;
        s = tmp;
    }
    delete first;
}

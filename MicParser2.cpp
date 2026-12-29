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

#include "MicParser2.h"
#include "MilEmitter.h"
#include "MicEvaluator.h"
#include "MicBuiltins.h"
#include <QtDebug>
using namespace Mic;

static bool isInvarValueType(const Type* type)
{
    if( !type )
        return false;
    if( type->kind == Type::Array )
        return type->len > 0 && isInvarValueType(type->getType());
    return type->kind == Type::BOOL || type->kind == Type::CHAR ||
            (type->kind >= Type::UINT8 && type->kind <= Type::INT64) ||
            type->kind == Type::FLT32 || type->kind == Type::FLT64 ||
            type->kind == Type::SET || type->kind == Type::ConstEnum;
}

static bool isInvarParameterType(const Declaration* param)
{
    Type* type = param ? param->getType() : 0;
    if( isInvarValueType(type) )
        return true;
    if( !param || param->visi != Node::ReadOnly || !type || type->kind != Type::Pointer )
        return false;
    type = type->getType();
    return type && type->kind == Type::Array && type->len == 0 &&
            type->getType() && type->getType()->kind == Type::CHAR;
}

static inline void dummy() {}

static inline bool FIRST_Micron(int tt) {
	return tt == Tok_MODULE;
}

static inline bool FIRST_number(int tt) {
	return tt == Tok_integer || tt == Tok_real;
}

static inline bool FIRST_qualident(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_identdef(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_ConstDeclaration(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_ConstExpression(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_TypeDeclaration(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_type(int tt) {
	switch(tt){
	case Tok_Hat:
	case Tok_Lpar:
	case Tok_POINTER:
	case Tok_Lbrack:
	case Tok_ARRAY:
	case Tok_PROCEDURE:
	case Tok_ident:
	case Tok_RECORD:
	case Tok_PROC:
    case Tok_INTERFACE:
        return true;
	default: return false;
	}
}

static inline bool FIRST_NamedType(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_ArrayType(int tt) {
	return tt == Tok_Lbrack || tt == Tok_ARRAY;
}

static inline bool FIRST_length(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_VAR:
	case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_RecordType(int tt) {
	return tt == Tok_RECORD;
}

static inline bool FIRST_ObjectType(int tt) {
    return tt == Tok_OBJECT;
}

static inline bool FIRST_inline_(int tt) {
	return tt == Tok_IN || tt == Tok_INLINE;
}

static inline bool FIRST_VariantPart(int tt) {
	return tt == Tok_CASE;
}

static inline bool FIRST_FixedPart(int tt) {
	return tt == Tok_IN || tt == Tok_INLINE || tt == Tok_ident;
}

static inline bool FIRST_FieldList(int tt) {
	return tt == Tok_IN || tt == Tok_INLINE || tt == Tok_ident;
}

static inline bool FIRST_IdentList(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_PointerType(int tt) {
	return tt == Tok_Hat || tt == Tok_POINTER;
}

static inline bool FIRST_enumeration(int tt) {
	return tt == Tok_Lpar;
}

static inline bool FIRST_constEnum(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_VariableDeclaration(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_designator(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_selector(int tt) {
	return tt == Tok_Lpar || tt == Tok_Hat || tt == Tok_Lbrack || tt == Tok_Dot;
}

static inline bool FIRST_expression(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_relation(int tt) {
	switch(tt){
	case Tok_Geq:
	case Tok_Gt:
	case Tok_IN:
	case Tok_Eq:
	case Tok_Leq:
    case Tok_IS:
    case Tok_Hash:
    case Tok_LtGt:
	case Tok_Lt:
		return true;
	default: return false;
	}
}

static inline bool FIRST_SimpleExpression(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_AddOperator(int tt) {
	return tt == Tok_Plus || tt == Tok_OR || tt == Tok_Minus;
}

static inline bool FIRST_term(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_MulOperator(int tt) {
    return tt == Tok_Amp || tt == Tok_DIV || tt == Tok_Star || tt == Tok_MOD || tt == Tok_Slash || tt == Tok_AND;
}

static inline bool FIRST_literal(int tt) {
	switch(tt){
    case Tok_FALSE:
    case Tok_hexchar:
    case Tok_hexstring:
    case Tok_integer:
    case Tok_NIL:
    case Tok_real:
    case Tok_string:
    case Tok_TRUE:
       return true;
	default: return false;
	}
}

static inline bool FIRST_constructor(int tt) {
    return tt == Tok_Lbrace;
}

static inline bool FIRST_component(int tt) {
    switch(tt){
    case Tok_At:
    case Tok_FALSE:
    case Tok_hexchar:
    case Tok_hexstring:
    case Tok_ident:
    case Tok_integer:
    case Tok_Lbrace:
    case Tok_Lbrack:
    case Tok_Lpar:
    case Tok_Minus:
    case Tok_NIL:
    case Tok_Plus:
    case Tok_real:
    case Tok_string:
    case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
        return true;
    default: return false;
    }
}

static inline bool FIRST_factor(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
	case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_variableOrFunctionCall(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_element(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_statement(int tt) {
	switch(tt){
	case Tok_CASE:
	case Tok_REPEAT:
	case Tok_GOTO:
	case Tok_IF:
	case Tok_LOOP:
	case Tok_WHILE:
	case Tok_FOR:
	case Tok_EXIT:
	case Tok_RETURN:
	case Tok_ident:
		return true;
	default: return false;
	}
}

static inline bool FIRST_assignmentOrProcedureCall(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_StatementSequence(int tt) {
	switch(tt){
	case Tok_Semi:
	case Tok_CASE:
	case Tok_REPEAT:
	case Tok_GOTO:
	case Tok_IF:
	case Tok_LOOP:
	case Tok_WHILE:
	case Tok_FOR:
	case Tok_EXIT:
	case Tok_RETURN:
	case Tok_ident:
		return true;
	default: return false;
	}
}

static inline bool FIRST_gotoLabel(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_GotoStatement(int tt) {
	return tt == Tok_GOTO;
}

static inline bool FIRST_IfStatement(int tt) {
	return tt == Tok_IF;
}

static inline bool FIRST_ElsifStatement(int tt) {
	return tt == Tok_ELSIF;
}

static inline bool FIRST_ElseStatement(int tt) {
	return tt == Tok_ELSE;
}

static inline bool FIRST_CaseStatement(int tt) {
	return tt == Tok_CASE;
}

static inline bool FIRST_Case(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_CaseLabelList(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_LabelRange(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
    case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_label(int tt) {
	switch(tt){
	case Tok_Tilde:
    case Tok_NOT:
	case Tok_TRUE:
	case Tok_NIL:
	case Tok_Lpar:
	case Tok_FALSE:
	case Tok_hexchar:
	case Tok_Plus:
	case Tok_hexstring:
	case Tok_string:
	case Tok_integer:
	case Tok_Minus:
	case Tok_Lbrace:
	case Tok_real:
	case Tok_ident:
	case Tok_At:
		return true;
	default: return false;
	}
}

static inline bool FIRST_WhileStatement(int tt) {
	return tt == Tok_WHILE;
}

static inline bool FIRST_ElsifStatement2(int tt) {
	return tt == Tok_ELSIF;
}

static inline bool FIRST_RepeatStatement(int tt) {
	return tt == Tok_REPEAT;
}

static inline bool FIRST_ForStatement(int tt) {
	return tt == Tok_FOR;
}

static inline bool FIRST_LoopStatement(int tt) {
	return tt == Tok_LOOP;
}

static inline bool FIRST_ExitStatement(int tt) {
	return tt == Tok_EXIT;
}

static inline bool FIRST_procedure(int tt) {
	return tt == Tok_PROCEDURE || tt == Tok_PROC;
}

static inline bool FIRST_ProcedureType(int tt) {
	return tt == Tok_PROCEDURE || tt == Tok_PROC;
}

static inline bool FIRST_ProcedureDeclaration(int tt) {
	return tt == Tok_PROCEDURE || tt == Tok_PROC;
}

static inline bool FIRST_ProcedureHeading(int tt) {
	return tt == Tok_PROCEDURE || tt == Tok_PROC;
}

static inline bool FIRST_Receiver(int tt) {
    return tt == Tok_Lpar;
}

static inline bool FIRST_block(int tt) {
	return tt == Tok_BEGIN;
}

static inline bool FIRST_ProcedureBody(int tt) {
	switch(tt){
	case Tok_VAR:
	case Tok_PROCEDURE:
	case Tok_TYPE:
	case Tok_CONST:
	case Tok_BEGIN:
	case Tok_PROC:
        return true;
	default: return false;
	}
}

static inline bool FIRST_DeclarationSequence(int tt) {
    return tt == Tok_VAR || tt == Tok_PROCEDURE || tt == Tok_TYPE || tt == Tok_CONST || tt == Tok_PROC;
}

static inline bool FIRST_ReturnStatement(int tt) {
	return tt == Tok_RETURN;
}

static inline bool FIRST_FormalParameters(int tt) {
	return tt == Tok_Lpar;
}

static inline bool FIRST_ReturnType(int tt) {
	return tt == Tok_Hat || tt == Tok_POINTER || tt == Tok_ident;
}

static inline bool FIRST_FPSection(int tt) {
    return tt == Tok_ident || tt == Tok_CONST;
}

static inline bool FIRST_ImportList(int tt) {
	return tt == Tok_IMPORT;
}

static inline bool FIRST_import(int tt) {
	return tt == Tok_ident;
}

static inline bool FIRST_MetaActuals(int tt) {
	return tt == Tok_Lpar;
}

static inline bool FIRST_MetaParams(int tt) {
	return tt == Tok_Lpar;
}

static inline bool FIRST_MetaSection(int tt) {
	return tt == Tok_TYPE || tt == Tok_CONST || tt == Tok_ident;
}

static inline bool FIRST_InterfaceType(int tt) {
    return tt == Tok_INTERFACE;
}

static inline bool FIRST_InterfaceProc(int tt) {
    return tt == Tok_PROCEDURE || tt == Tok_ident || tt == Tok_PROC;
}

static inline bool FIRST_WhereDeclaration(int tt) {
    return tt == Tok_ident;
}

#if 0
// TODO
static bool isPtrToOpenCharArray(Type* t)
{
    if( t && t->kind == Type::Pointer )
    {
        Type* array = t->getType();
        if( array && array->kind == Type::Array && array->len == 0 )
            return array->getType() && array->getType()->kind == Type::CHAR;
    }
    // else
    return false;
}
#endif

Parser2::Parser2(AstModel* m, Scanner2* s, Mil::Emitter* out, Importer* i, bool xref):
    mdl(m),scanner(s),out(out),imp(i),thisMod(0),thisDecl(0),inFinally(false),
    defaultVisi(Node::Private),haveExceptions(false),hasExceptionsAttribute(false),first(0),last(0)
{
    ev = new Evaluator(m,out);
    self = Token::getSymbol("self");
    if( xref )
        first = last = new Symbol();
}

Parser2::~Parser2()
{
    if( thisMod )
        delete thisMod;
    delete ev;
    if( first )
        Symbol::deleteAll(first);
}

void Parser2::setInterpreter(Interpreter* runner)
{
    ev->setInterpreter(runner);
}

void Parser2::setConfig(const QHash<QByteArray,QByteArray>* config)
{
    ev->setConfig(config);
}

void Parser2::RunParser(const Import &import) {
	errors.clear();
    deferred.clear();
    deferred.push_back(DeferredLevel());
    forwards.clear();
    allTypes.clear();
    ev->langLevel = 3;
	next();
    module(import);
#if 0
    // TODO this happens and has to be fixes
    if( !ev->isStackEmpty() )
        error(thisMod->pos, "leaving module evaluation stack is not empty");
#endif
}

Declaration*Parser2::takeModule()
{
    Declaration* res = thisMod;
    thisMod = 0;
    return res;
}

Symbol* Parser2::markDecl(Declaration* d)
{
    if( first == 0 )
        return 0;
    Symbol* s = new Symbol();
    s->kind = Symbol::Decl;
    s->decl = d;
    s->pos = d->pos;
    Q_ASSERT(s->pos.isValid());
    s->len = d->name.size();
    xref[d].append(s);
    last->next = s;
    last = last->next;
    return s;
}

Symbol* Parser2::markRef(Declaration* d, const RowCol& pos, quint8 what)
{
    if( first == 0 || d == 0 )
        return 0;
    Symbol* s = new Symbol();
    if( what )
        s->kind = what;
    else
        s->kind = Symbol::DeclRef;
    s->decl = d;
    s->pos = pos;
    Q_ASSERT(s->pos.isValid());
    s->len = d->name.size();
    if( d->kind == Declaration::Module )
        s->len -= d->data.value<ModuleData>().suffix.size();
    //else
    //    d->used = true;
    xref[d].append(s);
    last->next = s;
    last = last->next;
    return s;
}

void Parser2::checkPointerResolved(Type * ptr)
{
    if( ptr == 0 || ptr->kind != Type::Pointer || !ptr->deferred )
        return;
    Type* base = ptr->getType();
    if( base == 0 || base->kind != Type::Undefined )
        return;
    for( int i = 0; i < deferred.back().size(); i++ )
    {
        if( deferred.back()[i].first == ptr )
        {
            resolveDeferred(i, true);
            //error(deferred[i].second, "cannot resolve pointer base type");
            return;
        }
    }
}

void Parser2::replaceAll(Type *what, Type *by)
{
    QSet<Declaration*> visited;
    Declaration* d = thisMod->link;
    while(d)
    {
        replaceAll(d, what, by);
        if( d->kind == Declaration::Import )
            replaceAllInInstance(d, what, by, visited);
        d = d->next;
    }
    d = mdl->getHelper();
    while(d)
    {
        replaceAll(d, what, by);
        d = d->next;
    }
}

void Parser2::replaceAllInInstance(Declaration* import, Type* what, Type* by, QSet<Declaration*>& visited)
{
    // support for:  import O := Order(T)  where T: O.Ordered
    const Import imp = import->data.value<Import>();
    Declaration* module = imp.resolved;
    if( module == 0 || visited.contains(module) )
        return;
    bool found = false;
    for( int i = 0; i < imp.metaActuals.size(); i++ )
        if( imp.metaActuals[i].type == what )
            found = true;
    if( !found )
        return;
    visited.insert(module);
    Declaration* d = module->link;
    while(d)
    {
        replaceAll(d, what, by);
        if( d->kind == Declaration::Import )
            replaceAllInInstance(d, what, by, visited);
        d = d->next;
    }
    d = module->next; // the helper declarations of a closed module
    while(d)
    {
        replaceAll(d, what, by);
        d = d->next;
    }
}

void Parser2::replaceAll(Declaration * d, Type *what, Type *by)
{
    switch(d->kind)
    {
    case Declaration::TypeDecl: {
            Type* t = d->getType();
            if( t == 0 )
                break;
            foreach(Declaration* sub, t->subs)
                replaceAll(sub, what, by);
            if( t->getType() == what ) // check Array, Proc and Pointer types
                t->setType(by);
        } break;
    case Declaration::Procedure: {
            Declaration* sub = d->link;
            while(sub)
            {
                replaceAll(sub,what, by);
                sub = sub->next;
            }
        } break;
    }
    if( d->getType() == what )
        d->setType(by);
}

Expression *Parser2::createSelector(Declaration *field, Expression *prev, bool needsLvalue, const RowCol &pos, bool mark)
{
    if( mark )
        markRef(field, cur.toRowCol(), needsLvalue ? Symbol::Lval : 0);
    Expression::Kind k = Expression::FieldSelect;

    if( field->kind == Declaration::Procedure || field->kind == Declaration::ForwardDecl )
    {
        if( prev->getType()->kind == Type::Interface )
            k = Expression::IntfSelect;
        else
            k = Expression::MethSelect;
    }else if( field->kind != Declaration::Field && field->kind != Declaration::Variant &&
              field->kind != Declaration::Procedure && field->kind != Declaration::ForwardDecl ) // at this point the actual proc might not yet be known
        error(cur, "expecting a field, variant or method");

    Expression* tmp = Expression::create(k, pos );
    field->used = true;
    tmp->val = QVariant::fromValue(field);
    tmp->decl = field;
    tmp->lhs = prev;
    tmp->setType(field->getType());
    return tmp;
}

Type *Parser2::getGuardedType(Declaration *d)
{
    for (int i = typeOverrides.size() - 1; i >= 0; --i) {
        if (typeOverrides[i].first == d) {
            return typeOverrides[i].second;
        }
    }
    return d->getType();
}

void Parser2::next() {
	cur = la;
	la = scanner->next();
	while( la.d_type == Tok_Invalid ) {
		errors << Error(la.d_val, la.d_lineNr, la.d_colNr, la.d_sourcePath);
		la = scanner->next();
	}
}

Token Parser2::peek(int off) {
	if( off == 1 )
		return la;
	else if( off == 0 )
		return cur;
	else
		return scanner->peek(off-1);
}

void Parser2::invalid(const char* what) {
	errors << Error(QString("invalid %1").arg(what),la.d_lineNr, la.d_colNr, la.d_sourcePath);
    next();
}

bool Parser2::expect(int tt, bool pkw, const char* where) {
	if( la.d_type == tt) { next(); return true; }
    else {
        errors << Error(QString("'%1' expected in %2").arg(tokenTypeString(tt)).arg(where),
                           la.d_lineNr, la.d_colNr, la.d_sourcePath); return false;
    }
}

void Parser2::errorEv()
{
    error(ev->getErrPos(), ev->getErr());
}

void Parser2::error(const Token& t, const QString& msg)
{
    if(msg.isEmpty())
        errors << Error("<no message>",t.d_lineNr, t.d_colNr, t.d_sourcePath);
    else
        errors << Error(msg,t.d_lineNr, t.d_colNr, t.d_sourcePath);
}

bool Parser2::error(int row, int col, const QString& msg)
{
    Q_ASSERT(!msg.isEmpty());
    errors << Error(msg, row, col, scanner->source());
    return false;
}

void Parser2::error(const RowCol& pos, const QString& msg)
{
    if(msg.isEmpty())
        errors << Error("<no message>", pos.d_row, pos.d_col, scanner->source());
    else
        errors << Error(msg, pos.d_row, pos.d_col, scanner->source());
}

Declaration* Parser2::findDecl(const Token& id)
{
    Declaration* x = mdl->findDecl(id.d_val);
    if( x == 0 )
        error(id, QString("cannot find declaration of '%1'").arg(id.d_val.constData()));
    return x;
}

bool Parser2::assigCompat(Type* lhs, Type* rhs, const RowCol& pos)
{
    if( lhs == 0 || rhs == 0 )
        return false;

    if( sameType(lhs,rhs) )
        return true;

    // Te and Tv are numeric types and Tv includes Te
    if( (lhs->isInt() && rhs->isInt()) ||
            (lhs->isUInt() && rhs->isUInt()) ||
            (lhs->isReal() && rhs->isReal()) )
        return lhs->kind >= rhs->kind;

    if( lhs->kind == Type::Pointer )
        checkPointerResolved(lhs);
    if( rhs->kind == Type::Pointer )
        checkPointerResolved(rhs);

    // a pointer to VAR cannot be assigned to a normal pointer, but pointer to any is legal
    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer && rhs->isVolatilePtr() && !lhs->isVolatilePtr() &&
            !( lhs->getType() && lhs->getType()->kind == Type::Any ) )
        return false;

    // Te and Tv are pointer types and the pointers have equal base types;
    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer && equalTypes(lhs->getType(), rhs->getType()) )
        return true;

    // Tv is an interface type and Te is a pointer to a record or object type
    if( lhs->kind == Type::Interface && rhs->kind == Type::Pointer && satisfiesIntf(lhs, rhs, pos))
        return true;

    // Te and Tv are non-open array types with the same length and have equal base types;
    if( lhs->kind == Type::Array && rhs->kind == Type::Array && lhs->len != 0 && lhs->len == rhs->len &&
            equalTypes(lhs->getType(), rhs->getType()) )
        return true;

    // T~v~ is a pointer, a procedure or interface type and `e` is NIL;
    if( ( lhs->kind == Type::Pointer || lhs->kind == Type::Proc || lhs->kind == Type::Interface ) && rhs->kind == Type::Nil )
        return true;

    // Te and Tv are pointer types and Tv is a POINTER TO ANY;
    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer && lhs->getType()->kind == Type::Any )
        return true;

    // Tv is a non-open array of CHAR, Te is an open array of CHAR;
    if( lhs->kind == Type::Array && lhs->getType()->kind == Type::CHAR && lhs->len > 0 &&
             rhs->kind == Type::Array && rhs->len == 0 && rhs->getType()->kind == Type::CHAR )
        return true;

    // Tv is a pointer to one dimensional open array, Te is a pointer to any one or more dimensional array,
    // and their element types are equal, or
    if( lhs->kind == Type::Pointer && lhs->getType()->kind == Type::Array &&
            lhs->getType()->len == 0 && lhs->getType()->getType()->kind != Type::Array &&
            rhs->kind == Type::Pointer && rhs->getType() && rhs->getType()->kind == Type::Array )
    {
        Type* base = rhs->getType()->getType();
        while( base && base->kind == Type::Array )
            base = base->getType();
        return equalTypes( lhs->getType()->getType(), base ) ;
    }

    // Tv is a pointer to a record TR and Te is a pointer to a record the first field of which is of type TR, or
    // is again a record the first field of which is of type TR.
    if( lhs->kind == Type::Pointer && lhs->getType()->kind == Type::Record &&
            rhs->kind == Type::Pointer && rhs->getType()->kind == Type::Record )
    {
        Declaration* first = !rhs->getType()->subs.isEmpty() ? rhs->getType()->subs.first() : 0;
        while(first && first->getType()->kind == Type::Record)
        {
            if( sameType(lhs->getType(), first->getType()) )
                return true;
            first = !first->getType()->subs.isEmpty() ? first->getType()->subs.first() : 0;
        }
    }

    if( lhs->kind == Type::Pointer && lhs->getType() && lhs->getType()->kind == Type::Object &&
            rhs->kind == Type::Pointer && rhs->getType() && rhs->getType()->kind == Type::Object &&
                Type::isSubtype(lhs->getType(),rhs->getType()) )
        return true;

    if( lhs->kind == Type::Object && rhs->kind == Type::Object && Type::isSubtype(lhs,rhs) )
        return true;

    if( lhs->kind == Type::Proc && rhs->kind == Type::Proc )
        return lhs->typebound == rhs->typebound &&
                matchFormals(lhs->subs, rhs->subs) && matchResultType(lhs->getType(),rhs->getType());

    return false;
}

bool Parser2::assigCompat(Type* lhs, Declaration* rhs, const RowCol& pos)
{
#if 0
    if( rhs->kind == Declaration::ConstDecl && rhs->getType()->kind == Type::UniInt )
    {
        Type* t = lhs && lhs->isInt() ? ev->smallestIntType(rhs->data) : ev->smallestUIntType(rhs->data);
        rhs->setType(t);
    }
#endif

    Type* rhsT = rhs->getType();

    // Tv is a procedure type and e is the name of a procedure whose formal parameters match those of Tv.
    if( rhs->kind == Declaration::Procedure || rhs->kind == Declaration::ForwardDecl )
    {
        if( lhs->kind == Type::Proc )
        {
            if( lhs->typebound != rhs->typebound )
                return false;
            return matchFormals(lhs->subs, rhs->getParams(false)) && matchResultType(lhs->getType(),rhsT);
        }else
            return false;
    }

    // Tv is an enumeration type and e is a valid element of the enumeration;
    if( lhs->kind == Type::ConstEnum )
        return lhs->subs.contains(rhs);

    if( lhs->isCharArray() && lhs->len > 0 &&
            rhs->kind == Declaration::ConstDecl && rhsT->kind == Type::StrLit )
        return strlen(rhs->data.toByteArray().constData()) < lhs->len;

    if( lhs->isByteArray() && lhs->len > 0 &&
            rhs->kind == Declaration::ConstDecl && rhsT->kind == Type::ByteArrayLit )
        return rhs->data.toByteArray().size() == lhs->len;

    // A string of length 1 can be used wherever a character constant is allowed and vice versa.
    if( lhs->kind == Type::CHAR && rhs->kind == Declaration::ConstDecl && rhsT->kind == Type::StrLit )
        return strlen(rhs->data.toByteArray().constData()) == 1;

    if( rhs->kind == Declaration::ConstDecl && rhsT->kind == Type::UniInt )
        rhsT = lhs && lhs->isInt() ? ev->smallestIntType(rhs->data) : ev->smallestUIntType(rhs->data);

    return assigCompat(lhs, rhsT, pos);
}

bool Parser2::assigCompat(Type* lhs, Expression* rhs, const RowCol& pos)
{
    if( lhs == 0 || rhs == 0 )
        return false;

    if( rhs->kind == Expression::TypeDecl )
        return false;

    // T~v~ is a signed or unsigned integer and `e` is a
    // _universal integer_, and T~v~ _includes_ the smallest integer type
    // necessary to represent `e`
    ev->bindUniInt(rhs, lhs->isInt());

    if( rhs->kind == Expression::ConstDecl || rhs->kind == Expression::ProcDecl ||
            rhs->kind == Expression::MethSelect || rhs->kind == Expression::IntfSelect )
    {
        Declaration* d = rhs->decl;
        Q_ASSERT(d);
        if( d->kind == Declaration::ConstDecl && d->getType()->kind == Type::UniInt )
        {
            Type* rhsT = lhs && lhs->isInt() ? ev->smallestIntType(d->data) : ev->smallestUIntType(d->data);
            rhs->setType(rhsT);
            return assigCompat(lhs, rhsT, pos);
        }else
            return assigCompat(lhs, d, pos );
    }

    // Tv is a non-open array of CHAR, Te is a string literal
    if( lhs->isCharArray() && lhs->len > 0 && rhs->getType()->kind == Type::StrLit)
        return rhs->strLitLen() < lhs->len;

    if( lhs->isByteArray() && lhs->len > 0 && rhs->getType()->kind == Type::ByteArrayLit )
        return rhs->val.toByteArray().size() <= lhs->len;


    // A string of length 1 can be used wherever a character constant is allowed and vice versa.
    if( lhs->kind == Type::CHAR && rhs->getType()->kind == Type::StrLit )
        return rhs->strLitLen() == 1;

    return assigCompat(lhs, rhs->getType(), pos);
}

bool Parser2::paramCompat(Declaration* lhs, Expression* rhs)
{
    Q_ASSERT(lhs->kind == Declaration::ParamDecl);

    // Tf is a pointer to an open array of CHAR, f is CONST, and a is string literal
    // NOTE: signatures reconstructed from MIL have no const params, so we accept a string literal there as well
    if( (lhs->visi == Node::ReadOnly || lhs->getModule()->extern_) && lhs->getType()->kind == Type::Pointer &&
            lhs->getType()->getType()->kind == Type::Array && lhs->getType()->getType()->getType()->kind == Type::CHAR &&
            lhs->getType()->getType()->len == 0 && rhs->getType()->kind == Type::StrLit )
        return true;

    if( rhs->kind == Expression::TypeDecl )
        return false;
    if( rhs->kind == Expression::ProcDecl || rhs->kind == Expression::MethSelect || rhs->kind == Expression::IntfSelect )
        return assigCompat(lhs->getType(),rhs, rhs->pos);

    // Tf and Ta are equal types, or Ta is assignment compatible with Tf
    return equalTypes(lhs->getType(),rhs->getType()) || assigCompat(lhs->getType(),rhs, rhs->pos);
}

bool Parser2::matchFormals(const QList<Declaration*>& a, const QList<Declaration*>& b) const
{
    if( a.size() != b.size() )
        return false;
    const bool reconstructedFromMil = !a.isEmpty() && (a[0]->getModule()->extern_ || b[0]->getModule()->extern_);
    for( int i = 0; i < a.size(); i++ )
    {
        if( i == a.size() - 1 && a[i]->name == ".." && a[i]->name != b[i]->name )
            return false;
        if( !reconstructedFromMil && a[i]->visi != b[i]->visi )
            // NOTE: this doesn't work for signatures reconstructed from MIL because latter has no const params
            return false;
        if( !equalTypes(a[i]->getType(), b[i]->getType()) )
            return false;
    }
    return true;
}

bool Parser2::matchResultType(Type* lhs, Type* rhs) const
{
    if( lhs == 0 && rhs == 0 )
        return true;
    if( lhs == 0 )
        return rhs->kind == Type::NoType;
    if( rhs == 0 )
        return lhs->kind == Type::NoType;
    return equalTypes(lhs,rhs) || (lhs->kind == Type::NoType && rhs->kind == Type::NoType);
}

bool Parser2::sameType(Type* lhs, Type* rhs) const
{
    return lhs == rhs;
}

bool Parser2::equalTypes(Type* lhs, Type* rhs) const
{
    // Ta and Tb are the same type,
    if(sameType(lhs,rhs))
        return true;

    if( lhs == 0 || rhs == 0 )
        return false;

    // Ta and Tb are pointer types with equal base types, both or neither to VAR
    if( lhs->kind == Type::Pointer && rhs->kind == Type::Pointer && lhs->len == rhs->len &&
            equalTypes(lhs->getType(), rhs->getType()) )
        return true;

    // Ta and Tb are open array types with equal element types, or
    // Ta and Tb are non-open array types with same length and equal element types, or
    if( lhs->kind == Type::Array && rhs->kind == Type::Array && lhs->len == rhs->len &&
            equalTypes(lhs->getType(), rhs->getType()) )
        return true;

    // Ta and Tb are procedure types whose formal parameters match,
    // and are both either type-bound or not
    if( lhs->kind == Type::Proc && rhs->kind == Type::Proc && lhs->typebound == rhs->typebound &&
            matchFormals(lhs->subs,rhs->subs) && matchResultType(lhs->getType(), rhs->getType()))
        return true;

    return false;
}

bool Parser2::comparablePointers(Type* lhs, Type* rhs)
{
    checkPointerResolved(lhs);
    checkPointerResolved(rhs);
    Type* lb = lhs->getType();
    Type* rb = rhs->getType();
    if( lb == 0 || rb == 0 )
        return false;
    if( lb->kind == Type::Any || rb->kind == Type::Any )
        return true;
    if( equalTypes(lb, rb) )
        return true;
    return Type::isSubtype(lb, rb) || Type::isSubtype(rb, lb);
}

void Parser2::ForwardDeclaration()
{
    procedure();
    expect(Tok_Hat, false, "ProcedureDeclaration");

    Declaration* procDecl = ProcedureHeader(true, 0);
    if( procDecl == 0 )
        return;
    if( la.d_type == Tok_INVAR )
    {
        expect(Tok_INVAR, true, "ForwardDeclaration");
        procDecl->invar = true;
        foreach( Declaration* param, procDecl->getParams(true) )
            if( !isInvarParameterType(param) )
                error(param->pos, "type not allowed in INVAR procedures");
    }
    procDecl->kind = Declaration::ForwardDecl;
    mdl->closeScope();
    forwards << procDecl;

    QByteArray binding;
    if( procDecl->typebound )
        binding = ev->toQuali(procDecl->link->getType()->getType()).second; // receiver is always pointer to T
    out->beginProc(ev->toQuali(procDecl).second, procDecl->pos, mdl->getTopScope()->kind == Declaration::Module &&
                   procDecl->visi > 0, Mil::ProcData::Forward, binding);

    const QList<Declaration*> params = procDecl->getParams(true);
    foreach( Declaration* p, params )
        out->addArgument(ev->toQuali(p->getType()),p->name, p->pos); // the SELF param is explicit
    if( procDecl->getType() && procDecl->getType()->kind != Type::NoType )
        out->setReturnType(ev->toQuali(procDecl->getType()));
    out->endProc(RowCol());
}

Expression* Parser2::number() {
    Expression* res = 0;
	if( la.d_type == Tok_integer ) {
        res = integer();
	} else if( la.d_type == Tok_real ) {
        res = Expression::create(Expression::Literal,la.toRowCol());
        expect(Tok_real, false, "number");
        QByteArray str = cur.d_val;
        str.replace('_',"");
        if( str.contains('d') || str.contains('D') )
        {
            str.replace('d','e');
            str.replace('D','E');
            res->setType(mdl->getType(Type::FLT64));
        }else if( str.contains('s') || str.contains('S') )
        {
            str.replace('f','e');
            str.replace('F','E');
            res->setType(mdl->getType(Type::FLT32));
        }else
        {
            if( cur.d_double )
                res->setType(mdl->getType(Type::FLT64));
            else
                res->setType(mdl->getType(Type::FLT32));
       }
        res->val = str.toDouble(); // we save double in any case
    } else
		invalid("number");
    return res;
}

Expression*Parser2::integer()
{
    Expression* res = Expression::create(Expression::Literal,la.toRowCol());
    expect(Tok_integer, false, "number");
    QByteArray number = cur.d_val.toLower();
    number.replace('_',"");
    Type* type = 0;
    bool signed_ = false;
    bool unsigned_ = false;

    if( number.size() > 1 && number[number.size()-1] == 'u' )
    {
        unsigned_ = true;
        number.chop(1); // suffix u
    }else if( number.size() > 1 && number[number.size()-1] == 'i' )
    {
        signed_ = true;
        number.chop(1); // suffix i
    }else if( number.size() > 2 && number[number.size()-2] == 'u' )
    {
        // suffix u1, u2, u4 or u8
        switch(number[number.size()-1])
        {
        case '1':
            type = mdl->getType(Type::UINT8);
            break;
        case '2':
            type = mdl->getType(Type::UINT16);
            break;
        case '4':
            type = mdl->getType(Type::UINT32);
            break;
        case '8':
            type = mdl->getType(Type::UINT64);
            break;
        default:
            error(cur,QString("invalid integer suffix 'u%1'").arg(number[number.size()-1]));
        }
        number.chop(2);
    }else if( number.size() > 2 && number[number.size()-2] == 'i' )
    {
        // suffix i1, i2, i4 or i8
        switch(number[number.size()-1])
        {
        case '1':
            type = mdl->getType(Type::INT8);
            break;
        case '2':
            type = mdl->getType(Type::INT16);
            break;
        case '4':
            type = mdl->getType(Type::INT32);
            break;
        case '8':
            type = mdl->getType(Type::INT64);
            break;
        default:
            error(cur,QString("invalid integer suffix 'i%1'").arg(number[number.size()-1]));
        }
        number.chop(2);
    }
    const char suffix = ( number.size() > 1 ? number[number.size()-1] : '0' );
    if( !::isdigit(suffix) )
        number.chop(1);
    bool ok = true;
    switch(suffix)
    {
    case 'o':
        res->val = signed_ ? number.toLongLong(&ok,8) : number.toULongLong(&ok,8);
        break;
    case 'b':
        res->val = signed_ ? number.toLongLong(&ok,2) : number.toULongLong(&ok,2);
        break;
    case 'h':
        res->val = signed_ ? number.toLongLong(&ok,16) : number.toULongLong(&ok,16);
        break;
    default:
        res->val = signed_ ? number.toLongLong(&ok) : number.toULongLong(&ok);
        break;
    }
    if( !ok )
        error(cur,"invalid number");

    if( signed_ || unsigned_ )
    {
        Type* derived = signed_ ? ev->smallestIntType(res->val) : ev->smallestUIntType(res->val);

        if( type == 0 )
            type = derived;
        else if( derived->kind > type->kind )
            error(cur,"the given constant value cannot be represented by the given type");

    }else if( type == 0 )
        type = mdl->getType(Type::UniInt);
    res->setType(type);
    return res;
}

Parser2::Quali Parser2::qualident() {
    Quali res;
	if( ( peek(1).d_type == Tok_ident && peek(2).d_type == Tok_Dot )  ) {
		expect(Tok_ident, false, "qualident");
        res.first = cur;
		expect(Tok_Dot, false, "qualident");
	}
	expect(Tok_ident, false, "qualident");
    res.second = cur;
    return res;
}

Parser2::IdentDef Parser2::identdef() {
    IdentDef res;
    res.visi = defaultVisi;
	expect(Tok_ident, false, "identdef");
    res.name = cur;
    if( la.d_type == Tok_Star || la.d_type == Tok_Minus || la.d_type == Tok_Tilde ) {
		if( la.d_type == Tok_Star ) {
			expect(Tok_Star, false, "identdef");
            res.visi = Node::ReadWrite;
		} else if( la.d_type == Tok_Minus ) {
			expect(Tok_Minus, false, "identdef");
            res.visi = Node::ReadOnly;
        } else if( la.d_type == Tok_Tilde ) {
            expect(Tok_Minus, false, "identdef");
            res.visi = Node::Private;
		} else
			invalid("identdef");
	}
    return res;
}

void Parser2::ConstDeclaration() {
    const IdentDef id = identdef();
	expect(Tok_Eq, false, "ConstDeclaration");
    Declaration* d = addDecl(id, Declaration::ConstDecl);
    Token t = la;
    const int errorsBefore = errors.size();
    Expression* e = ConstExpression(0);
    const bool evaluated = e && errors.size() == errorsBefore && ev->evaluate(e);
    if( e && !evaluated )
    {
        if( errors.size() == errorsBefore )
            errorEv();
    }
    if( evaluated && e->getType() && !e->getType()->isSimple() &&
            e->getType()->kind != Type::StrLit && e->getType()->kind != Type::ConstEnum )
        error(e->pos, "constant declarations only support basic types and string literals");
    Value v;
    if( evaluated )
        v = ev->pop();
    if( v.type == 0 && e )
        v.type = e->getType();
    if( v.type == 0 )
        v.type = mdl->getType(Type::NoType);
    d->data = v.val;
    d->setType(v.type);
    if( d->outer->kind == Declaration::Module && d->visi > Declaration::Private && v.type->kind != Type::NoType )
    {
        // only bool and char are explicit; an integer constant is an untyped literal
        const bool typed = v.type->kind == Type::BOOL || v.type->kind == Type::CHAR;
        out->addConst(typed ? ev->toQuali(v.type) : Qualident(), d->name, d->pos, v.val );
    }
    Expression::deleteAllExpressions();
}

Expression* Parser2::ConstExpression(Type* hint) {
    const Token tok = la;
    Expression* res = expression(hint);
    if( res == 0 )
        return 0;
    if( !res->isConst() ) {
        error(tok, QString("expression is not constant"));
        return 0;
    }
    return res;
}

void Parser2::TypeDeclaration() {
    const IdentDef id = identdef();
	expect(Tok_Eq, false, "TypeDeclaration");
    Type* t = 0;

    // declare the type immediately so it is known in the forthcoming declaration
    // NOTE: we no longer support this, instead use the Item = pointer to ItemDesc trick
#ifdef HAVE_SELFREF
    Declaration* d = addDecl(id,Declaration::TypeDecl);
#else
    thisDecl = 0;
#endif
    Quali q;

    if( FIRST_NamedType(la.d_type) ) {
        t = NamedType(&q); // for alias types
    }else
        t = type(false);

#ifndef HAVE_SELFREF
    Declaration* d = addDecl(id,Declaration::TypeDecl);
#endif
    if( t && t->kind > Type::MaxBasicType && t->decl == 0 )
    {
        t->decl = d;
        d->ownstype = true;
    }
    d->setType(t);

    if( (t && t->kind == Type::Pointer && t->getType()->kind == Type::Object) || (t && t->kind == Type::Object) )
    {
        Type* obj = t;
        if( obj->kind == Type::Pointer )
            obj = obj->getType();

        Type* super = obj->getType();
        if( super )
        {
            if( super->kind == Type::Pointer )
                super = super->getType();
            super->decl->hasSubs = true;
            d->data = QVariant::fromValue(super->decl);
            subs[super->decl].append(d);
        }
    }else if( t && t->kind == Type::Interface )
    {
        foreach( Declaration* sub, t->subs )
            sub->outer = d;
    }

    thisDecl = 0;
    if( t && !q.second.d_val.isEmpty() ) {
        // handle the case where the declaration points to a named type, i.e. the name of this declaration is associated with
        // an existing declaration
        Mil::Quali milq;
        milq.second = q.second.d_val;
        if( !q.first.d_val.isEmpty() )
        {
            Declaration* import = mdl->findDecl(q.first.d_val);
            if( import && import->kind == Declaration::Import )
            {
                Declaration* impmod = import->data.value<Import>().resolved;
                if( impmod )
                    milq.first = impmod->data.value<ModuleData>().fullName;
            }
            if( milq.first.isEmpty() )
                milq.first = q.first.d_val;
        }else if( t->isNumber() && t->decl )
            milq.second = t->decl->name; // otherwise sends names like INTEGER or LONGINT
        out->addType(d->name,d->pos,t->decl->isPublic(),milq, Mil::EmiTypes::Alias);
    } else
        emitType(t);
}

Type* Parser2::type(bool needsHelperDecl) {
    Type* res = mdl->getType(Type::Undefined);
    bool isNewType = true;
	if( FIRST_NamedType(la.d_type) ) {
        res = NamedType();
        isNewType = false; // this is just a (temporary) reference to an pre-existing type
	} else if( FIRST_ArrayType(la.d_type) ) {
        res = ArrayType();
	} else if( FIRST_RecordType(la.d_type) ) {
        res = RecordType();
    } else if( FIRST_ObjectType(la.d_type) ) {
        res = ObjectType();
    } else if( FIRST_PointerType(la.d_type) ) {
        res = PointerType();
	} else if( FIRST_ProcedureType(la.d_type) ) {
        res = ProcedureType();
	} else if( FIRST_enumeration(la.d_type) ) {
        res = enumeration();
    } else if( FIRST_InterfaceType(la.d_type) ) {
        res = InterfaceType();
    }  else
		invalid("type");
    if( res && res->kind != Type::Undefined && isNewType && needsHelperDecl )
    {
        // if the type is not directly owned by a declaration (because it is declared in place and anonymously)
        // we need a helper declaration with a artificial ident so we can refer to it in the IR, which doesn't
        // support in-place type declarations.
        if( res->kind == Type::Array || res->kind == Type::Pointer )
        {
            Type* res2 = addHelperType(res);
            if( res2 != res )
            {
                isNewType = false;
                res = res2;
            }else
                addHelper(res);
        }else
            addHelper(res);
    }
    if( isNewType )
        allTypes.append(res);
    return res;
}

Type* Parser2::NamedType(Quali* qout,bool allowUnresovedLocal) {
    // allowUnresovedLocal==true...allow pointer base to reference not yet declared record
    const Token tok = la;
    Declaration* d = resolveQualident(qout, allowUnresovedLocal);
    if( d == 0 )
        return 0;
    if( d->kind != Declaration::TypeDecl )
        error(tok, QString("invalid type: %1").arg(d->name.constData()) );
#ifdef HAVE_SELFREF
    if( !allowUnresovedLocal && thisDecl && thisDecl == d )
    {
        // this is a reference to the current type declaration.
        Q_ASSERT( d->getType() == 0 );
        if( !typeStack.isEmpty() &&
                ( (typeStack.first()->kind == Type::Pointer && (typeStack.last()->kind == Type::Record || typeStack.last()->kind == Type::Object)) ||
                  typeStack.last()->kind == Type::Pointer ))
        {
            typeStack.first()->decl = thisDecl;
            return typeStack.first(); // this is legal, e.g. T1 = POINTER TO RECORD t: T1 END
        }else
        {
            error(tok, "invalid self referencing type declaration" );
            return 0;
        }
    }else
#endif
        return d->getType();
}

Type* Parser2::ArrayType() {
    Type* arr = new Type();
    arr->kind = Type::Array;
    typeStack.push_back(arr);
    Type* etype = 0;
    quint32 len = 0;
    Token tok,tok2;
	if( la.d_type == Tok_ARRAY ) {
		expect(Tok_ARRAY, true, "ArrayType");
        arr->pos = cur.toRowCol();
		if( FIRST_length(la.d_type) ) {
            tok = la;
            length(len);
		}
		expect(Tok_OF, true, "ArrayType");
        tok2 = la;
        etype = type();
	} else if( la.d_type == Tok_Lbrack ) {
		expect(Tok_Lbrack, false, "ArrayType");
        arr->pos = cur.toRowCol();
        if( FIRST_length(la.d_type) ) {
            tok = la;
            length(len);
        }
		expect(Tok_Rbrack, false, "ArrayType");
        tok2 = la;
        etype = type();
	} else
		invalid("ArrayType");

    openArrayError(tok2,etype);
    // we don't support array of open array, because MIL newarr only takes one dimension from stack
    // and references the element type, not the array type; we could add a MIL newarrnd operation if unavoidable
    invalidTypeError(tok2,etype);
    arr->len = len;
    arr->setType(etype);
    typeStack.pop_back();
    return arr;
}

void Parser2::length(quint32& len) {
	if( FIRST_ConstExpression(la.d_type) ) {
        const Token tok = la;
        Expression* lenExpr = ConstExpression(0);
        if( lenExpr == 0 ) {
            len = 1;
            return;
        }
        ev->bindUniInt(lenExpr, false);
        if( !ev->evaluate(lenExpr) )
            errorEv();
        Value v = ev->pop();
        if( v.type == 0 || !v.type->isUInt() )
        {
            error(tok,QString("an array length must be empty or an unsigned integer"));
            len = 1;
        }else
        {
            len = v.val.toUInt();
            // len == 0 is allowed because that's what we get when len is generic constant before instantiation
            if( len == 0 )
                len = 1; // we do this because len == 0 means open array in this AST
        }
    } else
		invalid("length");
}

Type* Parser2::RecordType() {
	expect(Tok_RECORD, true, "RecordType");
    Type* rec = new Type();
    rec->pos = cur.toRowCol();
    rec->kind = Type::Record;
    typeStack.push_back(rec);
    mdl->openScope(0);
	if( FIRST_FixedPart(la.d_type) ) {
        FixedPart();
	}
	if( FIRST_VariantPart(la.d_type) ) {
        VariantPart();
	}
	expect(Tok_END, true, "RecordType");
    rec->subs = toList(mdl->closeScope(true));
    typeStack.pop_back();
    return rec;
}

Type* Parser2::ObjectType() {
    expect(Tok_OBJECT, true, "ObjectType");
    if( ev->langLevel < 4 )
        error(cur,"object types not available on current language level");
    Type* rec = new Type();
    rec->pos = cur.toRowCol();
    rec->kind = Type::Object;
    typeStack.push_back(rec);
    mdl->openScope(0);
    if( la.d_type == Tok_Lpar ) {
        expect(Tok_Lpar, false, "ObjectType");
        const Token tok = la;
        Declaration* d = resolveQualident();
        if( d == 0 || d->kind != Declaration::TypeDecl )
            error(tok, "base type reference is not a type declaration");
        else
        {
            Type* t = d->getType();
            if( t && t->kind == Type::Pointer )
                t = t->getType();
            if( t == 0 || t->kind != Type::Object )
                error(tok, "base type must be an object type");
            else
                rec->setType(t);
        }
        expect(Tok_Rpar, false, "ObjectType");
    }
    while( FIRST_IdentList(la.d_type) ) {
        const IdentDefList l = IdentList();
        expect(Tok_Colon, false, "ObjectType");
        const Token tok = la;
        Type* t = type();
        if( la.d_type == Tok_Semi ) {
            expect(Tok_Semi, false, "ObjectType");
        }
        openArrayError(tok,t);
        invalidTypeError(tok,t);
        for(int i = 0; i < l.size(); i++ )
        {
            Declaration* d = addDecl(l[i],Declaration::Field);
            d->setType(t);
        }
    }
    expect(Tok_END, true, "ObjectType");
    rec->subs = toList(mdl->closeScope(true));
    typeStack.pop_back();
    return rec;
}

bool Parser2::inline_() {
    bool res = false;
	if( la.d_type == Tok_INLINE ) {
		expect(Tok_INLINE, true, "inline_");
        res = true;
	} else if( la.d_type == Tok_IN ) {
		expect(Tok_IN, true, "inline_");
        res = true;
	} else
		invalid("inline_");
    return res;
}

void Parser2::VariantPart() {
	expect(Tok_CASE, true, "VariantPart");
    if( la.d_type == Tok_Bar ) {
        expect(Tok_Bar, false, "VariantPart");
    }
    Variant();
    if( la.d_type == Tok_Bar )
    {
        while( la.d_type == Tok_Bar ) {
            if( la.d_type == Tok_Bar ) {
                expect(Tok_Bar, false, "VariantPart");
            }
            Variant();
        }
    }else
    {
        while( FIRST_inline_(la.d_type) || FIRST_identdef(la.d_type) ) {
            Variant();
        }
    }
}

void Parser2::Variant()
{
    bool isInl = false;
    if( FIRST_inline_(la.d_type) ) {
        inline_();
        isInl = true;
    }
    const IdentDef id = identdef();
    expect(Tok_Colon, false, "VariantPart");
    const Token tok = la;
    Type* t = type();
    if( la.d_type == Tok_Semi ) {
        expect(Tok_Semi, false, "VariantPart");
    }
    openArrayError(tok,t);
    if( t && t->kind == Type::Object )
        error(tok, "record variant parts cannot be of object type");
    if( t && isInl && t->kind != Type::Record )
        error(tok, "only record types can be inlined");
    invalidTypeError(tok,t);
    Declaration* d = addDecl(id,Declaration::Variant);
    d->inline_ = isInl;
    d->setType(t);
}

void Parser2::FixedPart() {
    FieldList();
	if( la.d_type == Tok_Semi ) {
		expect(Tok_Semi, false, "FixedPart");
	}
	while( FIRST_FieldList(la.d_type) ) {
        FieldList();
		if( la.d_type == Tok_Semi ) {
			expect(Tok_Semi, false, "FixedPart");
		}
	}
}

void Parser2::FieldList() {
	if( FIRST_IdentList(la.d_type) ) {
        const IdentDefList l = IdentList();
		expect(Tok_Colon, false, "FieldList");
        const Token tok = la;
        Type* t = type();
        quint8 bits = 0;
        if( la.d_type == Tok_BITS ) {
            expect(Tok_BITS, false, "FieldList");
            const Token tok = la;
            Expression* e = integer();
            if( e )
            {
                const qint64 i = e->val.toLongLong();
                if( i < 0 || i > 64 )
                    error(tok, "invalid bit size");
                else
                    bits = i;
            }
        }
        openArrayError(tok,t);
        invalidTypeError(tok,t);
        for(int i = 0; i < l.size(); i++ )
        {
            Declaration* d = addDecl(l[i],Declaration::Field);
            d->setType(t);
            d->id = bits;
        }
    } else if( la.d_type == Tok_2Dot ) {
        expect(Tok_2Dot, false, "FieldList");
        expect(Tok_BITS, false, "FieldList");
        const Token tok = la;
        Declaration* d = addDecl(tok, 0,Declaration::Field);
        Expression* e = integer();
        if( e )
        {
            const qint64 i = e->val.toLongLong();
            if( i < 0 || i > 64 )
                error(tok, "invalid bit size");
            else
                d->id = i;
        }
    } else if( FIRST_inline_(la.d_type) ) {
        const bool isInl = inline_();
        const IdentDef id = identdef();
		expect(Tok_Colon, false, "FieldList");
        const Token tok = la;
        Type* t = type();
        openArrayError(tok,t);
        invalidTypeError(tok,t);
        if( t && isInl && t->kind != Type::Record && t->kind != Type::Object )
            error(tok, "only record and object types can be inlined");
        Declaration* d = addDecl(id,Declaration::Field);
        d->inline_ = true;
        d->setType(t);
    } else
		invalid("FieldList");
}

Parser2::IdentDefList Parser2::IdentList() {
    IdentDefList res;
    res << identdef();
	while( la.d_type == Tok_Comma || FIRST_identdef(la.d_type) ) {
		if( la.d_type == Tok_Comma ) {
			expect(Tok_Comma, false, "IdentList");
		}
        res << identdef();
	}
    return res;
}

Type* Parser2::PointerType() {
    const Token tok = la;
	if( la.d_type == Tok_POINTER ) {
		expect(Tok_POINTER, true, "PointerType");
		expect(Tok_TO, true, "PointerType");
	} else if( la.d_type == Tok_Hat ) {
		expect(Tok_Hat, false, "PointerType");
	} else
		invalid("PointerType");

    Type* res = new Type();
    res->pos = tok.toRowCol();
    res->kind = Type::Pointer;
    if( la.d_type == Tok_VAR ) {
        expect(Tok_VAR, true, "PointerType");
        res->len = 1; // pointer to volatile
    }
    typeStack.push_back(res);

    if( FIRST_NamedType(la.d_type) ) {
        const Token tok = la;
        Quali q;
        Type* t = NamedType(&q, true);
        if( t == 0 )
        {
            res->setType(mdl->getType(Type::Undefined));
            if( q.first.d_val.isEmpty() )
            {
                // we're looking for a local declaration
                res->deferred = true;
                deferred.back() << qMakePair(res,tok);
            } // else import error already reported
        }else
            res->setType(t);
    }else
        res->setType(type());

    typeStack.pop_back();
    return res;
}

Type* Parser2::enumeration() {
	expect(Tok_Lpar, false, "enumeration");
    Type* res = new Type();
    res->kind = Type::ConstEnum;
    res->pos = cur.toRowCol();
    typeStack.push_back(res);
    if( FIRST_constEnum(la.d_type) ) {
        res->subs = constEnum();
        foreach( Declaration* d, res->subs )
            d->setType(res);
    } else
		invalid("enumeration");
	expect(Tok_Rpar, false, "enumeration");
    typeStack.pop_back();
    return res;
}

DeclList Parser2::constEnum() {
	expect(Tok_ident, false, "constEnum");

    DeclList res;

    qint64 index = 0;

    Declaration* d = addDecl(cur, 0, Declaration::ConstDecl);

	if( la.d_type == Tok_Eq ) {
		expect(Tok_Eq, false, "constEnum");
		const Token tok = la;
		Expression* e = ConstExpression(0);
		if( e ) {
		    if( !ev->evaluate(e) )
		        errorEv();
		    Value v = ev->pop();
		    if( !v.type->isInteger() )
		        error(tok,"expecting an integer");
		    else
		        index = v.val.toLongLong();
		}
	}

    d->data = index;
    res << d;

	while( la.d_type == Tok_Comma || la.d_type == Tok_ident ) {
		if( la.d_type == Tok_Comma ) {
			expect(Tok_Comma, false, "constEnum");
		}
		expect(Tok_ident, false, "constEnum");
        d = addDecl(cur, 0, Declaration::ConstDecl);
        d->data = ++index;
        res << d;
    }
    return res;
}

void Parser2::VariableDeclaration() {
    const IdentDefList ids = IdentList();
	expect(Tok_Colon, false, "VariableDeclaration");
    const Token tok = la;
    Type* t = type();
    if( t == 0 )
        return;
    openArrayError(tok,t);
    invalidTypeError(tok,t);
    Declaration* outer = mdl->getTopScope();
    foreach( const IdentDef& id, ids )
    {
        bool doublette = false;
        Declaration* d = addDecl(id,outer->kind == Declaration::Module ?
                                     Declaration::VarDecl : Declaration::LocalDecl,
                                 &doublette);
        if( doublette )
            continue;
        d->outer = outer;
        d->setType(t);
        if( d->kind == Declaration::LocalDecl && outer->kind == Declaration::Procedure &&
                outer->invar && !isInvarValueType(t) )
            error(d->pos, "type not allowed in INVAR procedures");
        if( d->kind == Declaration::VarDecl )
            out->addVariable(ev->toQuali(d->getType()),d->name, d->pos);
        else
            out->addLocal(ev->toQuali(d->getType()),d->name, d->pos);
    }
}

Expression*Parser2::toExpr(Declaration* d, const RowCol& rc)
{
    Expression::Kind k = Expression::Invalid;
    QVariant val;

    switch( d->kind )
    {
    case Declaration::Builtin:
        k = Expression::Builtin;
        val = d->id;
        break;
    case Declaration::Procedure:
    case Declaration::ForwardDecl:
        k = Expression::ProcDecl;
        val = QVariant::fromValue(d);
        if( d->kind == Declaration::ForwardDecl )
            d->used = true;
        break;
    case Declaration::ConstDecl:
        k = Expression::ConstDecl;
        val = QVariant::fromValue(d);
        break;
    case Declaration::VarDecl:
        k = Expression::ModuleVar;
        val = QVariant::fromValue(ev->toQuali(d));
        break;
    case Declaration::LocalDecl:
    case Declaration::ParamDecl:
        Q_ASSERT(d->outer);
        val = d->outer->getIndexOf(d);
        Q_ASSERT(val.toInt() != -1 );
        k = d->kind == Declaration::LocalDecl ? Expression::LocalVar : Expression::Param;
        break;
    case Declaration::TypeDecl:
        k = Expression::TypeDecl;
        val = QVariant::fromValue(ev->toQuali(d));
        break;
    default:
        error(rc.d_row, rc.d_col, "invalid designator");
        return 0;
    }
    Expression* res = Expression::create(k,rc);
    res->decl = d;
    res->val = val;
    res->setType(getGuardedType(d));
    res->visi = d->visi;
    return res;
}

void Parser2::emitType(Type* t)
{
    if( t == 0 || t->decl == 0 )
        return;
    Q_ASSERT( t && t->decl );
    if( t->kind == Type::Record || t->kind == Type::Object || t->kind == Type::Proc )
    {
        if( t->kind == Type::Record )
        {
            DeclList fixed, variant;
            foreach( Declaration* field, t->subs )
            {
                if( field->kind == Declaration::Field )
                    fixed << field;
                else if( field->kind == Declaration::Variant )
                    variant << field;
            }
            const QByteArray name = ev->toQuali(t).second;
            const QByteArray name2 = Token::getSymbol(name + "$Var$");

            // represent a variant record as a struct with embedded union, even if there is no fixed part
            if( !variant.isEmpty() )
            {
                out->beginType(name2,t->decl->pos,t->decl->isPublic(), Mil::EmiTypes::Union );
                foreach( Declaration* field, variant )
                    out->addField(field->name,field->pos,ev->toQuali(field->getType()),field->isPublic(),field->id);
                out->endType();
            }

            out->beginType(name,t->decl->pos,t->decl->isPublic(), Mil::EmiTypes::Struct );
            foreach( Declaration* field, fixed )
                out->addField(field->name,field->pos,ev->toQuali(field->getType()),field->isPublic(),field->id);
            if( !variant.isEmpty() )
                out->addField(Token::getSymbol("$"),variant.first()->pos,Qualident(QByteArray(), name2),variant.first()->isPublic());
        }else if( t->kind == Type::Object )
        {
            Type* base = t->getType();
            if( base && base->kind == Type::Pointer )
                base = base->getType();
            Mil::Quali super;
            if( base )
                super = ev->toQuali(base);
            out->beginType(ev->toQuali(t).second,t->decl->pos,t->decl->isPublic(), Mil::EmiTypes::Object, super );
            foreach( Declaration* field, t->subs )
                out->addField(field->name,field->pos,ev->toQuali(field->getType()),field->isPublic(),field->id);
        }else
        {
            out->beginType(ev->toQuali(t).second,t->decl->pos,t->decl->isPublic(),
                           t->typebound ? Mil::EmiTypes::MethType : Mil::EmiTypes::ProcType );
            foreach( Declaration* param, t->subs )
                out->addArgument(ev->toQuali(param->getType()), param->name, param->pos);
            if( t->getType() && t->getType()->kind != Type::NoType )
                out->setReturnType(ev->toQuali(t->getType()));
        }
        out->endType();
    }else if( t->kind == Type::Pointer || t->kind == Type::Array )
    {
        Qualident base;
        if( t->deferred )
        {
            for( int i = 0; i < deferred.back().size(); i++ )
            {
                if( deferred.back()[i].first == t )
                {
                    // if we come here, we need to send a yet unresoved pointer to MIL
                    // we know that the pointer base must be local, and we have to prefix the name with the procedure path
                    Q_ASSERT(t->decl && t->decl->outer);
                    base = ev->toQuali(t->decl->outer); // get the path of the outer procedure if any
                    if( !base.second.isEmpty() )
                        base.second = Token::getSymbol(base.second + "$" + deferred.back()[i].second.d_val);
                    else
                        base.second = deferred.back()[i].second.d_val;
                    break;
                }
            }
        }else
            base = t && t->getType() ? ev->toQuali(t->getType()) : Qualident();
        out->addType(ev->toQuali(t).second,t->decl->pos, t->decl->isPublic(),base,
                     t->kind == Type::Pointer ? Mil::EmiTypes::Pointer : Mil::EmiTypes::Array, t->len );
    }else if( t->kind == Type::ConstEnum )
    {
        out->addType(ev->toQuali(t).second, t->decl->pos,t->decl->isPublic(),
                     qMakePair(QByteArray(),Token::getSymbol("int32")),
                     Mil::EmiTypes::Alias);
    }else if( t->kind == Type::Generic )
    {
        out->addType(ev->toQuali(t).second, t->decl->pos,t->decl->isPublic(),
                     ev->toQuali(t), Mil::EmiTypes::Generic);

    }else if( t->kind == Type::Interface )
    {
        out->addType(ev->toQuali(t).second,t->decl->pos, t->decl->isPublic(), Mil::Quali(), Mil::EmiTypes::Interface );
        foreach( Declaration* proc, t->subs )
        {
            out->beginProc(proc->name, proc->pos, true, Mil::ProcData::Normal, ev->toQuali(t).second);
            const QList<Declaration*> params = proc->getParams(true);
            foreach( Declaration* p, params )
                out->addArgument(ev->toQuali(p->getType()),p->name, p->pos);
            if( proc->getType() && proc->getType()->kind != Type::NoType )
                out->setReturnType(ev->toQuali(proc->getType()));
            out->endProc(proc->pos);
        }
    }else
        Q_ASSERT(false);
}

Declaration*Parser2::addHelper(Type* t)
{
    Declaration* decl = mdl->addHelper();
    // we need these syntetic declarations because emitter doesn't support anonymous types
    decl->kind = Declaration::TypeDecl;
    decl->setType(t);
    decl->ownstype = true;
    decl->outer = thisMod;
    decl->pos = t->pos;
    decl->visi = Node::ReadWrite; // exported declarations may refer to helpers
    t->decl = decl;
    t->anonymous = true;
    if( t->kind == Type::Interface )
        foreach( Declaration* proc, t->subs )
            proc->outer = decl;
    emitType(t);
    return decl;
}

bool Parser2::viaVolatile(Expression* e)
{
    while( e )
    {
        switch( e->kind )
        {
        case Expression::Deref:
            if( e->lhs && e->lhs->getType() && e->lhs->getType()->isVolatilePtr() )
                return true;
            e = e->lhs;
            break;
        case Expression::FieldSelect:
        case Expression::Index:
        case Expression::AutoConv:
            e = e->lhs;
            break;
        default:
            return false;
        }
    }
    return false;
}

Type *Parser2::addHelperType(Type::Kind kind, int len, Type *base, const RowCol pos)
{
    Type* res = searchType(kind, len, base);
    if( res == 0 )
    {
        res = new Type();
        res->setType(base);
        res->len = len;
        res->pos = pos;
        res->kind = kind;
        allTypes.append(res);
        addHelper(res);
    }
    return res;
}

Type *Parser2::addHelperType(Type * t)
{
    if( t->kind != Type::Array && t->kind != Type::Pointer )
        return t;
    if( t->deferred )
        return t;
    Type* res = searchType((Type::Kind)t->kind, t->len, t->getType());
    if( res == 0 )
        return t;
    // else
    Q_ASSERT( !t->owned ); // since the base type is already found, this one cannot be th owner
    Q_ASSERT( !t->deferred );
    delete t;
    return res;
}

Type *Parser2::searchType(Type::Kind kind, int len, Type *base)
{
    foreach( Type* t, allTypes )
    {
        if( t->kind == kind && t->len == len && base && t->getType() == base )
            return t;
    }
    return 0;
}

Declaration*Parser2::addTemp(Type* t, const RowCol& pos)
{
    Declaration* decl = mdl->addDecl(mdl->getTempName());
    decl->kind = Declaration::LocalDecl;
    decl->setType(t);
    decl->pos = pos;
    decl->outer = mdl->getTopScope();
    decl->id = out->addLocal(ev->toQuali(t),decl->name, decl->pos);
    return decl;
}

void Parser2::openArrayError(const Token& tok, Type* t)
{
    if( t && t->kind == Type::Array && t->len == 0)
        error(tok,"open array cannot be used here");
}

void Parser2::invalidTypeError(const Token& tok, Type* t)
{
    if( t && t->kind == Type::Any )
        error(tok,"this type cannot be used here");
}

void Parser2::prepareParam(const DeclList& formals, const ExpList& actuals)
{
    if( actuals.size() > formals.size() )
        return; // error reported elsewhere
    Declaration* formal = formals[actuals.size()-1];
    Expression* actual = actuals.last();

    if( !paramCompat(formal,actual) ) {
        // paramCompat(formal,actual); // TEST
        error(actual->pos.d_row, actual->pos.d_col, "actual argument not compatible with formal parameter");
    }
}

bool Parser2::checkArithOp(Expression* e)
{
    if( e->lhs == 0 || e->lhs->getType() == 0 || e->rhs == 0 || e->rhs->getType() == 0 )
        return false; // already reported?
    if( e->lhs->getType()->isNumber() && e->rhs->getType()->isNumber() )
    {
        Evaluator::bindUniInt(e->lhs, e->rhs, ev);
        if( (e->lhs->getType()->isInt() && e->rhs->getType()->isInt()) ||
                (e->lhs->getType()->isUInt() && e->rhs->getType()->isUInt()) )
            switch(e->kind)
            {
            case Expression::Mul:
            case Expression::Div:
            case Expression::Mod:
            case Expression::Add:
            case Expression::Sub:
                Evaluator::convArithOp(e);
                break;
            default:
                return error(e->pos.d_row, e->pos.d_col,"operator not supported for integer operands");
            }
        else if( e->lhs->getType()->isReal() && e->rhs->getType()->isReal() )
            switch(e->kind)
            {
            case Expression::Mul:
            case Expression::Fdiv:
            case Expression::Add:
            case Expression::Sub:
                Evaluator::convArithOp(e);
                break;
            default:
                return error(e->pos.d_row, e->pos.d_col,"operator not supported for real operands");
            }
        else
            return error(e->pos.d_row, e->pos.d_col,QString("operands are not of the same type (%1, %2)")
                  .arg(e->lhs->getType()->getName()).arg(e->rhs->getType()->getName()));
    }else if( e->lhs->getType()->isSet() && e->rhs->getType()->isSet() )
    {
        switch(e->kind)
        {
        case Expression::Mul:
        case Expression::Fdiv:
        case Expression::Add:
        case Expression::Sub:
            e->setType(e->lhs->getType());
            break;
        default:
            return error(e->pos.d_row, e->pos.d_col,"operator not supported for set operands");
        }
    }else if(e->lhs->getType()->isBoolean() && e->rhs->getType()->isBoolean())
    {
        if( e->kind == Expression::And || e->kind == Expression::Or )
            e->setType(e->lhs->getType());
        else
            return error(e->pos.d_row, e->pos.d_col,"operator not supported for boolean operands");
    }else if((e->lhs->getType()->kind == Type::StrLit || e->lhs->getType()->kind == Type::CHAR) &&
             (e->rhs->getType()->kind == Type::StrLit || e->rhs->getType()->kind == Type::CHAR))
    {
        if( e->kind != Expression::Add )
            return error(e->pos.d_row, e->pos.d_col,"only the '+' operator can be applied to string and char literals");
        else if( !e->isConst() )
            return error(e->pos.d_row, e->pos.d_col,"operation is only available for string and char literals");
        else
            e->setType(mdl->getType(Type::StrLit));
    }else
        return error(e->pos.d_row, e->pos.d_col,"operands not compatible with operator");
    return true;
}

bool Parser2::checkUnaryOp(Expression* e)
{
    if( e->kind == Expression::Plus || e->kind == Expression::Minus )
    {
        // If the unary '-' or '\+' is applied to
        // an _universal integer_ type, it is treated as the smallest signed integer type that can represent its value;
        // all other operands of unsigned integer type, the result is the next larger signed integer type, or an error if the operand is of type UIN64;
        // all other operands, the type of the result is the same as the type of the operand.
        if( e->lhs->getType()->kind == Type::UniInt )
        {
            // lhs is a literal
            Type* t = ev->smallestIntType(e->lhs->val);
            e->lhs->setType(t);
            e->setType(t);
        }else if( e->lhs->getType()->isNumber() )
        {
            switch(e->getType()->kind)
            {
            case Type::UINT8:
                e->lhs = Evaluator::createAutoConv(e->lhs, mdl->getType(Type::INT16));
                break;
            case Type::UINT16:
                e->lhs = Evaluator::createAutoConv(e->lhs, mdl->getType(Type::INT32));
                break;
            case Type::UINT32:
                e->lhs = Evaluator::createAutoConv(e->lhs, mdl->getType(Type::INT64));
                break;
            case Type::UINT64:
                return error(e->pos.d_row, e->pos.d_col, "unary operator is not applicable to operands of UINT64 type");
            }
            e->setType(e->lhs->getType());
        }else if ( e->kind == Expression::Minus && e->getType()->isSet() )
        {
            // NOP
        }else
            return error(e->pos.d_row, e->pos.d_col, "unary operator not applicable to this type");

    }else if( e->kind == Expression::Not )
    {
        if( e->getType() == 0 || !e->getType()->isBoolean() )
            return error(e->pos.d_row, e->pos.d_col, "unary '~' or 'NOT' not applicable to this type");
    }
    return true;
}

bool Parser2::checkRelOp(Expression* e)
{
    if( e->lhs == 0 || e->lhs->getType() == 0 || e->rhs == 0 || e->rhs->getType() == 0 )
        return false; // already reported

    if( e->lhs->getType()->isNumber() && e->rhs->getType()->isNumber() )
    {
        Evaluator::bindUniInt(e->lhs, e->rhs, ev);
        if( (e->lhs->getType()->isInt() && e->rhs->getType()->isInt()) ||
                (e->lhs->getType()->isUInt() && e->rhs->getType()->isUInt()) ||
                (e->lhs->getType()->isReal() && e->rhs->getType()->isReal()) )
        {
            Type* mt = Evaluator::maxType(e->lhs->getType(),e->rhs->getType());
            if( mt != e->lhs->getType() )
                e->lhs = Evaluator::createAutoConv(e->lhs,mt);
            if( mt != e->rhs->getType() )
                e->rhs = Evaluator::createAutoConv(e->rhs,mt);
        }else
            return error(e->pos.d_row, e->pos.d_col,QString("operands are not of the same type (%1, %2)")
                  .arg(e->lhs->getType()->getName()).arg(e->rhs->getType()->getName()));
    }else if( (e->lhs->getType()->isText() && e->rhs->getType()->isText()) ||
              (e->lhs->getType()->kind == Type::Pointer && e->rhs->getType()->kind == Type::Pointer) ||
              (e->lhs->getType()->kind == Type::Pointer && e->rhs->getType()->kind == Type::Nil) ||
              (e->lhs->getType()->kind == Type::Nil && e->rhs->getType()->kind == Type::Pointer) ||
              (e->lhs->getType()->kind == Type::Nil && e->rhs->getType()->kind == Type::Nil) ||
              (e->lhs->getType()->kind == Type::ConstEnum  && e->rhs->getType()->kind == Type::ConstEnum) )
    {
        if( e->lhs->getType()->kind == Type::ConstEnum  && e->rhs->getType()->kind == Type::ConstEnum &&
                e->lhs->getType() != e->rhs->getType() )
            return error(e->pos.d_row, e->pos.d_col, "cannot compare the elements of different enumeration types");
        if( e->lhs->getType()->kind == Type::Pointer && e->rhs->getType()->kind == Type::Pointer &&
                !comparablePointers(e->lhs->getType(), e->rhs->getType()) )
            return error(e->pos.d_row, e->pos.d_col,QString("cannot compare incompatible pointer types (^%1, ^%2)")
                  .arg(e->lhs->getType()->getType()->getName()).arg(e->rhs->getType()->getType()->getName()));
    }else if((e->lhs->getType()->kind == Type::Proc && e->rhs->getType()->kind == Type::Proc) ||
             (e->lhs->getType()->kind == Type::Proc && e->rhs->getType()->kind == Type::Nil) ||
             (e->lhs->getType()->kind == Type::Nil && e->rhs->getType()->kind == Type::Proc) )
    {
        if( e->lhs->getType()->kind == Type::Proc && e->rhs->getType()->kind == Type::Proc &&
                !equalTypes(e->lhs->getType(), e->rhs->getType()) )
            return error(e->pos.d_row, e->pos.d_col, "cannot compare values of different procedure types");
        if( (e->lhs->getType()->typebound || e->rhs->getType()->typebound) && e->kind != Expression::Eq && e->kind != Expression::Neq )
            return error(e->pos.d_row, e->pos.d_col, "operation not supported for type-bound procedure types");
        if( e->lhs->getType()->typebound && e->rhs->getType()->kind == Type::Nil)
            e->rhs->val = 2; // double nil
        if( e->rhs->getType()->typebound && e->lhs->getType()->kind == Type::Nil)
            e->lhs->val = 2; // double nil
    }else if((e->lhs->getType()->kind == Type::Interface && e->rhs->getType()->kind == Type::Interface) ||
             (e->lhs->getType()->kind == Type::Interface && e->rhs->getType()->kind == Type::Nil) ||
             (e->lhs->getType()->kind == Type::Nil && e->rhs->getType()->kind == Type::Interface) )
    {
        if( e->kind != Expression::Eq && e->kind != Expression::Neq )
            return error(e->pos.d_row, e->pos.d_col, "operation not supported for interface types");
        if( e->lhs->getType()->kind == Type::Interface && e->rhs->getType()->kind == Type::Interface &&
                !sameType(e->lhs->getType(), e->rhs->getType()) )
            return error(e->pos.d_row, e->pos.d_col, "cannot compare values of different interface types");
        if( e->lhs->getType()->kind == Type::Nil )
            e->lhs->val = 2; // double nil
        if( e->rhs->getType()->kind == Type::Nil )
            e->rhs->val = 2; // double nil
    }else if( ( e->lhs->getType()->isSet() && e->rhs->getType()->isSet() ) ||
              (e->lhs->getType()->isBoolean() && e->rhs->getType()->isBoolean()) )
    {
        if( e->kind != Expression::Eq && e->kind != Expression::Neq )
            return error(e->pos.d_row, e->pos.d_col, "operation not supported for given operands");
    }else if( e->lhs->getType()->isInteger() && e->rhs->getType()->isSet() )
    {
        ev->bindUniInt(e->lhs, false);
        if( e->kind != Expression::In )
            return error(e->pos.d_row, e->pos.d_col, "operation not supported for given operands");
    }else
        return error(e->pos.d_row, e->pos.d_col, "operands not compatible with operator");
    // TODO: IS operator is missing
    return true;
}

void Parser2::beginFinallyEnd(bool finally, const RowCol& pos)
{
    Q_ASSERT(!inFinally);
    inFinally = finally;
    out->toFinallySection(inFinally, pos);
    labels.clear();
    gotos.clear();
    StatementSequence();
    Gotos::const_iterator i;
    for( i = gotos.begin(); i != gotos.end(); ++i )
    {
        Labels::iterator j = labels.find((*i).second.d_val.constData() );
        if( j == labels.end() )
            error((*i).second,"goto label not defined in this block");
        else
        {
            j.value().used = true;
            if( !(*i).first.contains(j.value().depth.last()) )
                error((*i).second,"cannot jump to this label");
        }
    }
    Labels::const_iterator j;
    for( j = labels.begin(); j != labels.end(); ++j )
    {
        if( !j.value().used )
            error(j.value().tok,"goto label declared but not used"); // TODO should this really be an error?
    }
    inFinally = false;
    out->toFinallySection(false, pos);
}

static bool renderLvalue( Expression* proc, int arg )
{
    if( proc->kind != Expression::Builtin )
        return false;

    return Builtins::requiresLvalue(proc->val.toInt(), arg);
}

// designator results in an lvalue if possible, unless needsLvalue is false
Expression* Parser2::designator(bool needsLvalue) {
    // original: qualident();

    Token tok = la;

    Symbol* s = 0;
    Expression* res = maybeQualident(&s);
    if( !res )
        return 0;

    if( s && needsLvalue )
        s->kind = Symbol::Lval;

    if( FIRST_constructor(la.d_type) ) {
        // this is a typed constructor NamedType '{' ... '}'
        if( res->kind != Expression::TypeDecl ) {
            error(tok,"qualident doesn't reference a named type");
            return 0;
        }
        res = constructor(res->getType()); // replace res, ignore the named type
        // a typed constructor can be part of a designator, which makes sense if the constructor is
        // e.g. a pointer or procedure type literal; such a literal can be dereferenced or called or
        // whatever is legal on a designator; an untyped constructor makes no sense in a designator
        // because the type hint would apply to the last element in the selector, not to the constructor
    }

    if( res && res->getType() && res->getType()->isObjectPointer() && res->isVariable() && res->decl && res->getType() != res->decl->getType() )
    {
        // this indicates that the type of the pointer to object variable was overridden in a type case statement
        Expression* tmp = Expression::create(Expression::Cast, tok.toRowCol() );
        tmp->lhs = res;
        checkPointerResolved(res->getType());
        tmp->setType(res->getType());
        res = tmp;
    }

    // TODO: track read-only

    while( FIRST_selector(la.d_type) ) {
        // inlined selector

        if( !res )
            return 0;

        if( res->getType() == 0 )
            break; // error already reported

        if( la.d_type == Tok_Dot ) {
            tok = la;
            expect(Tok_Dot, false, "selector");
            expect(Tok_ident, false, "selector");
            if( res->getType()->kind == Type::Pointer )
            {
                res->setByVal();
                Expression* tmp = Expression::create(Expression::Deref, tok.toRowCol() );
                tmp->lhs = res;
                checkPointerResolved(res->getType());
                tmp->setType(res->getType()->getType());
                res = tmp;
            }
            if( res->getType()->kind == Type::Record || res->getType()->kind == Type::Object || res->getType()->kind == Type::Interface )
            {
                QList<Declaration*> path;
                Declaration* field = res->getType()->findMember(cur.d_val,res->getType()->kind == Type::Object);
                if( field == 0 ) {
                    // field not found, so try each inlined record field/variant depth first
                    path = res->getType()->findInlined(cur.d_val,res->getType()->kind == Type::Object);
                    if( path.isEmpty() )
                    {
                        error(cur,QString("the record doesn't have a field named '%1'").
                              arg(cur.d_val.constData()) );
                        return 0;
                    } // else
                }else
                    path << field;
                for(int i = 0; i < path.size(); i++ )
                {
                    res = createSelector(path[i], res, needsLvalue, tok.toRowCol(), i == path.size()-1);
                }
            }else
            {
                error(cur,QString("cannot select a field in given type") );
                return 0;
            }
        } else if( la.d_type == Tok_Lbrack ) {
            expect(Tok_Lbrack, false, "selector");
            if( res->getType()->kind == Type::Pointer )
            {
                res->setByVal();
                Expression* tmp = Expression::create(Expression::Deref, tok.toRowCol() );
                tmp->lhs = res;
                tmp->setType(res->getType()->getType());
                res = tmp;
            }
            if( res->getType()->kind != Type::Array )
            {
                error(cur,QString("cannot index an element in given type") );
                return 0;
            }
            Expression* tmp = Expression::create(Expression::Index, cur.toRowCol() );
            tmp->lhs = res;
            tmp->setType(res->getType()->getType());
            res = tmp;
            tok = la;
            res->rhs = expression(0);
            ev->bindUniInt(res->rhs, false);
            expect(Tok_Rbrack, false, "selector");
            if( res->rhs && res->rhs->getType() && !res->rhs->getType()->isInteger())
            {
                error(cur,QString("expecting an index of integer type") );
                return 0;
            }else if( res->rhs && res->rhs->getType() && res->rhs->getType()->kind != Type::UINT32 )
                res->rhs = ev->createAutoConv(res->rhs, mdl->getType(Type::UINT32) );
        } else if( la.d_type == Tok_Hat ) {
            tok = la;
            expect(Tok_Hat, false, "selector");
            if( res->kind == Expression::MethSelect )
            {
                if( ev->langLevel < 4 )
                {
                    error(cur,"super calls not available on current language level");
                    return 0;
                }
                Expression* tmp = Expression::create(Expression::Super, tok.toRowCol() );
                tmp->lhs = res;
                tmp->setType(res->getType());
                res = tmp;
            }else if( res->getType()->kind == Type::Pointer )
            {
                res->setByVal(); // res is used by value, setByValue is here called on the lhs of Deref, not Deref itself!
                Expression* tmp = Expression::create(Expression::Deref, tok.toRowCol() );
                tmp->lhs = res;
                checkPointerResolved(res->getType());
                tmp->setType(res->getType()->getType());
                res = tmp;
            }else
            {
                if( ev->langLevel >= 4 )
                    error(tok,"operator only applicable to pointer types or method super calls");
                else
                    error(tok,"only a pointer type can be dereferenced");
                return 0;
            }
        } else if( la.d_type == Tok_Lpar ) {
            expect(Tok_Lpar, false, "selector");
            const Token lpar = cur;
            Expression* proc = res;

            proc->setByVal(); // we need the value of the procedure type variable, if any

            const DeclList formals = proc->getFormals();
            ExpList args;
            bool isTypeCast = false;
            if( FIRST_expression(la.d_type) ) {
                // inlined ExpList
                tok = la;
                Type* pt = formals.isEmpty() ? 0 : formals.first()->getType();
                Expression* arg = expression(pt, renderLvalue(proc,args.size()));
                if( arg == 0 )
                    return 0;
                args.append(arg);
                isTypeCast = (arg->kind == Expression::TypeDecl || (arg->kind == Expression::Addr &&
                              arg->lhs && arg->lhs->kind == arg->kind == Expression::TypeDecl)) && proc->kind != Expression::Builtin;
                if( !isTypeCast && proc->kind != Expression::Builtin )
                    prepareParam(formals,args);
                while( la.d_type == Tok_Comma || FIRST_expression(la.d_type) ) {
                    if( la.d_type == Tok_Comma )
                        expect(Tok_Comma, false, "ExpList");
                    tok = la;
                    Type* pt = args.size() < formals.size() ? formals[args.size()]->getType() : 0;

                    Expression* arg = expression(pt, renderLvalue(proc,args.size()));
                    if( arg == 0 )
                        return 0;
                    args.append(arg);
                    if( !isTypeCast && proc->kind != Expression::Builtin )
                        prepareParam(formals,args);
                }
                if( !isTypeCast && proc->kind != Expression::Builtin && args.size() < formals.size() )
                    error(tok,"not enough actual arguments");
            }
            expect(Tok_Rpar, false, "selector");

            Type* retType;
            if( isTypeCast )
                retType = args.first()->getType();
            else if( proc->kind == Expression::ProcDecl || proc->kind == Expression::MethSelect ||
                     proc->kind == Expression::Super || proc->kind == Expression::IntfSelect )
                retType = proc->getType();
            else if( proc->kind == Expression::Builtin )
            {
                Builtins bi(ev);
                const quint8 id = proc->val.toInt();
                if( id == Builtin::PCALL || id == Builtin::RAISE )
                {
                    if(ev->langLevel < 3)
                        error(lpar, QString("operation not supported on language level %1").arg(ev->langLevel));
                    else if( !haveExceptions )
                        error(lpar, QString("operation requires the 'exceptions' module attribute to be set"));
                }

                const QString err = bi.checkArgs(id, args, &retType, mdl);
                if( !err.isEmpty() )
                    error(lpar,err);
                if( id == Builtin::PCALL && args.size() >= 2 )
                {
                    const DeclList formals = args[1]->getFormals();
                    if( args.size() - 2 == formals.size() )
                    {
                        for( int i = 0; i < formals.size(); ++i )
                            if( !paramCompat(formals[i], args[i + 2]) )
                                error(args[i + 2]->pos, "actual argument not compatible with formal parameter");
                    }else if( args.size() > 2 )
                        error(args[1]->pos, "number of actual and formal arguments don't fit");
                }
            }else if( proc->getType() )
                retType = proc->getType()->getType();


            if( proc->kind == Expression::Builtin && proc->val.toInt() == Builtin::ASSERT )
            {
                Expression* e = Expression::create(Expression::Literal,lpar.toRowCol());
                e->setType(mdl->getType(Type::UINT32));
                e->val = lpar.d_lineNr;
                args << e;
                e = Expression::create(Expression::Literal,lpar.toRowCol());
                e->setType(mdl->getType(Type::StrLit));
                e->val = lpar.d_sourcePath.toUtf8();
                args << e;
            }

            bool hasError = false;
            if( isTypeCast )
            {
                if( args.size() != 1 )
                {
                    error(lpar,"type guard requires a single argument");
                    hasError = true;
                }else if( proc->getType()->kind != Type::Pointer || proc->getType()->getType()->kind != Type::Object ||
                          retType->kind != Type::Pointer || retType->getType()->kind != Type::Object )
                {
                    error(lpar,"type guard only applicable to pointer to object types");
                    hasError = true;
                }
#if 0
                // TODO check that retType must be an extension of the static type of proc.
                if( !hasError &&
                        ((retType->isObjectOrObjectPointer() && !proc->getType()->isObjectOrObjectPointer() ) ||
                         (!retType->isObjectOrObjectPointer() && proc->getType()->isObjectOrObjectPointer() ) ) )
                {
                    error(lpar,"type guard cannot cast object to other types or vice versa");
                    hasError = true;
                }
#endif

                Expression* tmp = Expression::create(Expression::Cast, lpar.toRowCol() );
                tmp->lhs = proc;
                tmp->setType(retType);
                res = tmp;

#if 0
                else if( !ev->cast() )
                {
                    error(tok, ev->getErr() );
                    hasError = true;
                }
#endif
            }else
            {
                Expression* tmp = Expression::create(Expression::Call, lpar.toRowCol() );
                tmp->lhs = proc;
                tmp->val = QVariant::fromValue(args);
                tmp->setType(retType);
                res = tmp;
            }
        } else
            invalid("selector");

        if( res->getType() && res->getType()->isObjectPointer() && res->isVariable() && res->decl && res->getType() != res->decl->getType() )
        {
            // this indicates that the type of the pointer to object variable was overridden in a type case statement
            // we check this in each round so that also field selects can apply
            Expression* tmp = Expression::create(Expression::Cast, tok.toRowCol() );
            tmp->lhs = res;
            checkPointerResolved(res->getType());
            tmp->setType(res->getType());
            res = tmp;
        }
    }

    if( !needsLvalue && res )
    {
        Expression* candidate = res;
        if( res->kind == Expression::Cast && res->getType()->isObjectPointer() )
            candidate = res->lhs; // the cast itself is not an lvalue (otherwise setByVal would not propagate to the right target)
        if( candidate->isLvalue() )
            res->setByVal();
    }
    return res;
}

Expression* Parser2::maybeQualident(Symbol** s)
{
    Q_ASSERT(s);
    expect(Tok_ident, false, "designator");
    Token tok = cur;

    if( ev->langLevel >= 1 && cur.d_val.constData() == self.constData() &&
            mdl->getTopScope()->kind == Declaration::Procedure &&
            mdl->getTopScope()->typebound && mdl->getTopScope()->autoself )
        cur.d_val = self;

    Declaration* d = findDecl(cur);
    if( d )
    {
        d->used = true;
        quint8 visi = Declaration::NA; // symbol is local, no read/write restriction
        if( la.d_type == Tok_Dot && d->kind == Declaration::Import )
        {
            // this is the one and only qualident case
            markRef(d, tok.toRowCol());
            expect(Tok_Dot, false, "selector");
            expect(Tok_ident, false, "selector");
            tok = cur;
            Declaration* d2 = mdl->findDecl(d,cur.d_val);
            if( d2 == 0 )
                error(cur,QString("declaration '%1' not found in imported module '%2'").
                      arg(cur.d_val.constData()).arg(d->name.constData()) );
            else
            {
                if( d2->visi == Node::Private )
                    error(cur,QString("cannot access private declaration '%1' from module '%2'").
                          arg(cur.d_val.constData()).arg(d->name.constData()) );
                d = d2;
                visi = d->visi;
                d->used = true;
            }
        }
        *s = markRef(d, tok.toRowCol());
        Expression* res = toExpr(d, tok.toRowCol());
        if( res )
            res->visi = visi;
        return res;
    }else
        return 0;
}

Declaration* Parser2::resolveQualident(Parser2::Quali* qq, bool allowUnresovedLocal)
{
    const Token tok = la;
    Quali q = qualident();
    if( qq )
        *qq = q;
    if( !q.first.d_val.isEmpty() )
    {
        // a full quali: import.decl
        Declaration* import = mdl->findDecl(q.first.d_val);
        if( import == 0 )
        {
            error(tok, QString("cannot find import declaration: %1").arg(q.first.d_val.constData()) );
            return 0;
        }else if( import->kind != Declaration::Import )
        {
            error(tok, QString("identifier doesn't refer to an import declaration: %1").arg(q.first.d_val.constData()) );
            return 0;
        }
        markRef(import, q.first.toRowCol());
        import->used = true;
        Declaration* decl = mdl->findDecl(import, q.second.d_val);
        if( decl == 0 )
        {
            error(tok, QString("cannot find declaration '%1' in module '%2'").
                  arg(q.second.d_val.constData()).arg(q.first.d_val.constData()) );
            return 0;
        }
        if( decl->visi == Node::Private )
        {
            error(cur,QString("cannot access private declaration '%1' from module '%2'").
                  arg(q.second.d_val.constData()).arg(q.first.d_val.constData()) );
            return 0;
        }
        markRef(decl, q.second.toRowCol());
        return decl;
    }else
    {
        // a local decl
        Declaration* d = mdl->findDecl(q.second.d_val);
        if( d == 0 && !allowUnresovedLocal )
        {
            error(tok, QString("cannot find declaration '%1'").arg(q.second.d_val.constData()) );
            return 0;
        }
        markRef(d, q.second.toRowCol());
        return d;
    }
}

DeclList Parser2::toList(Declaration* d)
{
    DeclList res;
    while( d )
    {
        res << d;
        Declaration* old = d;
        d = d->next;
        old->next = 0; // the next based list is converted to DeclList, avoid two redundant lists
    }
    return res;
}

Declaration*Parser2::addDecl(const Token& id, quint8 visi, Declaration::Kind mode, bool* doublette, bool mark)
{
    bool collision;
    Declaration* d = mdl->addDecl(id.d_val, &collision);
    if( doublette )
        *doublette = collision;
    if(!collision)
    {
        d->kind = mode;
        d->visi = visi;
        d->pos = id.toRowCol();
        if( mark )
            markDecl(d);
    }else
        error(id, QString("name is not unique: %1").arg(id.d_val.constData()));
    return d;
}

Declaration*Parser2::addDecl(const Parser2::IdentDef& id, Declaration::Kind mode, bool* doublette, bool mark)
{
    return addDecl(id.name, id.visi, mode, doublette, mark);
}

void Parser2::resolveDeferreds(bool reportError)
{
    if( deferred.back().isEmpty() )
        return;
    for(int i = 0; i < deferred.back().size(); i++ )
        resolveDeferred(i, reportError);
}

void Parser2::resolveDeferred(int i, bool reportError)
{
    if( deferred.back()[i].first == 0 )
        return; // already handled
    Declaration* d = findDecl(deferred.back()[i].second);
    if( d == 0 )
        deferred.back()[i].first = 0; // already reported
    else if( d->getType() == 0 || d->kind != Declaration::TypeDecl )
    {
        if( reportError && !deferred.back()[i].first->invalid )
        {
            error(deferred.back()[i].second, QString("cannot resolve type: %1").arg(deferred.back()[i].second.d_val.constData()) );
            deferred.back()[i].first = 0;
        }
    }else
    {
        markRef(d, deferred.back()[i].second.toRowCol());
        deferred.back()[i].first->setType(d->getType());
        deferred.back()[i].first->deferred = false;
        deferred.back()[i].first = 0;
    }
}

void Parser2::checkForwards()
{
    for(int i = 0; i < forwards.size(); i++ )
    {
        Declaration* forward = forwards[i];
        Declaration* orig = forward->deforward();

        if( !forward->used )
        {
            qWarning() << "unused forward declaration:" << thisMod->name << forward->name << forward->pos.d_row << forward->pos.d_col;
            ; // error(forward->pos, "unused forward declaration" ); // TODO: warning instead of error, or ignore
        }
        else if( orig == 0 || orig == forward )
            error(forward->pos, "forward is referenced, but there is no implementation" );
    }
}

Expression* Parser2::expression(Type* hint, bool lvalue) {
    Expression* res = SimpleExpression(hint, lvalue);
    if( res == 0 )
        return 0;
	if( FIRST_relation(la.d_type) ) {
        const Token tok = la;
        Expression* tmp = Expression::createFromToken(relation(), tok.toRowCol());
        tmp->lhs = res;
        tmp->setType(mdl->getType(Type::BOOL));
        res = tmp;
        res->rhs = SimpleExpression(0);
        if( res->rhs == 0 )
            return 0;
        if( !checkRelOp(res) )
            return 0;
    }
    return res;
}

quint8 Parser2::relation() {
	if( la.d_type == Tok_Eq ) {
		expect(Tok_Eq, false, "relation");
	} else if( la.d_type == Tok_Hash ) {
		expect(Tok_Hash, false, "relation");
    } else if( la.d_type == Tok_LtGt ) {
        expect(Tok_LtGt, false, "relation");
    } else if( la.d_type == Tok_Lt ) {
		expect(Tok_Lt, false, "relation");
	} else if( la.d_type == Tok_Leq ) {
		expect(Tok_Leq, false, "relation");
	} else if( la.d_type == Tok_Gt ) {
		expect(Tok_Gt, false, "relation");
	} else if( la.d_type == Tok_Geq ) {
		expect(Tok_Geq, false, "relation");
	} else if( la.d_type == Tok_IN ) {
		expect(Tok_IN, true, "relation");
    } else if( la.d_type == Tok_IS ) {
        expect(Tok_IS, true, "relation");
        if( ev->langLevel < 4 )
            error(cur,"operator not available on current language level");
    } else
		invalid("relation");
    return cur.d_type;
}

Expression* Parser2::SimpleExpression(Type* hint, bool lvalue) {
    quint8 op = 0;
    Token tok = la;
    if( la.d_type == Tok_Plus || la.d_type == Tok_Minus ) {
		if( la.d_type == Tok_Plus ) {
			expect(Tok_Plus, false, "SimpleExpression");
            op = Tok_Plus;
		} else if( la.d_type == Tok_Minus ) {
			expect(Tok_Minus, false, "SimpleExpression");
            op = Tok_Minus;
		} else
			invalid("SimpleExpression");
	}
    Expression* res = term(hint, lvalue);
    if( res == 0 )
        return 0;
    if( op != 0 ) {
        Expression* tmp = Expression::create(op == Tok_Plus ? Expression::Plus : Expression::Minus, tok.toRowCol());
        tmp->lhs = res;
        tmp->setType(res->getType());
        res = tmp;
        if( !checkUnaryOp(res) )
            return 0;
    }
	while( FIRST_AddOperator(la.d_type) ) {
        Token tok = la;
        Expression* tmp = Expression::createFromToken(AddOperator(), tok.toRowCol());
        tmp->lhs = res;
        res = tmp;
        res->rhs = term(0);
        if( res->rhs == 0 )
            return 0;
        if(!checkArithOp(res))
            return 0;
    }
    return res;
}

quint8 Parser2::AddOperator() {
	if( la.d_type == Tok_Plus ) {
		expect(Tok_Plus, false, "AddOperator");
	} else if( la.d_type == Tok_Minus ) {
		expect(Tok_Minus, false, "AddOperator");
	} else if( la.d_type == Tok_OR ) {
		expect(Tok_OR, true, "AddOperator");
	} else
		invalid("AddOperator");
    return cur.d_type;
}

Expression* Parser2::term(Type* hint, bool lvalue) {
    Expression* res = factor(hint, lvalue);
    if( res == 0 )
        return 0;
	while( FIRST_MulOperator(la.d_type) ) {
        Token tok = la;
        Expression* tmp = Expression::createFromToken(MulOperator(),tok.toRowCol());
        tmp->lhs = res;
        res = tmp;
        res->rhs = factor(0);
        if( res->rhs == 0 )
            return 0;
        if(!checkArithOp(res))
            return 0;
	}
    return res;
}

quint8 Parser2::MulOperator() {
	if( la.d_type == Tok_Star ) {
		expect(Tok_Star, false, "MulOperator");
	} else if( la.d_type == Tok_Slash ) {
		expect(Tok_Slash, false, "MulOperator");
	} else if( la.d_type == Tok_DIV ) {
		expect(Tok_DIV, true, "MulOperator");
	} else if( la.d_type == Tok_MOD ) {
		expect(Tok_MOD, true, "MulOperator");
	} else if( la.d_type == Tok_Amp ) {
		expect(Tok_Amp, false, "MulOperator");
    } else if( la.d_type == Tok_AND ) {
        expect(Tok_AND, false, "MulOperator");
    } else
		invalid("MulOperator");
    return cur.d_type;
}

Expression* Parser2::literal(Type* hint) {
    Expression* res;
	if( FIRST_number(la.d_type) ) {
        res = number();
	} else if( la.d_type == Tok_string ) {
		expect(Tok_string, false, "literal");
        res = Expression::create(Expression::Literal,cur.toRowCol());
        res->setType(mdl->getType(Type::StrLit));
        res->val = ev->dequote(cur.d_val);
        // string literal: byte array latin-1
    }else if( la.d_type == Tok_hexstring ) {
        expect(Tok_hexstring, false, "literal");
        // alternative syntax for A{ x x x } with A = array of byte
        res = Expression::create(Expression::Literal,cur.toRowCol());
        const QByteArray bytes = QByteArray::fromHex(cur.d_val); // already comes without quotes
#if 0
        Type* arr = addHelperType(Type::Array, bytes.size(), mdl->getType(Type::UINT8), res->pos);
        res->setType(arr);
        res->val = bytes;
        // byte array literal: byte array with type array of uint8
#else
        res->setType(mdl->getType(Type::ByteArrayLit));
        res->val = bytes;
#endif
    } else if( la.d_type == Tok_hexchar ) {
		expect(Tok_hexchar, false, "literal");
        res = Expression::create(Expression::Literal,cur.toRowCol());
        res->setType(mdl->getType(Type::CHAR));
        QByteArray tmp = cur.d_val;
        tmp.chop(1); // remove X postfix
        res->val = QVariant::fromValue((char)(quint8)tmp.toUInt(0,16));
    } else if( la.d_type == Tok_NIL ) {
		expect(Tok_NIL, true, "literal");
        res = Expression::create(Expression::Literal,cur.toRowCol());
        res->setType(mdl->getType(Type::Nil));
        if( hint && hint->isCompoundPointer() )
            res->val = 2;
        else
            res->val = QVariant();
    } else if( la.d_type == Tok_TRUE ) {
		expect(Tok_TRUE, true, "literal");
        res = Expression::create(Expression::Literal,cur.toRowCol());
        res->setType(mdl->getType(Type::BOOL));
        res->val = true;
    } else if( la.d_type == Tok_FALSE ) {
		expect(Tok_FALSE, true, "literal");
        res = Expression::create(Expression::Literal,cur.toRowCol());
        res->setType(mdl->getType(Type::BOOL));
        res->val = false;
	} else
		invalid("literal");
    return res;
}

Expression* Parser2::constructor(Type* hint) {
    const Token t = la;
    Expression* res = Expression::create(Expression::Constructor, t.toRowCol());
    if( hint )
        res->setType(hint);
    else
        res->setType(mdl->getType(Type::SET));

    if( res->getType() == 0 )
    {
        error(t,"constructor type cannot be inferred");
        return 0;
    }else if( res->getType()->kind != Type::Record && res->getType()->kind != Type::Object &&
              res->getType()->kind != Type::Array &&
              res->getType()->kind != Type::SET && !res->getType()->isPointerProcType() )
    {
        error(t,"constructors only supported for record, object, array, set, pointer and procedure types");
        return 0;
    }

    expect(Tok_Lbrace, false, "constructor");
    int index = 0;
    if( FIRST_component(la.d_type) ) {
        Expression* e = component(res->getType(), index);
        if( e == 0 )
            return 0;
        res->appendRhs(e);
        while( la.d_type == Tok_Comma || FIRST_component(la.d_type) ) {
            if( la.d_type == Tok_Comma ) {
                expect(Tok_Comma, false, "constructor");
            }
            if( (res->getType()->isCharArray() && e->getType()->kind == Type::StrLit) ||
                    (res->getType()->isByteArray() && e->getType() && e->getType()->kind == Type::ByteArrayLit) )
            {
                error(e->pos,"a string or hex string constructor can only have one element");
                break;
            }
            Expression* e = component(res->getType(), index);
            if( e == 0 )
                return 0;
            res->appendRhs(e);
        }
    }
    expect(Tok_Rbrace, false, "constructor");

    if( res->getType()->kind == Type::Record || res->getType()->kind == Type::Object)
    {
        QSet<Declaration*> test;
        Expression* c = res->rhs;
        while(c)
        {
            Q_ASSERT( c->kind == Expression::NameValue || c->kind == Expression::Value);
            Q_ASSERT( c->decl );
            Declaration* name = c->decl;
            if( test.contains(name) )
                error(c->pos, "value for this field was already defined");
            test.insert(name);
            c = c->next;
        }
        // TODO: If the record type has a variant part, only named component can be used, and
        // only one option of the variant part can be initialized in the constructor.
    }else if( res->getType()->kind == Type::Array && res->getType()->len == 0 )
    {
        qint64 maxIndex = 0;
        if( res->getType()->isCharArray() && res->rhs && res->rhs->getType() && res->rhs->getType()->kind == Type::StrLit )
        {
            maxIndex = strlen(res->rhs->val.toByteArray().constData());
        }else if( res->getType()->isByteArray() && res->rhs && res->rhs->getType() && res->rhs->getType()->kind == Type::ByteArrayLit )
        {
            maxIndex = res->rhs->val.toByteArray().size();
            maxIndex--; // because below it add + 1
        }else
        {
            QSet<qint64> test;
            Expression* c = res->rhs;
            while(c)
            {
                Q_ASSERT( c->kind == Expression::IndexValue || c->kind == Expression::Value);
#if 0
                // this makes no sense; only lhs of IndexValue is const, but already evaluated and stored in c->val when we arrive here
                if( !c->isConst() )
                {
                    error(res->pos, "open array constructor only supported for contant expression components");
                    return 0;
                }
#endif
                const qint64 index = c->val.toLongLong();
                if( test.contains(index) )
                    error(c->pos, "value at array index was already defined");
                test.insert(index);
                if( index > maxIndex )
                    maxIndex = index;
                c = c->next;
            }
            if( test.isEmpty() )
            {
                error(res->pos, "cannot determine length of array");
                return 0;
            }
        }
        Type* a = addHelperType(Type::Array, maxIndex + 1, res->getType()->getType(), res->pos);
        res->setType(a);
    }else if( res->getType()->isPointerProcType() )
    {
        if( res->rhs == 0 || res->rhs->next != 0 )
            error(res->pos, "pointer and procedure type constructors require exactly one component");
    }
    return res;
}

Expression* Parser2::component(Type* constrType, int& index) {
    Expression* res;
    if( ( peek(1).d_type == Tok_ident && peek(2).d_type == Tok_Colon )  ) {
        // a named component
        expect(Tok_ident, false, "component");
        // TODO: limited access for Object inherited fields
        if( constrType->kind != Type::Record  && constrType->kind != Type::Object)
        {
            error(cur, "named components only supported in record constructors");
            return 0;
        }
        Declaration* field = constrType->findSub(cur.d_val);
        if( field == 0 )
        {
            error(cur, "field not known in record");
            return 0;
        }
        expect(Tok_Colon, false, "component");
        const Token colon = cur;
        Expression* rhs = expression(0);
        if( rhs == 0 )
            return 0;
        res = Expression::create(Expression::NameValue, colon.toRowCol());
        res->val = QVariant::fromValue(field);
        res->rhs = rhs;
        if( !assigCompat(field->getType(), rhs, rhs->pos ) )
            error(rhs->pos, "incompatible value");
        index = constrType->subs.indexOf(field);
    } else if( la.d_type == Tok_Lbrack ) {
        // an indexed component
        expect(Tok_Lbrack, false, "component");
        if( constrType->kind != Type::Array )
        {
            error(cur, "indexed components only supported in array constructors");
            return 0;
        }
        Expression* lhs = ConstExpression(0);
        if( lhs == 0 )
            return 0;
        if( !lhs->getType()->isInteger() || lhs->val.toLongLong() < 0 )
            error(lhs->pos, "expecting positive integer type index");
        expect(Tok_Rbrack, false, "component");
        expect(Tok_Colon, false, "component");
        const Token colon = cur;
        Expression* rhs = expression(0);
        if( rhs == 0 )
            return 0;
        res = Expression::create(Expression::IndexValue, colon.toRowCol());
        if( !ev->evaluate(lhs) )
            errorEv();
        res->val = ev->pop().val;
        index = res->val.toLongLong();
        res->rhs = rhs;
        if( !assigCompat(constrType->getType(), rhs, rhs->pos ) )
            error(rhs->pos, "incompatible value");
    } else if( FIRST_expression(la.d_type) ) {
        // an anonymous component
        if( constrType->isPointerProcType() )
        {
            res = ConstExpression(0);
            if( res )
                ev->bindUniInt(res, false);
        }else
            res = expression(0);
        if( res == 0 )
            return 0;
        if( la.d_type == Tok_2Dot ) {
            expect(Tok_2Dot, false, "component");
            const Token t = cur;
            if( constrType->kind != Type::SET )
            {
                error(cur, "range components only supported in set constructors");
                return 0;
            }
            Expression* rhs = expression(0);
            if( rhs == 0 )
                return 0;
            if( !res->getType()->isInteger() || !rhs->getType()->isInteger() )
            {
                error(cur, "range expects integer boundaries");
                return 0;
            }
            Expression* range = Expression::create(Expression::Range, t.toRowCol());
            range->lhs = res;
            range->rhs = rhs;
            res = range;
        }else if( constrType->kind == Type::Record || constrType->kind == Type::Object)
        {
            // TODO: limited access for Object inherited fields
            if( index < 0 || index >= constrType->subs.size() )
            {
                error(res->pos, "component cannot be associated with record field");
                return 0;
            }
            Expression* res2 = Expression::create(Expression::Value, res->pos);
            res2->decl = constrType->subs[index];
            res2->val = QVariant::fromValue(res2->decl);
            res2->rhs = res;
            if( !assigCompat(constrType->subs[index]->getType(), res, res->pos ) )
                error(res->pos, "incompatible value");
            res = res2;
        }else if( constrType->kind == Type::Array)
        {
            if( constrType->getType()->kind == Type::CHAR && res->getType()->kind == Type::StrLit )
            {
                // exception: initialize a char array with a single literal or constref component
                if( res->kind == Expression::ConstDecl )
                {
                    res->kind = Expression::Literal;
                    Q_ASSERT(res->decl);
                    res->val = res->decl->data;
                }
                if( constrType->len && constrType->len < res->val.toByteArray().size() )
                    error(res->pos, "literal is too large for the given array type");
                return res;
            }else if( constrType->getType()->kind == Type::UINT8 && res->getType()->kind == Type::ByteArrayLit )
            {
                // exception: initialize a char array with a single literal or constref component
                if( res->kind == Expression::ConstDecl )
                {
                    res->kind = Expression::Literal;
                    Q_ASSERT(res->decl);
                    res->val = res->decl->data;
                }
                if( constrType->len && constrType->len < res->val.toByteArray().size() )
                    error(res->pos, "literal is too large for the given array type");
                return res;
            }
            if( constrType->len && index >= constrType->len || index < 0 )
                error(res->pos, "component is out of range of the array");
            Expression* res2 = Expression::create(Expression::Value, res->pos);
            res2->val = index;
            res2->rhs = res;
            if( !assigCompat(constrType->getType(), res, res->pos ) )
                error(res->pos, "incompatible value");
            res = res2;
        }else if( constrType->isPointerProcType())
        {
            // TODO: should we restrict pointer literals to level 0 to 2?
            if( !res->getType()->isUInt() )
                error(res->pos, "expecting unsigned integer to initialize pointer or procedure type");
        }
        index++;
    } else
        invalid("component");
    return res;
}

Expression* Parser2::factor(Type* hint, bool lvalue) {
    Expression* res = 0;
    if( FIRST_literal(la.d_type) ) {
        res = literal(hint);
    } else if( FIRST_constructor(la.d_type) ) {
        res = constructor(hint);
	} else if( FIRST_variableOrFunctionCall(la.d_type) ) {
        res = variableOrFunctionCall(lvalue);
	} else if( la.d_type == Tok_Lpar ) {
		expect(Tok_Lpar, false, "factor");
        res = expression(0);
		expect(Tok_Rpar, false, "factor");
    } else if( la.d_type == Tok_Tilde || la.d_type == Tok_NOT ) {
        if( la.d_type == Tok_NOT )
            expect(Tok_NOT, false, "factor");
        else
            expect(Tok_Tilde, false, "factor");
        Expression* tmp = factor(0);
        if( tmp == 0 )
            return 0;

        res = Expression::create(Expression::Not, cur.toRowCol());
        res->lhs = tmp;
        res->setType(res->lhs->getType());

        if( !checkUnaryOp(res) )
            return 0;

    } else if( la.d_type == Tok_At ) {
        const Token tok = la;
        expect(Tok_At, false, "factor");
        Expression* tmp = 0;
        if( FIRST_constructor(la.d_type) )
            tmp = constructor(hint ? hint->getType() : 0); // @{...}
        else
            tmp = designator(true); // this can also be a typed constructor
        if( tmp == 0 )
            return 0; // reported elsewhere

        Declaration* proc = ev->getCurProc();
        if( proc && proc->invar )
            error(tok, "@ cannot be used in INVAR procedures");

        if( tmp->kind == Expression::Constructor )
            tmp->anonymous = true; // this also represents an anonymous local variable
            // TODO: who allocates and initializes the local? Here we would just deref a desig to it

        // TODO: The address operator @ cannot be applied to a record field declared with a BITS specification.
        if( !tmp->hasAddress() && tmp->kind != Expression::Constructor && tmp->kind != Expression::TypeDecl ) {
            // Expression::TypeDecl: to support cast(@TypeName)
            error(tok,"cannot use address operator on this object");
            return 0;
        }

        res = Expression::create(Expression::Addr, cur.toRowCol());
        res->lhs = tmp;
        // addr of something accessed through a pointer to VAR is again a pointer to VAR
        Type* ptr = addHelperType(Type::Pointer, viaVolatile(tmp) ? 1 : 0, res->lhs->getType(), res->pos);
        res->setType(ptr);
    } else
        invalid("factor");
    return res;
}

Expression* Parser2::variableOrFunctionCall(bool lvalue) {
    return designator(lvalue);
}

Expression* Parser2::element() {
    Expression* res = expression(0);
	if( la.d_type == Tok_2Dot ) {
		expect(Tok_2Dot, false, "element");
        Expression* tmp = Expression::create(Expression::Range, cur.toRowCol());
        tmp->lhs = res;
        res = tmp;
        res->rhs = expression(0);
	}
    return res;
}

void Parser2::statement() {
    if( ( peek(1).d_type == Tok_ident && peek(2).d_type == Tok_Colon )  ) {
        gotoLabel();
    }else if( FIRST_assignmentOrProcedureCall(la.d_type) ) {
        assignmentOrProcedureCall();
	} else if( FIRST_IfStatement(la.d_type) ) {
		IfStatement();
	} else if( FIRST_CaseStatement(la.d_type) ) {
		CaseStatement();
	} else if( FIRST_LoopStatement(la.d_type) ) {
		LoopStatement();
	} else if( FIRST_ExitStatement(la.d_type) ) {
		ExitStatement();
	} else if( FIRST_GotoStatement(la.d_type) ) {
		GotoStatement();
	} else if( FIRST_ReturnStatement(la.d_type) ) {
		ReturnStatement();
	} else if( FIRST_WhileStatement(la.d_type) ) {
		WhileStatement();
	} else if( FIRST_RepeatStatement(la.d_type) ) {
		RepeatStatement();
	} else if( FIRST_ForStatement(la.d_type) ) {
		ForStatement();
	} else
		invalid("statement");
}

void Parser2::assignmentOrProcedureCall() {
    Token t = la;
    Expression* lhs = designator(true);
    if( lhs == 0 )
        return;
    if( la.d_type == Tok_ColonEq ) {
        const Token tok = la;
        expect(Tok_ColonEq, false, "assignmentOrProcedureCall");
        Type* lhsT = lhs->getType();
        Expression* rhs = expression(lhsT);
        if( rhs && !assigCompat( lhsT, rhs, tok.toRowCol() ) )
        {
            assigCompat( lhsT, rhs, tok.toRowCol() ); // TEST
            Type* rhsT = rhs->getType();
            error(tok, QString("right side is not assignment compatible with left side (%1, %2)")
                  .arg(lhsT ? lhsT->getName() : "?").arg(rhsT ? rhsT->getName() : "?"));
        }
        if( !lhs->isAssignable() )
            error(t, "cannot assign to lhs" );
        else
        {
            // now both lhs and rhs expression ASTs are ready; do analysis to recognize
            // array element and field assignments
            if( rhs && !ev->assign(lhs,rhs, tok.toRowCol()) )
                errorEv();
        }
        Expression::deleteAllExpressions();
    }else
    {
        if( lhs->kind == Expression::ProcDecl || lhs->kind == Expression::MethSelect || lhs->kind == Expression::Super ||
                lhs->kind == Expression::IntfSelect || (lhs->kind != Expression::Call && lhs->getType() && lhs->getType()->kind == Type::Proc) )
        {
            // something to call
            Expression* decl = lhs;
            if( lhs->kind == Expression::Super )
                decl = lhs->lhs;

            decl->setByVal(); // designator was called with true, but here we only need a value, not an address

            // add the missing call expression "()"
            const DeclList formals = decl->getFormals();
            if( !formals.isEmpty() )
                error(t,"expecting actual parameters to call this procedure");
            Expression* tmp = Expression::create(Expression::Call, lhs->pos);
            tmp->lhs = lhs;
            if( decl->kind == Expression::ProcDecl || decl->kind == Expression::MethSelect || decl->kind == Expression::IntfSelect )
                tmp->setType(decl->getType());
            else
                tmp->setType(decl->getType()->getType()); // decl->getType is the proctype
            lhs = tmp;
        }
        if( !ev->evaluate(lhs) )
            errorEv();
        if( lhs->getType() && lhs->getType()->kind != Type::NoType )
            line(lhs->pos).pop_(); // remove unused result
        ev->pop();
    }
    Expression::deleteAllExpressions();
}

void Parser2::StatementSequence() {
    blockDepth.push_back(RowCol(la.d_lineNr,la.d_colNr));
	while( la.d_type == Tok_Semi ) {
		expect(Tok_Semi, false, "StatementSequence");
	}
    while( FIRST_statement(la.d_type) ) {
		statement();
		while( la.d_type == Tok_Semi ) {
			expect(Tok_Semi, false, "StatementSequence");
		}
	}
    blockDepth.pop_back();
}

void Parser2::gotoLabel() {
	expect(Tok_ident, false, "gotoLabel");
    if( labels.contains(cur.d_val.constData()) )
        error(cur,"goto label is not unique within block");
    else
    {
        labels.insert(cur.d_val.constData(), Label(blockDepth,cur));
        line(cur).label_(cur.d_val);
    }
	expect(Tok_Colon, false, "gotoLabel");
}

void Parser2::GotoStatement() {
    const Token tok = la;
	expect(Tok_GOTO, true, "GotoStatement");
	expect(Tok_ident, false, "GotoStatement");
    line(tok).goto_(cur.d_val);
    gotos.push_back( qMakePair(blockDepth,cur));
}

void Parser2::IfStatement() {
	expect(Tok_IF, true, "IfStatement");
    line(cur).if_();
    Token t = la;

    Expression* cond = expression(0);
    if( cond )
        Evaluator::bindUniInt(cond->lhs, cond->rhs, ev);
    if( cond != 0 && !ev->evaluate(cond, true) )
        errorEv();
    Expression::deleteAllExpressions();
    if( ev->top().type == 0 || ev->top().type->kind != Type::BOOL )
        error(t, "expecting a boolean expression");
    ev->pop();
	expect(Tok_THEN, true, "IfStatement");
    line(cur).then_();
    StatementSequence();
    int level = 0;
	while( FIRST_ElsifStatement(la.d_type) ) {
        // inlined ElsifStatement();
        line(la).else_();
        expect(Tok_ELSIF, true, "ElsifStatement");
        line(cur).if_();
        Token t = la;
        if( !ev->evaluate(expression(0), true) )
            errorEv();
        Expression::deleteAllExpressions();
        if( ev->top().type == 0 || ev->top().type->kind != Type::BOOL )
            error(t, "expecting a boolean expression");
        ev->pop();
        expect(Tok_THEN, true, "ElsifStatement");
        line(cur).then_();
        StatementSequence();
        level++;
	}
	if( FIRST_ElseStatement(la.d_type) ) {
        // inlined ElseStatement();
        expect(Tok_ELSE, true, "ElseStatement");
        line(cur).else_();
        StatementSequence();
    }
    for( int i = 0; i < level; i++ )
        out->end_();
	expect(Tok_END, true, "IfStatement");
    line(cur).end_();
}

void Parser2::CaseStatement() {
    expect(Tok_CASE, true, "CaseStatement");
    const Token tok1 = cur;
    Token tok2 = la;
    Expression* e = expression(0);
    if( e == 0 )
        return; // already reported
    const bool typeCase = e->getType() && e->getType()->isObjectPointer();
    if( typeCase )
    {
        if( ev->langLevel < 4 )
            error(e->pos, QString("type case statements are not supported on language level %1").arg(ev->langLevel));
        if( e->decl == 0 && !e->isVariable() )
            error(e->pos, QString("type case expression must represent a variable"));
        Expression::lockArena();
        expect(Tok_OF, true, "CaseStatement");
        line(cur).if_();
        if( la.d_type == Tok_Bar )
            expect(Tok_Bar, false, "CaseStatement");
        TypeCase(e); // evaluates e and typename, emits then_, emits statements
        int level = 0;
        while( la.d_type == Tok_Bar )
        {
            expect(Tok_Bar, false, "CaseStatement");
            line(cur).else_();
            line(cur).if_();
            TypeCase(e);
            level++;
        }
        if( la.d_type == Tok_ELSE ) {
            expect(Tok_ELSE, true, "CaseStatement");
            line(cur).else_();
            StatementSequence();
        }
        for( int i = 0; i < level; i++ )
            out->end_();
        expect(Tok_END, true, "CaseStatement");
        line(cur).end_();
        Expression::unlockArena();
        Expression::deleteAllExpressions();
    }else
    {
        line(tok1).switch_();
        if( !ev->evaluate(e, false) )
            errorEv();
        if( !ev->isStackEmpty() )
        {
            Value& value = ev->topRef();
            if( value.mode == Value::Const && value.type && value.type->kind == Type::StrLit )
            {
                const QByteArray str = value.val.toByteArray();
                if( strlen(str.constData()) == 1 )
                {
                    value.val = QVariant::fromValue(quint8(str[0]));
                    value.type = mdl->getType(Type::CHAR);
                }
            }
        }
        if( !ev->assureTopOnMilStack(false, e->pos) )
            errorEv();
        Type* t = ev->top().type;
        Expression::deleteAllExpressions();
        ev->pop();
        if( t && !t->isInteger() && t->kind != Type::CHAR && t->kind != Type::ConstEnum )
            error(tok2, "case expression must be of integer, char or constant enumeration type");
        expect(Tok_OF, true, "CaseStatement");
        CaseLabels l;
        if( FIRST_Case(la.d_type) ) {
            Case(t, l);
        }
        while( la.d_type == Tok_Bar ) {
            expect(Tok_Bar, false, "CaseStatement");
            Case(t, l);
        }
        if( la.d_type == Tok_ELSE ) {
            expect(Tok_ELSE, true, "CaseStatement");
            line(cur).else_();
            StatementSequence();
        }
        expect(Tok_END, true, "CaseStatement");
        line(cur).end_();
    }
}

void Parser2::Case(Type* t, CaseLabels& ll) {
    CaseLabels l;
    Token tok = la;
    CaseLabelList(t,l);
    if( ll.contains(l) )
        error(tok,"label list overlaps with other cases");
    else
        ll += l;
    expect(Tok_Colon, false, "Case");
    QList<qint64> labels = l.toList();
    std::sort(labels.begin(), labels.end()); // avoid non-deterministic lists
    line(cur).case_(labels);
    out->then_();
    StatementSequence();
}

void Parser2::CaseLabelList(Type* t, CaseLabels& l) {
    LabelRange(t,l);
    while( la.d_type == Tok_Comma || FIRST_LabelRange(la.d_type) ) {
        if( la.d_type == Tok_Comma )
            expect(Tok_Comma, false, "CaseLabelList");
        LabelRange(t,l);
	}
}

void Parser2::LabelRange(Type* t, CaseLabels& l) {
    Token tok = la;
    qint64 lhs = label(t);
    if( l.contains(lhs) )
        error(tok,"label not unique in list");
	if( la.d_type == Tok_2Dot ) {
		expect(Tok_2Dot, false, "LabelRange");
        Token tok = la;
        const qint64 rhs = label(t);
        if( l.contains(rhs) )
            error(tok,"label not unique in list");
        else
            l.insert(rhs);
        if( lhs > rhs )
            do {
                if( l.contains(lhs) )
                    error(tok,"label range not unique in list");
                else
                    l.insert(lhs);
            }while(--lhs > rhs);
        else if ( lhs < rhs )
            do {
                if( l.contains(lhs) )
                    error(tok,"label range not unique in list");
                else
                    l.insert(lhs);
            }while(++lhs < rhs);
    }else
        l.insert(lhs);
}

void Parser2::TypeCase(Expression* e)
{
    const bool subjectOnStack = ev->evaluate(e, true);
    if( !subjectOnStack )
        errorEv();

    Expression* tyname = ConstExpression(0);
    if( tyname == 0 )
    {
        if( subjectOnStack )
        {
            line(e->pos).pop_();
            ev->pop();
        }
        line(e->pos).ldc_i4(0);
        expect(Tok_Colon, false, "Case");
        line(e->pos).then_();
        StatementSequence();
        return;
    }
    if( !ev->evaluate(tyname) )
        errorEv();
    if( tyname->getType()->kind == Type::Nil )
        line(e->pos).ldnull_(false);

    ev->pop(); // pop tyname
    ev->pop(); // pop e

    if( !assigCompat(e->getType(), tyname->getType(), e->pos) )
        error(tyname->pos,"label has incompatible type");

    if( tyname->getType()->kind == Type::Nil )
        line(e->pos).ceq_();
    else
    {
        Type* t = tyname->getType();
        if( t->kind == Type::Pointer )
            t = t->getType();
        line(e->pos).isinst_(ev->toQuali(t));
    }
    expect(Tok_Colon, false, "Case");
    line(e->pos).then_();

    // override the type of the guarded variable
    // NOTE that we cannot simply replace the type of the existing symbol (this fails e.g. in a recursive procedure
    // calling itself in a type case of one of its parameters), but likely need a new temporary symbol and then fix to the correct symbol
    Declaration* d = e->decl;
    if( d )
        typeOverrides.push_back(qMakePair(d, tyname->getType()));
    StatementSequence();
    if (d)
        typeOverrides.pop_back();
}

qint64 Parser2::label(Type* t) {
    Token tok = la;
    Expression* e = ConstExpression(0);
    if( e == 0 ) {
        Expression::deleteAllExpressions();
        return 0;
    }
    if( !ev->evaluate(e) )
        errorEv();
    Value res = ev->pop();
    if( !assigCompat(t, e, e->pos) )
        error(tok,"label has incompatible type");
    if( res.type && res.type->kind == Type::StrLit )
    {
        QByteArray str = res.val.toByteArray();
        if( str.size() > 2 || str[1] != 0 )
            error(tok,"invalid character literal");
        else
            res.val = quint8(str[0]);
    }
    if( res.type && res.type->kind == Type::CHAR )
        res.val = quint8(res.val.toLongLong()); // char is unsigned, but QVariant holds a signed char
    Expression::deleteAllExpressions();
    return res.val.toLongLong();
}

void Parser2::WhileStatement() {
	expect(Tok_WHILE, true, "WhileStatement");
    line(cur).while_();
    const Token t = la;
    Expression* res = expression(0);
    if( res && !ev->evaluate(res, true) )
        errorEv();
    if( ev->top().type == 0 || ev->top().type->kind != Type::BOOL )
        error(t,"expecting boolean expression");
    Expression::deleteAllExpressions();
    ev->pop();
    expect(Tok_DO, true, "WhileStatement");
    line(cur).do_();
    StatementSequence();
	expect(Tok_END, true, "WhileStatement");
    line(cur).end_();
}

void Parser2::RepeatStatement() {
	expect(Tok_REPEAT, true, "RepeatStatement");
    line(cur).repeat_();
	StatementSequence();
	expect(Tok_UNTIL, true, "RepeatStatement");
    line(cur).until_();
    const Token t = la;
    if( !ev->evaluate(expression(0), true) )
        errorEv();
    if( ev->top().type == 0 || ev->top().type->kind != Type::BOOL )
        error(t,"expecting boolean expression");
    Expression::deleteAllExpressions();
    ev->pop();
    out->end_();
}

void Parser2::ForStatement() {
	expect(Tok_FOR, true, "ForStatement");
	expect(Tok_ident, false, "ForStatement");
    Declaration* idxvar = findDecl(cur);
    if( idxvar == 0 )
        return; // already reported
    if( !idxvar->isLvalue() )
    {
        error(cur,"identifier must reference a variable or parameter");
        return;
    }
    if( idxvar->getType() == 0 || !idxvar->getType()->isInteger() )
    {
        error(cur,"control variable must be of integer type");
        return;
    }
    markRef(idxvar, cur.toRowCol());

    // TODO: support enums as well
    expect(Tok_ColonEq, false, "ForStatement");
    Token tok = cur;

    {
        // i := start
        Expression* lhs = toExpr(idxvar, tok.toRowCol());
        Expression* start = expression(0);
        ev->bindUniInt(start,idxvar->getType()->isInt());
        if (!assigCompat(idxvar->getType(), start, tok.toRowCol()))
            error(tok, "start expression is not compatible with control variable");
        ev->assign(lhs, start, tok.toRowCol());
        Expression::deleteAllExpressions();
    }

    expect(Tok_TO, true, "ForStatement");
    tok = cur;
    Declaration* to = addTemp(idxvar->getType(), tok.toRowCol());
    {
        // to := end
        Expression* lhs = toExpr(to, to->pos);
        Expression* end = expression(idxvar->getType());
        ev->bindUniInt(end, idxvar->getType()->isInt());
        if( end && end->getType()->kind != idxvar->getType()->kind )
            end = ev->createAutoConv(end, idxvar->getType());
        ev->assign(lhs, end, to->pos);
        Expression::deleteAllExpressions();
    }

    int by = 1;
	if( la.d_type == Tok_BY ) {
		expect(Tok_BY, true, "ForStatement");
        tok = la;
        Expression* e = ConstExpression(0);
        if( e ) {
            ev->bindUniInt(e, idxvar->getType()->isInt());
            if( !ev->evaluate(e) )
                errorEv();
            Value v = ev->pop();
            if( idxvar && !assigCompat(idxvar->getType(), e, e->pos) )
                error(tok,"constant expression is not compatible with control variable");
            else
                by = v.val.toInt();
            if( by == 0 )
                error(tok,"BY expression cannot be zero");
        }
        Expression::deleteAllExpressions();
    }
	expect(Tok_DO, true, "ForStatement");
    tok = cur;

    line(tok).while_();
    {
        // while i <= to
        Expression* lhs = toExpr(idxvar, tok.toRowCol());
        lhs->byVal = true;
        Expression* rhs = toExpr(to, tok.toRowCol());
        rhs->byVal = true;
        Expression* op = Expression::create(by > 0 ? Expression::Leq : Expression::Geq, tok.toRowCol());
        op->lhs = lhs;
        op->rhs = rhs;
        op->setType(lhs->getType());
        if( !ev->evaluate(op) )
            errorEv();
        ev->pop();
        Expression::deleteAllExpressions();
    }
    line(tok).do_();
    StatementSequence();

    // i := i + 1
    {
        Expression* lhs = toExpr(idxvar, tok.toRowCol());

        Expression* l = toExpr(idxvar, tok.toRowCol());
        l->byVal = true;

        Expression* r = Expression::create(Expression::Literal, tok.toRowCol());
        r->setType(idxvar->getType());
        r->val = by;

        Expression* rhs = Expression::create(Expression::Add, tok.toRowCol());
        rhs->lhs = l;
        rhs->rhs = r;
        rhs->setType(idxvar->getType());

        ev->assign(lhs, rhs, rhs->pos);
        Expression::deleteAllExpressions();
    }

    line(la).end_();
	expect(Tok_END, true, "ForStatement");
}

void Parser2::LoopStatement() {
	expect(Tok_LOOP, true, "LoopStatement");
    line(cur).loop_();
    loopStack.push_back(RowCol(cur.d_lineNr,cur.d_colNr));
	StatementSequence();
	expect(Tok_END, true, "LoopStatement");
    loopStack.pop_back();
    line(cur).end_();
}

void Parser2::ExitStatement() {
	expect(Tok_EXIT, true, "ExitStatement");
    line(cur).exit_();
    if( loopStack.isEmpty() )
        error(cur,"cannot call exit when not in a loop");
}

void Parser2::procedure() {
	if( la.d_type == Tok_PROCEDURE ) {
		expect(Tok_PROCEDURE, true, "procedure");
	} else if( la.d_type == Tok_PROC ) {
		expect(Tok_PROC, true, "procedure");
	} else
		invalid("procedure");
}

Type* Parser2::ProcedureType() {
    const Token t = la;
	procedure();
    bool bound = false;
    Type* p = new Type();
    p->pos = t.toRowCol();
    p->kind = Type::Proc;
    typeStack.push_back(p);
    if( la.d_type == Tok_Lpar && (peek(2).d_type == Tok_POINTER || peek(2).d_type == Tok_Hat) ) {
        expect(Tok_Lpar, false, "ProcedureType");
        if( ev->langLevel < 1 )
            error(cur,"bound procedure types not available on current language level");
        if( la.d_type == Tok_POINTER ) {
            expect(Tok_POINTER, false, "ProcedureType");
        } else if( la.d_type == Tok_Hat ) {
            expect(Tok_Hat, false, "ProcedureType");
        }
        expect(Tok_Rpar, false, "ProcedureType");
        bound = true;
    }
    mdl->openScope(0);
    Type* ret = 0;
	if( FIRST_FormalParameters(la.d_type) ) {
        ret = FormalParameters();
	}
    p->typebound = bound;
    p->subs = toList(mdl->closeScope(true));
    p->setType(ret);
    typeStack.pop_back();
    return p;
}

Declaration* Parser2::ProcedureHeader(bool inForward, QByteArray* rt, Declaration** forwardDecl) {
    if( forwardDecl )
        *forwardDecl = 0;
    NameAndType receiver;
    bool autoself = false;
    if( FIRST_Receiver(la.d_type) ) {
        if( ev->langLevel < 1 )
            error(la, "type-bound procedures not available on current language level");
        receiver = Receiver();
    }else if( la.d_type == Tok_ident && peek(2).d_type == Tok_Dot )
    {
        if( ev->langLevel < 1 )
            error(la, "type-bound procedures not available on current language level");
        receiver = Receiver2();
        autoself = true;
    }

    if( !receiver.tn.d_val.isEmpty() && rt )
        *rt = receiver.tn.d_val;

    const IdentDef id = identdef();
    if( !id.isValid() )
        return 0; // invalid syntax

    Declaration* forward = 0;

    if( receiver.t )
        mdl->openScope(0); // avoid that the new proc is entered in module scope
    else
    {
        forward = mdl->findDecl(id.name.d_val,false);
        if( forward && (forward->kind != Declaration::ForwardDecl || inForward) )
        {
            error(id.name, QString("procedure name is not unique: %1").arg(id.name.d_val.constData()) );
            return 0;
        }else if(forward)
            forward->name.clear(); // make forward invisible
    }
    Declaration* procDecl = addDecl(id, Declaration::Procedure);
    if( receiver.t )
    {
        mdl->closeScope(true);
        procDecl->outer = 0;
    }

    mdl->openScope(procDecl);

    if( receiver.t )
    {
        // add the method to the object type
        Type* objectType = receiver.t;
        if( objectType->kind == Type::Pointer )
            objectType = objectType->getType();

        forward = objectType->findSub(id.name.d_val);
        if( forward && (forward->kind != Declaration::ForwardDecl || inForward) )
        {
            error(id.name, "method name not unique in object type");
            mdl->closeScope();
            delete procDecl;
            return 0;
        }else if( forward )
            forward->name.clear();

        objectType->subs.append(procDecl);
        Q_ASSERT(procDecl->outer == 0);
        procDecl->outer = objectType->decl;
        procDecl->typebound = true;
        procDecl->dynamic = objectType->kind == Type::Object;
        procDecl->autoself = autoself;
        objectType->typebound = true;

        Declaration* param = addDecl(receiver.id, 0, Declaration::ParamDecl);
        param->typebound = true;
        if( receiver.t->kind == Type::Pointer )
            param->setType(receiver.t);
        else
        {
            // Take care that the hidden "self" parameter is always pointer to T
            Type* ptr = addHelperType(Type::Pointer, 0, receiver.t, receiver.id.toRowCol());
            param->setType(ptr);
        }
        receiver.t = objectType;
    }

    if( FIRST_FormalParameters(la.d_type) ) {
        procDecl->setType(FormalParameters());
    }

    if( forward )
    {
        if( !matchFormals(forward->getParams(true), procDecl->getParams(true) ) ||
                !matchResultType(forward->getType(), procDecl->getType()) ||
                forward->visi != procDecl->visi ||
                forward->typebound != procDecl->typebound )
            error(id.name,"procedure declaration is not compatible with preceding forward declaration");
    }

    if( forward )
        forward->data = QVariant::fromValue(procDecl);
    if( forwardDecl )
        *forwardDecl = forward;

    return procDecl;
}

Mil::Emitter &Parser2::line(const RowCol & pos)
{
    out->line_(pos);
    return *out;
}

Mil::Emitter &Parser2::line(const Token & t)
{
    out->line_(t.toRowCol());
    return *out;
}

void Parser2::ProcedureDeclaration() {
	if( ( ( peek(1).d_type == Tok_PROC || peek(1).d_type == Tok_PROCEDURE ) && peek(2).d_type == Tok_Hat )  ) {
        ForwardDeclaration();
    } else if( FIRST_ProcedureHeading(la.d_type) ) {
        procedure();

        QByteArray receiverType;
        Declaration* forward = 0;
        Declaration* procDecl = ProcedureHeader(false, &receiverType, &forward);
        if( procDecl == 0 )
            return;

        Declaration* enclosing = ev->getCurProc();
        ev->pushCurProc(procDecl);
        deferred.push_back(DeferredLevel());

        if( peek(1).d_type == Tok_EXTERN || ( peek(1).d_type == Tok_Semi && peek(2).d_type == Tok_EXTERN ) ) {
            // EXTERN procedure
            if( la.d_type == Tok_Semi ) {
                expect(Tok_Semi, false, "ProcedureDeclaration");
            }
            expect(Tok_EXTERN, true, "ProcedureDeclaration");
            if( ev->langLevel < 1 )
                error(cur, "EXTERN not allowed in language level 0");
            procDecl->extern_ = true;
            if( enclosing && enclosing->invar )
                error(procDecl->pos, "nested procedures of an INVAR procedure must be INVAR");
            if( la.d_type == Tok_ident ) {
                expect(Tok_ident, true, "ProcedureDeclaration");
                if( cur.d_val == "C" || cur.d_val == "c" )
                    procDecl->ffi_ = true;
                else
                    error(cur, "expecting 'C' after EXTERN");
                if( la.d_type == Tok_string ) {
                    expect(Tok_string, true, "ProcedureDeclaration");
                    procDecl->data = cur.d_val;
                }
            }else if( la.d_type == Tok_string )
            {
                expect(Tok_string, true, "ProcedureDeclaration");
                procDecl->ffi_ = true;
                procDecl->data = cur.d_val;
            }
            QByteArray id = procDecl->data.toByteArray();
#if 0
            // id is already quoted
            if( !id.isEmpty() )
                id = ev->quote(id);
#endif
            out->beginProc(ev->toQuali(procDecl).second, procDecl->pos, procDecl->outer->kind == Declaration::Module &&
                           procDecl->visi > 0, procDecl->ffi_ ? Mil::ProcData::Foreign : Mil::ProcData::Extern, id);

            const QList<Declaration*> params = procDecl->getParams(true);
            foreach( Declaration* p, params )
                out->addArgument(ev->toQuali(p->getType()),p->name, p->pos);
            if( procDecl->getType() && procDecl->getType()->kind != Type::NoType )
                out->setReturnType(ev->toQuali(procDecl->getType()));

            out->endProc(cur.toRowCol());
        } else if( la.d_type == Tok_INLINE || la.d_type == Tok_INVAR || la.d_type == Tok_Semi || FIRST_ProcedureBody(la.d_type) ) {
            quint8 kind = ev->langLevel == 0 ?
                        Mil::ProcData::Inline // on ev->langLevel 0 all procedures are implicitly inline
                      : Mil::ProcData::Normal;
			if( la.d_type == Tok_INLINE || la.d_type == Tok_INVAR ) {
				if( la.d_type == Tok_INLINE ) {
					expect(Tok_INLINE, true, "ProcedureDeclaration");
                    procDecl->inline_ = true;
                    kind = Mil::ProcData::Inline;
                } else if( la.d_type == Tok_INVAR ) {
                    expect(Tok_INVAR, true, "ProcedureDeclaration");
                    procDecl->invar = true;
                    if( ev->langLevel == 0 )
                    {
                        procDecl->inline_ = true;
                        kind = Mil::ProcData::Inline;
                    }else
                        kind = Mil::ProcData::Invar;
                } else
                    invalid("ProcedureDeclaration");
                if( procDecl->typebound )
                    error(cur, "INLINE and INVAR not supported for type-bound procedures");
            }
            if( enclosing && enclosing->invar && !procDecl->invar )
                error(procDecl->pos, "nested procedures of an INVAR procedure must be INVAR");
            if( procDecl->invar && !(forward && forward->invar) )
                foreach( Declaration* param, procDecl->getParams(true) )
                    if( !isInvarParameterType(param) )
                        error(param->pos, "type not allowed in INVAR procedures");
            if( procDecl->invar && procDecl->getType() && procDecl->getType()->kind != Type::NoType &&
                    procDecl->getType()->kind >= Type::MaxBasicType &&
                    procDecl->getType()->kind != Type::ConstEnum )
                error(procDecl->pos, "the result type of an INVAR procedure must be a basic or enumeration type");
			if( la.d_type == Tok_Semi ) {
				expect(Tok_Semi, false, "ProcedureDeclaration");
			}
            QByteArray binding;
            if( procDecl->typebound )
            {
                Type* cls = procDecl->link->getType()->getType(); // receiver is always pointer to T
                Type* base = cls->getType(); // base is always Object, not pointer to Object
                Declaration* super = base ? base->findMember(procDecl->name) : 0; // forward names were cleared
                if( super && super->kind == Declaration::Procedure )
                {
                    super->hasSubs = true;
                    procDecl->data = QVariant::fromValue(super);
                    if( !matchFormals(super->getParams(false), procDecl->getParams(false)) || !matchResultType(super->getType(),procDecl->getType()) )
                        error(procDecl->pos, "formal parameters do not match with the overridden procedure");
                    if( first )
                        subs[super].append(procDecl);
                }
                binding = ev->toQuali(cls).second;
                if( kind == Mil::ProcData::Invar )
                    error(procDecl->pos, "invar procedures cannot be type-bound");
                else if( kind == Mil::ProcData::Inline && cls->kind != Type::Record )
                    error(procDecl->pos, "inline procedures can only be bound to record types");
            }
            out->beginProc(ev->toQuali(procDecl).second, procDecl->pos,
                           procDecl->outer->kind == Declaration::Module &&
                           procDecl->visi > 0, kind, binding);

            const QList<Declaration*> params = procDecl->getParams(true);
            foreach( Declaration* p, params )
                out->addArgument(ev->toQuali(p->getType()),p->name, p->pos); // the SELF param is explicit
            if( procDecl->getType() && procDecl->getType()->kind != Type::NoType )
                out->setReturnType(ev->toQuali(procDecl->getType()));

            // inlined ProcedureBody();
            DeclarationSequence();
            resolveDeferreds();
            block();
            expect(Tok_END, true, "ProcedureBody");
            if( !ev->checkInlineRecursion(procDecl) )
                errorEv();
            out->endProc(la.toRowCol());

            if( la.d_type == Tok_ident && peek(2).d_type == Tok_Dot )
            {
                expect(Tok_ident, false, "ProcedureBody");
                if( receiverType.constData() != cur.d_val.constData() )
                    error(cur, QString("prefix of name after END must correspond with the receiver type") );
                else
                    markRef(procDecl->outer, cur.toRowCol(), Symbol::End);
                expect(Tok_Dot, false, "ProcedureBody");
            }
            expect(Tok_ident, false, "ProcedureBody");
            if( procDecl->name.constData() != cur.d_val.constData() )
                error(cur, QString("name after END differs from procedure name") );
            else
                markRef(procDecl, cur.toRowCol(), Symbol::End);
        }else
            invalid("ProcedureDeclaration");
        if( forward && forward->invar != procDecl->invar )
            error(procDecl->pos, "INVAR attribute of forward declaration and procedure declaration must agree");
        mdl->closeScope();
        ev->popCurProc();
        deferred.pop_back();
#if 0
        // TODO this happens and has to be fixes
        if( !ev->isStackEmpty() )
            error(procDecl->pos, "leaving proc evaluation stack is not empty");
#endif
	} else
		invalid("ProcedureDeclaration");
}

Parser2::NameAndType Parser2::Receiver() {
    NameAndType res;
    expect(Tok_Lpar, false, "Receiver");
    expect(Tok_ident, false, "Receiver");
    res.id = cur;
    expect(Tok_Colon, false, "Receiver");
    expect(Tok_ident, false, "Receiver");
    res.tn = cur;
    Declaration* d = findDecl(cur);
    if( d == 0 )
        return res; // already reported
    if( d->kind != Declaration::TypeDecl || d->getType() == 0 ||
            (d->getType()->kind != Type::Object && d->getType()->kind != Type::Pointer && d->getType()->kind != Type::Record ) ||
            (d->getType()->kind == Type::Pointer &&
                ( d->getType()->getType() == 0 || (d->getType()->getType()->kind != Type::Object && d->getType()->getType()->kind != Type::Record))))
    {
        error(res.tn, "receiver must be an object or record or pointer to object or record type");
        return res;
    }else
        res.t = d->getType(); // res is an object or pointer to object
    expect(Tok_Rpar, false, "Receiver");
    markRef(d, res.tn.toRowCol());
    return res;
}

Parser2::NameAndType Parser2::Receiver2()
{
    NameAndType res;
    res.id = la;
    res.id.d_val = self;
    expect(Tok_ident, false, "Receiver");
    res.tn = cur;
    Declaration* cls = findDecl(cur);
    if( cls == 0 )
        return res; // already reported
    if( cls->kind != Declaration::TypeDecl || cls->getType() == 0 ||
            (cls->getType()->kind != Type::Object && cls->getType()->kind != Type::Pointer && cls->getType()->kind != Type::Record ) ||
            (cls->getType()->kind == Type::Pointer &&
                ( cls->getType()->getType() == 0 || (cls->getType()->getType()->kind != Type::Object && cls->getType()->getType()->kind != Type::Record))))
    {
        error(res.tn, "receiver must be an object or record or pointer to object or record type");
        return res;
    }else
        res.t = cls->getType(); // res is an object or pointer to object
    markRef(cls, res.tn.toRowCol());
    expect(Tok_Dot, false, "Receiver");
    return res;
}

void Parser2::block(bool moduleBody) {
	expect(Tok_BEGIN, true, "block");
    beginFinallyEnd(false, cur.toRowCol());
    if( la.d_type == Tok_FINALLY ) {
        expect(Tok_FINALLY, false, "block");
        if( moduleBody )
            error(cur,"FINALLY not supported in the module body");
        else if( ev->langLevel < 2 )
            error(cur,"FINALLY sections are only supported on language level 2 and above");
        beginFinallyEnd(true, cur.toRowCol());
    }
}

void Parser2::DeclarationSequence() {
    while( la.d_type == Tok_CONST || la.d_type == Tok_TYPE || la.d_type == Tok_VAR || FIRST_ProcedureDeclaration(la.d_type) ) {
		if( la.d_type == Tok_CONST ) {
			expect(Tok_CONST, true, "DeclarationSequence");
			while( FIRST_ConstDeclaration(la.d_type) ) {
				ConstDeclaration();
				if( la.d_type == Tok_Semi ) {
					expect(Tok_Semi, false, "DeclarationSequence");
				}
			}
		} else if( la.d_type == Tok_TYPE ) {
			expect(Tok_TYPE, true, "DeclarationSequence");
			while( FIRST_TypeDeclaration(la.d_type) ) {
				TypeDeclaration();
				if( la.d_type == Tok_Semi ) {
					expect(Tok_Semi, false, "DeclarationSequence");
				}
			}
        } else if( la.d_type == Tok_VAR ) {
			expect(Tok_VAR, true, "DeclarationSequence");
			while( FIRST_VariableDeclaration(la.d_type) ) {
				VariableDeclaration();
				if( la.d_type == Tok_Semi ) {
					expect(Tok_Semi, false, "DeclarationSequence");
				}
			}
		} else if( FIRST_ProcedureDeclaration(la.d_type) ) {
            resolveDeferreds();
			ProcedureDeclaration();
			if( la.d_type == Tok_Semi ) {
				expect(Tok_Semi, false, "DeclarationSequence");
			}
		} else
			invalid("DeclarationSequence");
	}
}

void Parser2::ReturnStatement() {
	expect(Tok_RETURN, true, "ReturnStatement");
    const Token ret = cur;
    if( mdl->getTopScope()->kind != Declaration::Procedure )
        error(cur,"return statement only supported in a procedure declaration");
    if( inFinally )
        error(cur,"return statement not allowed in FINALLY section");
    if( FIRST_expression(la.d_type) ) {
        if( mdl->getTopScope()->getType() == 0 || mdl->getTopScope()->getType()->kind == Type::NoType )
                error(cur,"this return statement doesn't expect an expression");
        Type* retType = mdl->getTopScope()->getType();
        if( retType == 0 )
            return; // reported elsewhere
        const Token tok = la;
        Expression* e = expression(retType);
        ev->bindUniInt(e, retType->isInt());
        if( e && !ev->evaluate(e) )
        {
            errorEv();
            Expression::deleteAllExpressions();
            return;
        }
        if( e && !assigCompat( retType, e, e->pos ) )
        {
            error(tok,QString("expression is not compatible with the return type (%1, %2)")
                  .arg(Type::name[retType->kind]).arg(Type::name[e->getType()->kind]));
        }
        if( e && !ev->prepareRhs(retType, false, e->pos) )
            errorEv();
        ev->pop();
        line(ret).ret_(true);
        Expression::deleteAllExpressions();
    }else if( mdl->getTopScope()->getType() != 0 && mdl->getTopScope()->getType()->kind != Type::NoType )
        error(cur,"this return statement requires an expression");
    else
        line(ret).ret_(false);
}

Type* Parser2::FormalParameters() {
	expect(Tok_Lpar, false, "FormalParameters");
	if( FIRST_FPSection(la.d_type) ) {
		FPSection();
        while( FIRST_FPSection(la.d_type) ||
               ( peek(1).d_type == Tok_Semi && ( peek(2).d_type == Tok_ident ||peek(2).d_type == Tok_CONST ) ) )
        {
			if( la.d_type == Tok_Semi ) {
				expect(Tok_Semi, false, "FormalParameters");
			}
			FPSection();
		}
#if 0
        // we no longer support variadic procs (too much effort, viable alternatives, too little benefit)
		if( la.d_type == Tok_Semi || la.d_type == Tok_2Dot ) {
			if( la.d_type == Tok_Semi ) {
				expect(Tok_Semi, false, "FormalParameters");
			}
			expect(Tok_2Dot, false, "FormalParameters");
            cur.d_val = Token::getSymbol("..");
            if( mdl->getTopScope()->typebound )
                error(cur, "type-bound procedures don't support variable parameters");
            Declaration* d = addDecl(cur,0,Declaration::ParamDecl);
            d->outer = mdl->getTopScope();
            d->setType(mdl->getType(Type::NoType));
        }
#endif
	}
	expect(Tok_Rpar, false, "FormalParameters");
    Type* res = 0;
	if( la.d_type == Tok_Colon ) {
		expect(Tok_Colon, false, "FormalParameters");
        res = ReturnType();
	}
    if(res == 0)
        res = mdl->getType(Type::NoType);
    return res;
}

Type* Parser2::ReturnType() {
    bool ptr = false;
    bool volatile_ = false;
	if( la.d_type == Tok_POINTER || la.d_type == Tok_Hat ) {
		if( la.d_type == Tok_POINTER ) {
			expect(Tok_POINTER, false, "ReturnType");
			expect(Tok_TO, false, "ReturnType");
            ptr = true;
		} else if( la.d_type == Tok_Hat ) {
			expect(Tok_Hat, false, "ReturnType");
            ptr = true;
		} else
			invalid("ReturnType");
        if( la.d_type == Tok_VAR ) {
            expect(Tok_VAR, true, "ReturnType");
            volatile_ = true;
        }
	}
    Type* t = NamedType();
    if( t && ptr )
    {
        Type* res = addHelperType(Type::Pointer, volatile_ ? 1 : 0, t, t->pos);
        t = res;
    }else if( t )
    {
        if( t->kind == Type::Array && t->len == 0 )
            error(t->pos, "return type cannot be an open array");
    }
    return t;
}

void Parser2::FPSection() {
    bool isConst = false;
    if( la.d_type == Tok_CONST )
    {
        expect(Tok_CONST, false, "FPSection");
        isConst = true;
    }
	expect(Tok_ident, false, "FPSection");
    TokenList l;
    l << cur;
	while( la.d_type == Tok_Comma || la.d_type == Tok_ident ) {
		if( la.d_type == Tok_Comma ) {
			expect(Tok_Comma, false, "FPSection");
		}
		expect(Tok_ident, false, "FPSection");
        l << cur;
    }
	expect(Tok_Colon, false, "FPSection");
    Type* t = FormalType();
    for(int i = 0; i < l.size(); i++ )
    {
        bool doublette = false;
        Declaration* d = addDecl(l[i], 0, Declaration::ParamDecl, &doublette);
        if( doublette )
            error(l[i], "parameter name not unique");
        else
        {
            if( isConst )
                d->visi = Node::ReadOnly;
            d->setType(t);
        }
    }
}

Type* Parser2::FormalType() {
    const Token tok = la;
    Type* t = type();
    openArrayError(tok,t);
    invalidTypeError(tok,t);
    return t;
}

void Parser2::module(const Import & import) {
    if( la.d_type != Tok_MODULE )
    {
        la.d_sourcePath = scanner->source();
        la.d_lineNr = 1;
        error(la,"not a Micron module");
        return;
    }

    Declaration* modecl = new Declaration();
    modecl->kind = Declaration::Module;
    if( thisMod )
        delete thisMod;
    thisMod = modecl;

    expect(Tok_MODULE, true, "module");
    expect(Tok_ident, false, "module");
    const QByteArray unsuffixedName = cur.d_val;
    modecl->name = cur.d_val;
    modecl->pos = cur.toRowCol();

    mdl->openScope(modecl);

    if( first )
    {
        first->decl = modecl;
        first->kind = Symbol::Module;
        first->pos = modecl->pos;
        first->len = modecl->name.size();
    }
    markDecl(modecl);

    ModuleData modata;
    modata.path = import.path;
    if( modata.path.isEmpty() ) // import is optional parameter
        modata.path += cur.d_val;
    modata.source = scanner->source();
    modata.metaActuals = import.metaActuals;

    if( imp && !import.metaActuals.isEmpty() )
        modata.suffix = imp->moduleSuffix(import.metaActuals);

    if( !modata.suffix.isEmpty() )
    {
        modata.fullName = Token::getSymbol(imp->modulePath(modata.path) + modata.suffix);
        modecl->name = Token::getSymbol(modecl->name + modata.suffix);
    }else
        modata.fullName = Token::getSymbol(modata.path.join('$'));

    importer = Token();
    if( import.importer )
    {
        importer.d_sourcePath = import.importer->data.value<ModuleData>().source;
        importer.d_lineNr = import.importedAt.d_row;
        importer.d_colNr = import.importedAt.d_col;
    }

    QByteArrayList metaParamNames;
    if( FIRST_MetaParams(la.d_type) ) {
        modata.metaParams = MetaParams(); // produces all typedecls and constdecls corresponding to the meta params
                                          // modata.metaParams receives a reference to those for modification in case meta actuals are available

        if( !import.metaActuals.isEmpty() )
        {
            // create an instance of a generic module
            if( import.metaActuals.size() != modata.metaParams.size() )
            {
                errors << Error("number of formal and actual meta parameters doesn't match", importer);
            }else
                for( int i = 0; i < modata.metaParams.size(); i++ )
                {
                    if( import.metaActuals[i].type == 0 )
                    {
                        errors << Error(QString("actual meta parameter %1 has no valid type").arg(i+1), importer);
                        continue;
                    }
                    if( (import.metaActuals[i].isConst() && modata.metaParams[i]->kind != Declaration::ConstDecl) ||
                            (!import.metaActuals[i].isConst() && modata.metaParams[i]->kind == Declaration::ConstDecl) )
                    {
                        errors << Error(QString("formal and actual meta parameter %1 not compatible").arg(i+1), importer);
                    }

#if 1
                    // we have to always replace the type.
                    // otherwise the wrong type is created when doing new(T) in the generic, and there
                    // is a loophole in type checking
                    if( modata.metaParams[i]->getType() && modata.metaParams[i]->ownstype )
                        delete modata.metaParams[i]->getType();
                    modata.metaParams[i]->setType(import.metaActuals[i].type);
                    modata.metaParams[i]->ownstype = false;
                    if( import.metaActuals[i].isConst() && modata.metaParams[i]->kind == Declaration::ConstDecl)
                        modata.metaParams[i]->data = import.metaActuals[i].val;
#endif
                }
        }else
        {
            modecl->generic = true; // a module with meta params without meta actuals
            for( int i = 0; i < modata.metaParams.size(); i++ )
                metaParamNames << modata.metaParams[i]->name;
        }
    }else if( !import.metaActuals.isEmpty() )
        errors << Error("cannot instantiate a non generic module",importer);

    if( la.d_type == Tok_Lbrack ) {
        ModuleAttributes();
    }

    modata.langLevel = ev->langLevel;
    modecl->data = QVariant::fromValue(modata);

    if( la.d_type == Tok_Semi ) {
		expect(Tok_Semi, false, "module");
	}
    out->beginModule(modata.fullName,modata.source,modecl->pos, metaParamNames);

    for( int i = 0; i < modata.metaParams.size(); i++ )
    {
        Type* type = modata.metaParams[i]->getType();

        if( type && type->kind == Type::Generic )
            modecl->generic = true; // not fully instantiated

        if( modata.metaParams[i]->kind == Declaration::ConstDecl )
        {
             out->addConst(ev->toQuali(type), modata.metaParams[i]->name, modata.metaParams[i]->pos, modata.metaParams[i]->data );
             if( modata.metaParams[i]->data.isNull() )
                 modecl->generic = true; // not fully instantiated
        } else if( type && type->kind == Type::Generic )
        {
#if 1
            // when the type is not yet determined we need an up-front generic declaration of the type, otherwise we cannot resolve all
            // required symbols. A WHERE clause can later update the type of this declaration.
            out->addType(ev->toQuali(type).second, type->decl->pos,type->decl->isPublic(), Mil::Quali(), Mil::EmiTypes::Generic);
#endif
        }
    }

    if( !import.metaActuals.isEmpty() && import.importer )
        out->addImport(import.importer->data.value<ModuleData>().fullName, import.importedAt, true);

    while( FIRST_ImportList(la.d_type) || la.d_type == Tok_WHERE || FIRST_DeclarationSequence(la.d_type) ) {
		if( FIRST_ImportList(la.d_type) ) {
			ImportList();
        }else if( la.d_type == Tok_WHERE )
        {
            WhereDecls();
        } else if( FIRST_DeclarationSequence(la.d_type) || la.d_type == Tok_BEGIN ||
                   la.d_type == Tok_TYPE || la.d_type == Tok_VAR || la.d_type == Tok_CONST ||
                   la.d_type == Tok_IMPORT || la.d_type == Tok_END ||
                   la.d_type == Tok_PROCEDURE || la.d_type == Tok_PROC ) {
            DeclarationSequence();
		} else
			invalid("module");
	}
	if( FIRST_block(la.d_type) ) {
        IdentDef id;
        id.name= la;
        id.name.d_val = "begin$"; // keep $ postfix, because "begin" is a MIL keyword
        id.visi = Node::Private;
        Declaration* procDecl = addDecl(id, Declaration::Procedure);
        procDecl->init = true;
        ev->pushCurProc(procDecl);
        mdl->openScope(procDecl);
        out->beginProc("begin$", la.toRowCol(),0, ev->langLevel == 0 ? Mil::ProcData::ModuleEntry : Mil::ProcData::ModuleInit);
        resolveDeferreds();
        block(true);
        out->endProc(RowCol());
        mdl->closeScope();
        ev->popCurProc();
    }
	expect(Tok_END, true, "module");

#if 0
    for( int i = 0; i < modata.metaParams.size(); i++ )
    {
        // TODO here are finally all generic params declared, for which there was no where clause
        Type* type = modata.metaParams[i]->getType();
        if( type && type->kind == Type::Generic )
            out->addType(ev->toQuali(type).second, type->decl->pos,type->decl->isPublic(), ev->toQuali(type), Mil::EmiTypes::Generic);
    }
#endif

    out->endModule(la.toRowCol());
    expect(Tok_ident, false, "module");
    if( cur.d_val.constData() != unsuffixedName.constData() )
        error(cur, "name after end of module must be the same as the module name");
    else
        markRef(modecl, cur.toRowCol(), Symbol::End);
	if( la.d_type == Tok_Dot ) {
		expect(Tok_Dot, false, "module");
	}

    resolveDeferreds(true); // report remaining deferreds not resolved as error
    checkForwards();
    // TODO: check for unused imports

    mdl->closeScope();

    if( first )
        last->next = first; // close the circle
}

void Parser2::ImportList() {
	expect(Tok_IMPORT, true, "ImportList");
	import();
	while( la.d_type == Tok_Comma || FIRST_import(la.d_type) ) {
		if( la.d_type == Tok_Comma ) {
			expect(Tok_Comma, false, "ImportList");
		}
		import();
	}
	if( la.d_type == Tok_Semi ) {
		expect(Tok_Semi, false, "ImportList");
	}
}

void Parser2::import() {
    Token localName;
    if( ( peek(1).d_type == Tok_ident && peek(2).d_type == Tok_ColonEq )  ) {
		expect(Tok_ident, false, "import");
        localName = cur;
		expect(Tok_ColonEq, false, "import");
	}
    TokenList path;
	expect(Tok_ident, false, "import");
    path << cur;
	while( la.d_type == Tok_Dot ) {
		expect(Tok_Dot, false, "import");
		expect(Tok_ident, false, "import");
        path << cur;
    }

    const bool hasAlias = localName.d_type != 0;
    if( localName.d_type == 0 )
        // import b
        localName = path.last();
    //else
        // import a := b

    bool doublette;
    Declaration* importDecl = addDecl(localName, 0, Declaration::Import,&doublette, false);
    markDecl(importDecl);

    Import import;
    import.importer = thisMod;
    import.importedAt = localName.toRowCol();
    foreach( const Token& t, path)
        import.path << t.d_val;

	if( FIRST_MetaActuals(la.d_type) ) {
        // inlined MetaActuals();
        //resolveDeferreds();
        expect(Tok_Lpar, false, "MetaActuals");
        Expression* e = ConstExpression(0);
        Value v;
        if( e ) {
            if( !ev->evaluate(e) )
                errorEv();
            v = ev->pop();
        }
        import.metaActuals << v;
        Expression::deleteAllExpressions();
        while( la.d_type == Tok_Comma || FIRST_ConstExpression(la.d_type) ) {
            if( la.d_type == Tok_Comma ) {
                expect(Tok_Comma, false, "MetaActuals");
            }
            Expression* e = ConstExpression(0);
            if( e ) {
                if( !ev->evaluate(e) )
                    errorEv();
                v = ev->pop();
            } else
                v = Value();
            import.metaActuals << v;
            Expression::deleteAllExpressions();
        }
        expect(Tok_Rpar, false, "MetaActuals");
    }

    if( imp )
    {
        Declaration* mod = imp->loadModule(import);
        if( mod && !mod->invalid )
        {
            // loadModule returns the module decl; we just need the list of module elements:
            mod->hasSubs = true; // the module is used by at least this one
            importDecl->link = mod->link;
            import.resolved = mod;
            ModuleData md = mod->data.value<ModuleData>();
            out->addImport(md.fullName, localName.toRowCol());

            if( md.langLevel > ev->langLevel )
                error(localName, QString("cannot import a module with a higher language level (this: %1, imported: %2)").
                      arg(ev->langLevel).arg(md.langLevel));

#if 0
            if(hasAlias)
                markRef(mod, path.last().toRowCol());
#else
            // Take care that each import of a module is visible in the xref even if there is no alias
            Symbol* sym = markRef(mod, path.last().toRowCol());
            if(sym && !hasAlias)
            {
                sym->len = 0;
                importDecl->anonymous = true;
            }
#endif
        }else
            error(localName, QString("error importing module '%1'").arg(import.path.join('/').constData()));
    }else
        out->addImport(Token::getSymbol(import.path.join('$')), localName.toRowCol());

    if( !doublette )
        importDecl->data = QVariant::fromValue(import);
}

bool Parser2::isUnique( const MetaParamList& l, const Declaration* m)
{
    foreach( const Declaration* tmp, l )
    {
        if( tmp->name.constData() == m->name.constData() )
            return false;
    }
    return true;
}

MetaParamList Parser2::MetaParams() {
	expect(Tok_Lpar, false, "MetaParams");
    MetaParamList res;
    bool isType = true;
    res << MetaSection(isType);
    while( la.d_type == Tok_Semi || FIRST_MetaSection(la.d_type) ) {
        if( la.d_type == Tok_Semi ) {
            expect(Tok_Semi, false, "MetaParams");
		}
        res << MetaSection(isType);
	}
	expect(Tok_Rpar, false, "MetaParams");
    return res;
}

MetaParamList Parser2::MetaSection(bool& isType) {
    if( la.d_type == Tok_CONST )
    {
        expect(Tok_CONST, true, "MetaSection");
        isType = false;
    }else if( la.d_type == Tok_TYPE )
    {
        expect(Tok_TYPE, true, "MetaSection");
        isType = true;
    }

    MetaParamList res;

    expect(Tok_ident, false, "MetaSection");

    Declaration* decl = addDecl(cur, 0, isType ? Declaration::TypeDecl : Declaration::ConstDecl);
    decl->generic = true;
    res << decl;

    while( ( ( peek(1).d_type == Tok_Comma && peek(2).d_type == Tok_ident ) || peek(1).d_type == Tok_ident )  ) {
        if( la.d_type == Tok_Comma ) {
            expect(Tok_Comma, false, "MetaSection");
        }
        expect(Tok_ident, false, "MetaSection");

        Declaration* decl = addDecl(cur, 0, isType ? Declaration::TypeDecl : Declaration::ConstDecl);
        decl->generic = true;
        res << decl;
    }
    Type* t = 0;
    if( la.d_type == Tok_Colon ) {
        expect(Tok_Colon, false, "MetaSection");
        t = NamedType();
    }

    for( int i = 0; i < res.size(); i++ )
    {
        if( t )
            res[i]->setType(t);
        else
        {
            // don't share the generic type between the section items because it's not
            // a variable declaration, but a type declaration
            Type* t = new Type();
            t->kind = Type::Generic;
            t->ownstype = true;
            t->pos = res[i]->pos;
            t->decl = res[i];
            res[i]->setType(t);
        }
    }

    return res;
}

Xref Parser2::takeXref()
{
    Xref res;
    if( first == 0 )
        return res;
    res.uses = xref;
    res.syms = first;
    res.subs = subs;
    xref.clear();
    subs.clear();
    first = last = new Symbol();
    return res;
}

Type* Parser2::InterfaceType() {
    expect(Tok_INTERFACE, false, "InterfaceType");
    Type* rec = new Type();
    rec->pos = cur.toRowCol();
    rec->kind = Type::Interface;
    typeStack.push_back(rec);
    mdl->openScope(0);
    rec->owned = true; // the self params refer to the interface...
    while( FIRST_InterfaceProc(la.d_type) )
        InterfaceProc(rec);
    rec->owned = false; // ...but don't own it
    expect(Tok_END, false, "InterfaceType");
    rec->subs = toList(mdl->closeScope(true));
    typeStack.pop_back();
    return rec;
}

void Parser2::InterfaceProc(Type* t) {
    if( FIRST_procedure(la.d_type) ) {
        procedure();
    }
    const IdentDef id = identdef();
    Declaration* d = addDecl(id, Declaration::Procedure);

    mdl->openScope(d);

    Declaration* param = mdl->addDecl(self);
    param->kind = Declaration::ParamDecl;
    param->typebound = true;
    d->typebound = true;
    param->setType(t);

    if( FIRST_FormalParameters(la.d_type) ) {
        d->setType(FormalParameters());
    }
    if( la.d_type == Tok_Semi ) {
        expect(Tok_Semi, false, "InterfaceProc");
    }
    mdl->closeScope();
}

void Parser2::WhereDecls() {
    expect(Tok_WHERE, false, "WhereDecls");
    while( FIRST_WhereDeclaration(la.d_type) ) {
        WhereDeclaration();
        if( la.d_type == Tok_Semi ) {
            expect(Tok_Semi, false, "WhereDecls");
        }
    }
}

void Parser2::WhereDeclaration() {

    ModuleData md = thisMod->data.value<ModuleData>();
    if( md.metaParams.isEmpty() )
        error(cur, "WHERE clauses only supported in generic modules");

    expect(Tok_ident, false, "WhereDeclaration");
    Token name = cur;

    Declaration* d = mdl->findDecl(name.d_val);
    if( d == 0 )
    {
        error(name, QString("declaration not found '%1'").arg(name.d_val.constData()) );
        return;
    }
    markRef(d, name.toRowCol());

    expect(Tok_Colon, false, "WhereDeclaration");
    Type* t = type();

    if( md.metaActuals.isEmpty() )
    {
        if( !d->generic )
        {
            error(name, QString("name is not a generic parameter '%1'").arg(name.d_val.constData()) );
            if( t && !t->owned )
                delete t;
            return;
        }
        if( d->getType() && d->getType()->kind != Type::Generic )
        {
            error(name, "only one WHERE clause per generic parameter supported" );
            if( t && !t->owned )
                delete t;
            return;
        }
        replaceAll(d->getType(), t);
        out->addType(d->name,d->pos,false,ev->toQuali(t), Mil::EmiTypes::Alias);
    }else
    {
        if( !assigCompat( t, d->getType(), name.toRowCol() ) && !satisfiesIntf(t, d->getType(), name.toRowCol()) )
        {
            // assigCompat( t, d->getType(), name.toRowCol() ); // TEST
            error(importer, QString("the meta actual is not compatible with the WHERE clause of the meta param '%1'").
                  arg(d->name.constData()));
        }
    }

}

bool Parser2::satisfiesIntf(Type *lhs, Type *rhs, const RowCol& pos)
{
    if( lhs == 0 || rhs == 0 )
        return false;
    if( lhs->kind == Type::Pointer )
        lhs = lhs->getType();
    if( rhs->kind == Type::Pointer )
        rhs = rhs->getType();
    if( lhs->kind != Type::Interface )
        return false;
    if( rhs->kind != Type::Record && rhs->kind != Type::Object && rhs->kind != Type::Interface )
        return false;
    foreach( Declaration* proc, lhs->subs )
    {
        Q_ASSERT( proc->kind == Declaration::Procedure );
        Declaration* imp = rhs->findMember(proc->name);
        if( imp == 0 || imp->kind != Declaration::Procedure )
        {
            error(pos, QString("interface not satisfied because of missing method '%1'").arg(proc->name.constData()));
            return false;
        }else if( !matchFormals(proc->getParams(false), imp->getParams(false)) || !matchResultType(proc->getType(), imp->getType()) )
        {
            error(pos, QString("interface not satisfied because method '%1' has incompatible signature").arg(proc->name.constData()));
            return false;
        }
    }
    return true;
}

void Parser2::ModuleAttributes()
{
    expect(Tok_Lbrack, false, "ModuleAttributes");
    QByteArray name = Attribute();
    QSet<QByteArray> test;
    test << name;
    while( la.d_type == Tok_Comma || la.d_type == Tok_ident ) {
        if( la.d_type == Tok_Comma ) {
            expect(Tok_Comma, false, "ModuleAttributes");
        }
        const Token t = la;
        name = Attribute();
        if( test.contains(name) )
            error(t, "dupplicate attribute" );
        test << name;
    }
    expect(Tok_Rbrack, false, "ModuleAttributes");
    if( hasExceptionsAttribute && ev->langLevel < 3 )
        error(cur, "the Exceptions attribute requires language level 3 or higher");
    Expression::deleteAllExpressions();
}

QByteArray Parser2::Attribute()
{
    const Token t = la;
    expect(Tok_ident, false, "Attribute");
    const QByteArray name = cur.d_val.toLower();
    Value v;
    if( la.d_type == Tok_Eq ) {
        expect(Tok_Eq, false, "Attribute");
        const Token t = la;
        Expression* e = ConstExpression(0);
        if( e == 0 )
            return name;
        ev->bindUniInt(e, true);
        if( !ev->evaluate(e) )
        {
            errorEv();
            return name;
        }
        v = ev->pop();
    }
    if( name == "standard" || name == "level" )
    {
        if( v.type == 0 || !v.type->isInteger() || v.val.toInt() < 0 || v.val.toInt() > 5 )
        {
            error(t, "expecting a level number 0..5");
            return name;
        }else
            ev->langLevel = v.val.toInt();
    } else if( name == "exceptions" )
    {
        hasExceptionsAttribute = true;
        if( v.type == 0 )
            haveExceptions = true;
        else if( !v.type->isBoolean() )
            error(t, "expecting a boolean value");
        else
            haveExceptions = v.val.toBool();
    } else if( name == "visibility" )
    {
        if( v.type == 0 || v.type->kind != Type::StrLit )
        {
            error(t, "expecting a string literal");
            return name;
        }else
        {
            const QByteArray str = v.val.toByteArray().left(1);
            if( str == "*" )
                defaultVisi = Node::ReadWrite;
            else if( str == "-" )
                defaultVisi = Node::ReadOnly;
            else if( str == "~" )
                defaultVisi = Node::Private;
            else
            {
                error(t, "expecting '*', '-' or '~'");
                return name;
            }
        }
    }else
        error(t, "unknown attribute");
    return name;
}

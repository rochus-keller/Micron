#ifndef __MIC_PARSER2__
#define __MIC_PARSER2__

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

#include <Micron/MicToken.h>
#include <Micron/MicAst.h>
#include <QList>
#include <QHash>
#include <QSet>

namespace Mil {
class Emitter;
}

namespace Mic {
    class Evaluator;
    class Interpreter;

    class Scanner2 {
	public:
		virtual Token next() = 0;
		virtual Token peek(int offset) = 0;
        virtual QString source() const = 0;
	};

    class Parser2 {
	public:
        Parser2(AstModel* m, Scanner2* s, Mil::Emitter* out, Importer* = 0, bool xref = false);
        ~Parser2();

        void RunParser( const Import& import = Import());
        Declaration* takeModule(); // get module declaration and take ownership (otherwise deleted by parser)
        const Declaration* getModule() const { return thisMod; }
        void setInterpreter(Interpreter* runner);
        void setConfig(const QHash<QByteArray,QByteArray>* config);
        struct Error {
		    QString msg;
		    int row, col;
		    QString path;
		    Error( const QString& m, int r, int c, const QString& p):msg(m),row(r),col(c),path(p){}
            Error( const QString& m, const Token& t):msg(m),row(t.d_lineNr),col(t.d_colNr),path(t.d_sourcePath){}
		};
		QList<Error> errors;

        Xref takeXref();

        bool assigCompat(Type* lhs, Type* rhs, const RowCol &pos);
    protected:
        Expression* number();
        Expression* integer();

        typedef QPair<Token,Token> Quali;
        Quali qualident();
        struct IdentDef {
            Token name;
            quint8 visi; // Ast::Node::Visibility
            bool isValid() const { return name.d_type == Tok_ident; }
        };
        IdentDef identdef();
		void ConstDeclaration();
        Expression* ConstExpression(Type* hint);
		void TypeDeclaration();
        Type* type(bool needsHelperDecl = true);
        Type* NamedType(Quali* = 0, bool allowUnresovedLocal = false);
        Type* ArrayType();
        void length(quint32& len);
        Type* RecordType();
        Type* ObjectType();
        bool inline_();
        void VariantPart();
        void Variant();
        void FixedPart();
        void FieldList();
        typedef QList<IdentDef> IdentDefList;
        IdentDefList IdentList();
        Type* PointerType();
        Type* enumeration();
        DeclList constEnum();
		void VariableDeclaration();
        Expression* designator(bool lvalue);
        Expression* expression(Type* hint, bool lvalue = false);
        quint8 relation();
        Expression* SimpleExpression(Type* hint, bool lvalue = false);
        quint8 AddOperator();
        Expression* term(Type* hint, bool lvalue = false);
        quint8 MulOperator();
        Expression* literal(Type* hint);
        Expression* constructor(Type* hint);
        enum { FirstComponent, Named, Anonymous };
        Expression* component(Type* constrType, int& index);
        Expression* factor(Type* hint, bool lvalue = false);
        Expression* variableOrFunctionCall(bool lvalue = false);
        Expression* element();
		void statement();
        void assignmentOrProcedureCall();
		void StatementSequence();
		void gotoLabel();
		void GotoStatement();
		void IfStatement();
		void CaseStatement();
        typedef QSet<qint64> CaseLabels;
        void Case(Type* t, CaseLabels& ll);
        void CaseLabelList(Type* t, CaseLabels&);
        void LabelRange(Type* t,CaseLabels&);
        void TypeCase(Expression*);
        qint64 label(Type* t);
		void WhileStatement();
		void RepeatStatement();
		void ForStatement();
		void LoopStatement();
		void ExitStatement();
		void procedure();
        Type* ProcedureType();
		void ProcedureDeclaration();
        struct NameAndType{
            Token id;
            Type* t;
            Token tn;
            NameAndType():t(0){}
        };
        NameAndType Receiver();
        NameAndType Receiver2();
        void block(bool moduleBody = false);
		void DeclarationSequence();
		void ReturnStatement();
        Type* FormalParameters();
        Type* ReturnType();
		void FPSection();
        Type* FormalType();
        void module(const Import &import);
		void ImportList();
		void import();
        Type *InterfaceType();
        void InterfaceProc(Type *t);
        void WhereDecls();
        void WhereDeclaration();
        bool satisfiesIntf(Type* lhs, Type* rhs, const RowCol &pos);
        void ModuleAttributes();
        QByteArray Attribute();

        static bool isUnique(const MetaParamList&, const Declaration*);
        MetaParamList MetaParams();
        MetaParamList MetaSection(bool& isType);

    protected:
        void next();
        Token peek(int off);
        void invalid(const char* what);
        bool expect(int tt, bool pkw, const char* where);
        void errorEv();
        void error( const Token&, const QString& msg);
        bool error( int row, int col, const QString& msg );
        void error( const RowCol&, const QString& msg );
        Declaration* findDecl(const Token& id );
        bool assigCompat(Type* lhs, Declaration* rhs, const RowCol &pos);
        bool assigCompat(Type* lhs, Expression *rhs, const RowCol &pos);
        bool paramCompat(Declaration* lhs, Expression *rhs);
        bool matchFormals(const QList<Declaration*>& a, const QList<Declaration*>& b) const;
        bool matchResultType(Type* lhs, Type* rhs) const;
        bool sameType(Type* lhs, Type* rhs) const;
        bool equalTypes(Type* lhs, Type* rhs) const;
        bool comparablePointers(Type* lhs, Type* rhs);
        void ForwardDeclaration();
        Expression* maybeQualident(Symbol **s);
        Declaration* resolveQualident(Quali* = 0, bool allowUnresovedLocal = false);
        static DeclList toList(Declaration*);
        Declaration* addDecl(const Token& id, quint8 visi, Declaration::Kind mode, bool* doublette = 0, bool mark = true);
        Declaration* addDecl(const IdentDef& id, Declaration::Kind mode, bool* doublette = 0, bool mark = true);
        void resolveDeferreds(bool reportError = false);
        void resolveDeferred(int i, bool reportError = false);
        void checkForwards();
        Expression* toExpr(Declaration* d, const RowCol&);
        void emitType(Type*);
        Declaration* addHelper(Type*);
        Type* addHelperType(Type::Kind kind, int len, Type* base, const RowCol pos);
        static bool viaVolatile(Expression* e);
        Type* addHelperType(Type*);
        Type* searchType(Type::Kind kind, int len, Type *base);
        Declaration* addTemp(Type*, const RowCol &pos);
        typedef QList<QPair<Token,Value> > Args;
        void openArrayError(const Token&, Type*);
        void invalidTypeError(const Token&, Type*);
        void prepareParam(const DeclList& formals, const ExpList& actuals);
        bool checkArithOp(Expression*);
        bool checkUnaryOp(Expression*);
        bool checkRelOp(Expression*);
        void beginFinallyEnd(bool finally, const RowCol &pos);
        Declaration* ProcedureHeader(bool inForward, QByteArray *, Declaration** forwardDecl = 0);
        Mil::Emitter& line(const RowCol&);
        Mil::Emitter& line(const Token&);
        Symbol *markDecl(Declaration* d);
        Symbol* markRef(Declaration* d, const RowCol& pos, quint8 what = 0);
        void checkPointerResolved(Type*);
        void replaceAll(Type* what, Type* by);
        void replaceAll(Declaration*,Type* what, Type* by);
        void replaceAllInInstance(Declaration* import, Type* what, Type* by, QSet<Declaration*>& visited);
        Expression* createSelector(Declaration* field, Expression* prev, bool needsLvalue, const RowCol& pos, bool mark);
        Type* getGuardedType(Declaration* d);

    private:
        AstModel* mdl;
        Mil::Emitter* out;
        Evaluator* ev;
        Importer* imp;
		Token cur;
		Token la;
        Scanner2* scanner;
        Declaration* thisMod, *thisDecl;
        QList<Type*> typeStack; // TODO: likely not used
        typedef QList<QPair<Type*,Token> > DeferredLevel; // module level (including begin), then one more for each proc and nesting
        QList<DeferredLevel> deferred;
        QList<RowCol> loopStack;
        typedef QList<RowCol> Depth;
        Depth blockDepth; // stack of RowCol, top is current StatSeq

        bool inFinally;
        quint8 defaultVisi;
        bool haveExceptions;
        bool hasExceptionsAttribute;

        struct Label {
            Depth depth;
            Token tok;
            bool used;
            Label(const Depth& d, const Token& t):depth(d),tok(t),used(false) {}
        };
        typedef QHash<const char*,Label> Labels;
        Labels labels;
        typedef QList<QPair<Depth,Token> > Gotos;
        Gotos gotos;
        QByteArray self;
        Symbol* first;
        Symbol* last;
        QHash<Declaration*,SymList> xref;
        QHash<Declaration*,DeclList> subs;
        QList< QPair<Declaration*, Type*> > typeOverrides;
        DeclList forwards;
        QList<Type*> allTypes;
        Token importer;
    };
}

#endif // include

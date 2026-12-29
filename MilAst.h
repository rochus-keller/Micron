#ifndef MILAST_H
#define MILAST_H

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


#include <QByteArray>
#include <Micron/MicRowCol.h>
#include <Micron/MilOps.h>
#include <QVariant>

namespace Mil
{
    class Type;
    class Declaration;

    class Node
    {
    public:
        Node(quint8 m):
    #ifndef _DEBUG
            kind(0),
    #endif
            meta(m),anonymous(false),objectInit(false),typebound(false),
            ownstype(false),inline_(false),invar(false),extern_(false),forward(false),validated(false),generic(0),hasErrors(0),hasExit(0),
            type(0),public_(0),entryPoint(0),owned(0),nobody(0),pointerInit(0),override_(0),translated(0),foreign_(0),subsborrowed(0),volatile_(0) {}
        virtual ~Node();

        enum Meta { Inval, T, D, E, S };

#ifndef _DEBUG
        uint kind : 8;
#endif
        uint meta : 3;

        uint typebound : 1; // Type, Declaration
        uint ownstype : 1; // all
        uint public_ : 1; // Declaration
        uint anonymous : 1; // Type, Field
        uint generic : 1;
        uint subsborrowed : 1; // Type

        // Type
        uint objectInit : 1; // this or enclosed type need object initialization (set vtbl pointer)
        uint pointerInit : 1; // this or enclosed type need pointer nulling (to make the GC happy)
        uint owned : 1;
        uint volatile_ : 1; // Pointer: pointer to volatile

        // Declaration:
        // TODO instead of separate bits:
        //    enum Mode {NA, Inline, Invar, Extern, Foreign, Forward };
        //    uint mode : 3;
        uint inline_ : 1;
        uint invar : 1;
        uint extern_ : 1; // proc extern name (if present) is in val; for module, marks a prebuilt
        uint foreign_ : 1;
        uint nobody : 1;
        uint forward : 1;
        uint override_ : 1;
        uint validated : 1;
        uint translated : 1; // module
        uint entryPoint : 1; // procedure: begin$; module: top entry
        uint hasErrors : 1; // module

        // statement
        uint hasExit : 1;
        // 32 bits

        Mic::RowCol pos; // Declaration, Expression

        void setType(Type*t);
        Type* getType() const { return type; }

    protected:
        Type* type;
    };

    typedef QPair<QByteArray,QByteArray> Quali;

    class Type : public Node
    {
    public:
        enum Kind {
            Undefined,
            Any,
            StringLit,
            ByteArrayLit,
            NIL, DBLNIL,
            BOOL,
            CHAR,
            INT8, INT16, INT32, INT64,
            UINT8, UINT16, UINT32, UINT64,
            FLOAT32, FLOAT64,
            INTPTR, DBLINTPTR,
            MaxBasicType,
            Pointer, Proc, Array, Struct, Union, Object, Interface, NameRef, Generic
        };
#ifdef _DEBUG
        Kind kind;
#endif
        union {
            quint32 bytesize;
            quint32 len; // array length
            Quali* quali; // NameRef
        };
        // type: array/pointer base type, return type
        QList<Declaration*> subs; // list of record fields or enum elements, or params for proc type, owned
        Declaration* decl;

        Type():Node(T),quali(0),decl(0){}
        ~Type();

        bool isInteger() const { return kind >= INT8 && kind <= UINT64; }
        bool isUnsigned() const { return kind >= UINT8 && kind <= UINT64; }
        bool isInt64() const { return kind == UINT64 || kind == INT64; }
        bool isInt32() const { return kind == UINT32 || kind == INT32; }
        bool isFloat() const { return kind == FLOAT32 || kind == FLOAT64; }
        bool isPointer() const { return kind == INTPTR || kind == NIL || kind == Pointer; }
        bool isSUO() const { return kind == Struct || kind == Union || kind == Object; }
        bool isSO() const { return kind == Struct || kind == Object; }
        bool isSOA() const { return isSO() || (kind == Array && len); }
        bool isA() const { return kind == Array && len; }
        bool isSUOA() const { return isSUO() || (kind == Array && len); }
        bool isInt32OnStack() const;
        bool isFuncOnStack() const;
        bool isMethOnStack() const;
        Declaration* findSubByName(const QByteArray& name, bool recursive = true) const;
        int numOfNonFwdNonOverrideProcs() const;
        Type* getBaseObject() const;
        QList<Declaration*> getMethodTable(bool recursive = true) const;
        QList<Declaration*> getFieldList(bool recursive) const;
        Type* deref() const;
        bool isPtrToArray() const;
        bool isPtrToFixArray() const;
        bool isPtrToOpenArray() const;
        bool isPtrToOpenCharArray() const;
        quint32 getByteSize(quint8 pointerWidth) const;
        quint32 getAlignment(quint8 pointerWidth) const;
        static bool isA(Type* sub, Type* super);
        Quali toQuali() const;
    };

    struct Constant;
    class Statement;
    class Expression;

    struct ToDelete
    {
        ToDelete* next;
        Expression* arg;
        ToDelete(Expression* e = 0):next(0),arg(e){}
        ~ToDelete();
        void append(ToDelete*);
    };

    struct ModuleData
    {
        QString source, path;
        ToDelete* toDelete;
        Mic::RowCol end;
        QByteArrayList metaParamNames;

        ModuleData():toDelete(0){}
        ~ModuleData();
    };

    struct ProcedureData
    {
        ProcedureData():finally(0),slot(0),externalId(0) {}
        ~ProcedureData();

        quint32 slot;
        Statement* finally; // optionally, owned
        Mic::RowCol end;
        Constant* externalId; // original name in the external C library, as string (S)| unsigned (I)|const ref (R)
    };

    struct ForeignSym
    {
        enum Kind {
            Default, // no explicit externalId: use the usual MIL naming convention (like extern)
            Named,   // explicit C linker name
            Address  // explicit absolute address
        } kind;
        QByteArray name; // valid when kind == Named
        quint64 address; // valid when kind == Address
        ForeignSym():kind(Default),address(0) {}
    };

    class Declaration : public Node
    {
    public:
        enum Kind { NoMode, Module, TypeDecl, ConstDecl, Import, Importer,
                    Field, VarDecl, LocalDecl, ParamDecl,
                    Procedure, Placeholder,
                    Max };
#ifdef _DEBUG
        Kind kind;
#endif
        Declaration* next; // list of all declarations in outer scope
        Declaration* subs; // member list
        Declaration* outer; // the owning declaration to reconstruct the qualident
        Statement* body;
        QByteArray name;
        union {
            Constant* c; // ConstDecl, owned
            struct {
                uint bw : 8; // Field bitwidth
                uint off : 24; // Field offset in bytes
            } f;
            int off;  // LocalDecl & ParamDecl offset in bytes
            Declaration* forwardTo; // Procedure: if forward==true or Placeholder, not owned
            ProcedureData* pd; // Procedure: if forward==false, optionally, owned
            Declaration* imported; // Import, Importer, not owned
            ModuleData* md; // Module
        };
        // QVariant data; // value for Const, path for Import, name for Extern
        Declaration():Node(D),next(0),subs(0),outer(0),c(0),body(0){
#ifdef _DEBUG
            kind = NoMode;
#endif
        }
        ~Declaration();
        void appendSub(Declaration*);
        Declaration* findSubByName(const QByteArray&) const;
        QList<Declaration*> getParams(bool includeSelf = true) const;
        QList<Declaration*> getLocals() const;
        QList<Declaration*> getVars() const;
        int indexOf(Declaration*) const;
        static void append(Declaration* list, Declaration* next);
        QByteArray toPath() const;
        Quali toQuali() const;
        Declaration* forwardToProc() const;
        Declaration* getModule() const;
        Declaration* findInitProc() const;
        ProcedureData* getPd();
        Type* getReceiver() const;
        ForeignSym foreignSym() const; // resolve a foreign procedure's externalId (name/address)
    };
    typedef QList<Declaration*> DeclList;

    struct Component
    {
        QByteArray name; // optional: field name or explicit element index
        Constant* c;

        Component():c(0){}
        ~Component();
    };

    struct ComponentList
    {
        Type* type; // optional type, owned
        QList<Component> c; // owned

        ComponentList():type(0) {}
        ~ComponentList();
    };

    struct ByteString
    {
        quint32 len;
        unsigned char* b; // hexstring

        ByteString():len(0),b(0){}
        ByteString(const QByteArray&);
        ~ByteString();
    };

    struct Constant
    {
        enum Kind { Invalid, D, I, P, S, B, R, C } kind;
        union {
            double d;
            qint64 i;
            quint64 p; // pointer literal
            char* s;    // string
            ByteString* b; // hexstring
            Declaration* r; // reference to const decl
            ComponentList* c;
        };
        Constant():kind(Invalid) {}
        ~Constant();
        static quint64 toUnsigned(const QByteArray& str);
    };

    class Expression : public Node
    {
    public:
        enum Kind { Argument = IL_NUM_OF_OPS,  };
#ifdef _DEBUG
        IL_op kind;
#endif
        // Kind corresponds to the TokenType
        Expression* next;
        Expression* lhs; // not owned
        Expression* rhs; // not onwned but for Argument
        union {
            Expression* e; // IIF, THEN, ELSE owned
            Declaration* d; // not owned, CALL, CALLI, CALLVI, CALLVIRT, CASTPTR, INITOBJ, ISINST, LDELEM, LDELEMA, LDFLD
                            //    LDFLDA, LDIND, LDPROC, LDMETH, LDVAR, LDVARA, NEWARR, NEWVLA, NEWOBJ, SIZEOF, PTROFF
            quint32 id;
            qint64 i;
            double f;
            Constant* c; // owned
        };

        Expression():Node(E), next(0), i(0), lhs(0), rhs(0) {}
        ~Expression();
        void append(Expression*);
        bool hasE() const;
    };

    class Statement : public Node
    {
    public:
        enum Kind { ExprStat = IL_NUM_OF_OPS,  };
#ifdef _DEBUG
        IL_op kind;
#endif
        // Kind corresponds to the TokenType
        Statement* next;
        Statement* body;
        Expression* args;

        union {
            Expression* e; // owned
            Declaration* d; // not owned
            const char* name;
            qint64 i;
            double f;
            quint32 id;
        };

        Statement():Node(S),next(0), body(0), e(0), args(0) {}
        ~Statement();
        void append(Statement*);
        bool hasE() const;
    };

    typedef QList<Expression*> MetaActualList;

    struct Import {
        QByteArray moduleName;
        MetaActualList metaActuals;
    };

    class Importer {
    public:
        virtual Declaration* loadModule( const Import& imp ) = 0;
    };

    class AstModel
    {
    public:
        AstModel();
        ~AstModel();

        void clear();

        Declaration* findModuleByName( const QByteArray& ) const;
        bool addModule(Declaration*);
        const Declaration* getGlobals() const { return &globals; }
        const DeclList& getModules() const { return modules; }
        DeclList getModulesInDependencyOrder();
        DeclList getRootModules() const;
        Type* getBasicType(quint8) const;
        Declaration* resolve(const Quali&) const;

        static inline int align(int off, int alignment )
        {
            // Round up `off` to the nearest multiple of `alignment`. For instance,
            // align(5, 8) returns 8 and align(11, 8) returns 16.
            if( alignment == 0 )
                return 0;
            return (off + alignment - 1) / alignment * alignment;
        }
        static inline int padding(int off, int alignment)
        {
            // https://en.wikipedia.org/wiki/Data_structure_alignment#Computing_padding
            if( alignment == 0 )
                return 0;
            return (alignment - (off % alignment)) % alignment;
        }
        void calcMemoryLayouts(quint8 pointerWidth, quint8 stackAlignment,
                               quint8 firstParamOffset = 0);
        void calcProcLayout(Declaration* proc, quint8 pointerWidth, quint8 stackAlignment,
                            QString* error = 0);
        quint32 getVarMemSize() const { return varOff; }

        struct BitFieldUnit
        {
            int start, len, bits, bytelen;
        };
        static BitFieldUnit collectBitFields(const DeclList& fields, int start, quint8 pointerWidth);

        void pushImporter(Declaration* module);
        void popImporter(Declaration* module);

    protected:
        void calcMemoryLayoutOf(Declaration* module, DeclList &done, quint8 pointerWidth,
                                quint8 stackAlignment, quint8 firstParamOffset);
        void calcParamsLocalsLayout(Declaration* proc, quint8 pointerWidth,
                                    quint8 stackAlignment, quint8 firstParamOffset);
        void reportIfSize0(Declaration* var, int size);

    private:
        DeclList modules;
        Declaration globals;
        Type* basicTypes[Type::MaxBasicType];
        quint32 varOff;
        DeclList importer;
    };
}

Q_DECLARE_METATYPE(Mil::Expression*)

#endif // MILAST_H

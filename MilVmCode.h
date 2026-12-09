#ifndef MILVMCODE_H
#define MILVMCODE_H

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

#include <Micron/MilAst.h>
#include <QSet>

class QTextStream;

namespace Mil
{
namespace Vm
{
enum OpArgCode {
    NoOpArgs,
    OffArg,
    SizeArg,
    IntArg,
    FloatArg,
    StrArg,
    ByteArrayArg,
    ProcArg,
    JumpArg,
    VtableArg,
    OffSizeArgs,
    RegWidthArg
};

enum LL_op
{
    LL_invalid,

#define OPDEF(op, x) LL_##op
#include "MilVmOps.h"
#undef OPDEF

    LL_NUM_OF_OPS
};

struct Operation
{
    uint val : 22;
    uint minus : 1;
    uint op : 9;
    Operation(LL_op op = LL_invalid, quint32 val = 0, bool minus = false):val(val),minus(minus),op(op){}
};

struct Template
{
    Type* type;
    std::vector<char> mem; // preinitialized memory for type
    Template():type(0){}
};

struct Procedure
{
    std::vector<Operation> ops; // std::vector because QVector.detach() is very expensive
    Declaration* decl;
    uint beginGuard : 1;
    uint external : 1;
    uint id: 30;
    quint32 localsSize;
    quint32 argsSize, returnSize;
    int finallyPc;
    quint32 unwindOffset, exceptionOffset;
    int finallyRecordOffset, pcallRecordOffset;
    std::vector<std::pair<int,Template> > locals;
    Procedure():decl(0),beginGuard(0), external(0), id(0),
        localsSize(0),argsSize(0),returnSize(0),finallyPc(-1),unwindOffset(0),exceptionOffset(0),
        finallyRecordOffset(-1),pcallRecordOffset(-1),ops(0){}
};

struct Vtable
{
    Vtable* parent;
    Type* type;
    std::vector<Procedure*> methods;
};

struct Interface
{
    Type* type;
    QList<QPair<Type*, quint32> > mappings; // record/object -> vtable index
    Interface(Type* t):type(t) {}
    int find(Type* t) const
    {
        for(int i = 0; i < mappings.size(); i++ )
            if( mappings[i].first == t )
                return i;
        return -1;
    }
    // NOTE:
    // instead of explicit vtables for each class/interface combination, we could use the same approach as
    // in TinyGo, where the interface reference only contains a type symbol instead of a pointer to a vtable
    // and the compiler generates switch statements based on this type symbol which selects the procedure
    // which has O(N) instead of O(1).
};

struct MethRef
{
    void* obj;
    Procedure* proc;
    MethRef(void* o = 0, Procedure* p = 0):obj(o),proc(p){}
};

class Code
{
public:
    Code(AstModel*, quint8 pointerWidth, quint8 stackAlignment);
    ~Code();

    void addExternal(const char* module, const char* name, quint32 id);
    void setGenerateLines(bool b) { generateLines = b; }

    bool compile(Declaration* procOrModule);
    bool compileProc(Declaration* proc);
    bool isModuleTranslated(Declaration* module) const { return translatedModules.contains(module); }


    qint64 getInt(quint32 n) const { return ints[n]; }
    double getDouble(quint32 n) const { return doubles[n]; }
    Procedure* getProc(quint32 n) const { return procs[n]; }
    Vtable* getVtable(quint32 n) const { return vtables[n]; }
    const char* getString(quint32 n) const { return strings[n].c_str(); }
    const std::vector<char>& getObject(quint32 n) const { return objects[n]; }
    const Template& getTemplate(quint32 n) const { return templates[n]; }
    int templateCount() const { return templates.size(); }

    int procCount() const { return procs.size(); }
    int vtableCount() const { return vtables.size(); }
    int findVtableIdx(Type* object) const
    {
        for( int i = 0; i < vtables.size(); i++ )
        {
            if( vtables[i]->type == object )
                return i;
        }
        return -1;
    }

    // find the procs implementation of proc, which can be a true proc or the begin of the module
    // in case proc points to a module
    int findProc(Declaration* proc) const
    {
        while( proc->kind == Declaration::Procedure && proc->forward )
            proc = proc->forwardTo;
        if( proc->kind == Declaration::Module )
        {
            // if proc is a module, see whether there is an explicit begin, otherwhise
            // assume that proc is the synthesized begin of the module
            Declaration* init = proc->findInitProc();
            if( init )
                proc = init;
        }
        for( int i = 0; i < procs.size(); i++ )
        {
            if( procs[i]->decl == proc )
                return i;
        }
        return -1;
    }

    inline int stackAligned(int off)
    {
        return AstModel::align(off, stackAlignment );
    }

    bool initMemory(char* mem, Type* t, bool doPointerInit );

    void registerExternals();

    bool dumpAll(QTextStream& out);
    bool dumpModule(QTextStream& out, Declaration* module);
    bool dumpProc(QTextStream& out, Declaration* proc);

    static const char* op_names[];

protected:
    bool translateModule(Declaration* m);
    void createVtables(Declaration* module);
    bool translateProcDecl(Declaration* proc);
    bool translateProcSlot(Procedure& proc);
    bool translateStat(Procedure& proc, Statement*& s);
    virtual bool translateStatSeq(Procedure& proc, Statement* s);
    virtual bool translateStatExpr(Procedure& proc, Statement* s);
    bool translateExpr(Procedure& proc, Expression* e);
    bool translateExprSeq(Procedure& proc, Expression* e);
    bool renderImportCalls(Procedure& proc, quint32 id);
    void render(char* data, quint32 off, Type* t, Constant* c);
    void render(char* data, quint32 start, ComponentList* cl );
    void handleLines(Procedure& proc,Node *n);
    Type* deref(Type* t)
    {
        if( t && t->kind == Type::NameRef )
            return deref(t->getType());
        else if( t )
            return t;
        else
            return mdl->getBasicType(Type::Undefined);
    }
    int emitOp(Procedure& proc, LL_op op, quint32 v = 0, bool minus = false )
    {
        const int res = proc.ops.size();
        proc.ops.push_back(Operation(op, v, minus));
        return res;
    }
    void inline branch_here(Procedure& proc, int pc)
    {
        Q_ASSERT(pc >= 0 && pc < proc.ops.size());
        proc.ops[pc].val = proc.ops.size() - pc - 1;
    }
    void downcopy(Vtable* vt);

    template<typename T>
    int appendUnique(std::vector<T>& vec, const T& val)
    {
          for (size_t i = 0; i < vec.size(); ++i) {
              if (vec[i] == val)
                  return i;
          }
          vec.push_back(val);
          return vec.size() - 1;
    }

    quint32 addInt(qint64 i)
    {
        return appendUnique(ints,i);
    }

    quint32 addFloat(double f)
    {
        return appendUnique(doubles, f);
    }

    quint32 addString(const char* str)
    {
        return appendUnique(strings, std::string(str));
    }

    quint32 addObject(Constant* c)
    {
        const quint32 id = objects.size();
        objects.push_back(std::vector<char>());
        std::vector<char>& obj = objects.back();
        // NOTE: obj.resize initializes new elements with 0
        if( c->kind == Constant::B )
        {
            obj.resize(c->b->len);
            memcpy( obj.data(), (const char*)c->b->b,c->b->len);
        }else
        {
            ComponentList* cl = c->c;
            Q_ASSERT( cl->type );
            obj.resize(deref(cl->type)->getByteSize(pointerWidth));
            render(obj.data(), 0, cl);
        }
        return id;
    }
    int findVtable(Type* object) const
    {
        for( int i = 0; i < vtables.size(); i++ )
        {
            if( vtables[i]->type == object )
                return i;
        }
        return -1;
    }

    Vtable* getVtable(Type* object) const
    {
        for( int i = 0; i < vtables.size(); i++ )
        {
            if( vtables[i]->type == object )
                return vtables[i];
        }
        return 0;
    }

    int findTemplate(Type* t) const
    {
        for( int i = 0; i < templates.size(); i++ )
            if( templates[i].type == t )
                return i;
        return -1;
    }

    int findIface(Type* iface) const
    {
        for( int i = 0; i < interfaces.size(); i++ )
        {
            if( interfaces[i].type == iface )
                return i;
        }
        return -1;
    }

protected:
    const quint8 pointerWidth;
    const quint8 stackAlignment;
    bool generateLines;
    quint32 lastLine;
    AstModel* mdl;

    // accessing std::vector is cheaper than QVector or QByteArray
    std::vector<std::string> strings;
    std::vector< std::vector<char> > objects;
    std::vector<double> doubles;
    std::vector<qint64> ints;
    std::vector<Procedure*> procs;
    std::vector<Vtable*> vtables;
    std::vector<Template> templates;
    std::vector<Interface> interfaces;
    QSet<Declaration*> translatedProcs;
    QSet<Declaration*> translatedModules;

    // the following are only used during compilation:
    struct Where {
        const char* name;
        int pc;
        Where(const char* name, int pc):name(name),pc(pc){}
    };
    struct Context {
        QList< QList<int> > loopStack;
        QList<Where> gotos, labels;
        Procedure* curProc;
        bool hasFinally;
        quint32 returnOffset;
        quint32 unwindOffset, exceptionOffset;

        Context():curProc(0),hasFinally(false),returnOffset(0),unwindOffset(0),exceptionOffset(0){}

        int findLabel(const char* name) const
        {
            for( int i = 0; i < labels.size(); i++ )
            {
                if( labels[i].name == name )
                    return i;
            }
            return -1;
        }
    };
    bool patchGotos(Procedure& proc, Context& ctx);
    void emitLocalLoad(Procedure& proc, Type* type, quint32 off);
    void emitLocalStore(Procedure& proc, Type* type, quint32 off);
    QList<Context> ctxStack; // because translateProc is called recursively
    QMap<const char*,QMap<const char*, int> > externals;
};
}
}

#endif // MILVMCODE_H

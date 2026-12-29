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

#include "MicProject2.h"
#include <QBuffer>
#include <QDir>
#include <QtDebug>
#include <QSettings>
#include <QCoreApplication>
#include <QSet>
#include <qdatetime.h>
#include "MicPpLexer.h"
#include "MicParser2.h"
#include "MilEmitter.h"
#include "MilLexer.h"
#include "MilParser.h"
#include "MilToken.h"
#include "MilCeeGen.h"
#include "MilCeeGen.h"
#include "MilX86Renderer.h"
#include "MilAstSerializer.h"
#include "MilInterpreter.h"
#include "MilVmOakwood.h"
#include "MilRlCode.h"
#include "MilElfReader.h"
#include "MicAstLoader.h"
#include "MilBackend.h"
#include <QBuffer>
using namespace Mic;

struct HitTest
{
    quint32 line, col;
    QList<Declaration*> scopes;
    Declaration* scopeHit;

    HitTest():scopeHit(0){}

    QVariant findHit( Declaration* module, int row, int col )
    {
        this->col = row;
        this->line = line;
        try
        {
            visitDecl(module);
        }catch( Expression* e )
        {
            Q_ASSERT( !scopes.isEmpty() );
            scopeHit = scopes.back();
            return QVariant::fromValue(e);
        }catch( Declaration* d )
        {
            Q_ASSERT( !scopes.isEmpty() );
            scopeHit = scopes.back();
            return QVariant::fromValue(d);
        }catch(...)
        {

        }
        return 0;
    }

    void test( Declaration* d )
    {
        if( line == d->pos.d_row && col >= d->pos.d_col && col <= d->pos.d_col + d->name.size() )
            throw d;
    }

    void test(Expression* e)
    {
        if( e == 0 )
            return;
        if( e->pos.d_row > line )
            return;
        Declaration* n = e->val.value<Declaration*>();
        if( n == 0 )
            return;
        if( line == e->pos.d_row && col >= e->pos.d_col && col <= e->pos.d_col + n->name.size() )
            throw e;
    }

    void visitDecl(Declaration* d)
    {
        test(d);
    }
};

class Lex2 : public Mic::Scanner2
{
public:
    QString sourcePath;
    Mic::PpLexer lex;
    Mic::Token next()
    {
        return lex.nextToken();
    }
    Mic::Token peek(int offset)
    {
        return lex.peekToken(offset);
    }
    QString source() const { return sourcePath; }
};

class Project2::MilImp : public QObject, public Mil::Importer
{
public:
    // routes MIL-level imports (for mil and mob files) back to the project
    Project2* prj;
    MilImp(Project2* prj):QObject(prj),prj(prj){}
    Mil::Declaration* loadModule( const Mil::Import& imp )
    {
        // MIL resolves imports by name in the already populated model first
        Mil::Declaration* m = prj->d_modMan.getModel().findModuleByName(imp.moduleName);
        if( m )
            return m;

        // otherwise locate and load the module into Mil::AstModel and lookup the module again afterwards
        prj->loadModule(Import::fromMilName(imp.moduleName));
        return prj->d_modMan.getModel().findModuleByName(imp.moduleName);
    }
};

Project2::Project2(QObject *parent) : QObject(parent),d_modMan(0),d_dirty(false),
    d_useBuiltInOakwood(false),d_depth(0),d_useOakwoodScreen(false)
{
    d_modMan.setMilImporter(new MilImp(this));
    d_suffixes << ".mic" << ".mil" << ".mob";
}

Project2::~Project2()
{
    clear(true, false);
}

void Project2::clear(bool all, bool reloadMic)
{
    d_mdl.clear();
    d_modules.clear();
    d_dependencyOrder.clear();
    errors.clear();
    d_subs.clear();
    d_modMan.clearModel(reloadMic); // clears the shared Mil model + link objects, reloads MIC+.mil
    foreach(File* f, d_libs)
        delete f;
    d_libs.clear();
    d_sloc = 0;
    if( all )
    {
        d_groups.clear();
        d_filePath.clear();
        d_files.clear();
        d_groups.append( FileGroup() ); // root file group
    }
}

void Project2::createNew()
{
    clear();
    d_filePath.clear();
    d_dirty = false;
    emit sigModified(d_dirty);
    emit sigRenamed();
}

bool Project2::initializeFromDir(const QDir& dir, bool recursive)
{
    clear();
    d_dirty = false;

    QStringList files = findFiles(dir, recursive);
    foreach( const QString& filePath, files )
        addFile(filePath);
    emit sigRenamed();
    return true;
}

bool Project2::initializeFromPackageList(const PackageList& pl)
{
    clear();
    d_dirty = false;
    foreach( const Package& p, pl )
    {
        foreach( const QString& path, p.d_files )
            addFile(path,p.d_path);
    }

    return true;
}

void Project2::setSuffixes(const QStringList& s)
{
    d_suffixes = s;
    touch();
}

void Project2::setMain(const Project2::ModProc& mp)
{
    d_main = mp;
    touch();
}

QString Project2::renderMain() const
{
    QString res = d_main.first;
    if( !d_main.second.isEmpty() )
        res += "." + d_main.second;
    return res;
}

void Project2::setUseBuiltInOakwood(bool on)
{
    d_useBuiltInOakwood = on;
    touch();
}

void Project2::setOakwoodScreen(bool on)
{
    d_useOakwoodScreen = on;
    touch();
}

bool Project2::addFile(const QString& filePath, const VirtualPath& package)
{
    if( d_files.contains(filePath) )
        return false;
    int pos = findPackage(package);
    if( pos == -1 )
    {
        pos = d_groups.size();
        d_groups.append( FileGroup() );
        d_groups.back().d_package = package;
    }
    FileGroup& fg = d_groups[pos];
    FileRef ref( new File() );
    fg.d_files.append(ref.data());
    ref->d_group = &fg;
    ref->d_filePath = filePath;
    ref->d_name = QFileInfo(filePath).baseName().toUtf8(); // TODO: should we parse the module name instead?
    d_files.insert(filePath,ref);
    touch();
    return true;
}

bool Project2::addPackagePath(const VirtualPath& path)
{
    int pos = findPackage(path);
    if( pos == -1 )
    {
        pos = d_groups.size();
        d_groups.append( FileGroup() );
        d_groups.back().d_package = path;
        touch();
        return true;
    }else
        return false;
}

bool Project2::removeFile(const QString& filePath)
{
    FileHash::iterator i = d_files.find(filePath);
    if( i == d_files.end() )
        return false;
    const int pos = findPackage( i.value()->d_group->d_package );
    Q_ASSERT( pos != -1 );
    d_groups[pos].d_files.removeAll(i.value().data());
    d_files.erase(i);
    touch();
    return true;
}

bool Project2::removePackagePath(const VirtualPath& path)
{
    if( path.isEmpty() )
        return false;
    int pos = findPackage(path);
    if( pos == -1 )
        return false;
    if( !d_groups[pos].d_files.isEmpty() )
        return false;
    d_groups.removeAt(pos);
    touch();
    return true;
}

const Project2::FileGroup* Project2::getRootFileGroup() const
{
    return findFileGroup(QByteArrayList());
}

const Project2::FileGroup* Project2::findFileGroup(const VirtualPath& package) const
{
    for( int i = 0; i < d_groups.size(); i++ )
    {
        if( d_groups[i].d_package == package )
            return &d_groups[i];
    }
    return 0;
}

Symbol*Project2::getSymbolsOfModule(Declaration* module) const
{
    for( int i = 0; i < d_modules.size(); i++ )
    {
        if( d_modules[i].decl == module )
            return d_modules[i].xref.syms;
    }
    return 0;
}

Symbol* Project2::findSymbolBySourcePos(const QString& file, quint32 line, quint16 col, Declaration **scopePtr) const
{
    File* f = findFile(file);
    if( f == 0 || f->d_mod == 0 )
        return 0;

    return findSymbolBySourcePos(f->d_mod,line,col, scopePtr);
}

Symbol*Project2::findSymbolBySourcePos(Declaration *module, quint32 line, quint16 col, Declaration **scopePtr) const
{
    Q_ASSERT(module && module->kind == Declaration::Module);
    const ModuleSlot* modslot = find(module);
    if( modslot == 0 || modslot->xref.syms == 0 )
        return 0;
    Symbol* s = modslot->xref.syms;
    do
    {
        if( line == s->pos.d_row && col >= s->pos.d_col && col <= s->pos.d_col + s->len )
            return s;
        s = s->next;
    }while( s && s != modslot->xref.syms );
    return 0;
}

Project2::File* Project2::findFile(const QString& file) const
{
    FileRef f = d_files.value(file);
    if( f == 0 || f->d_mod == 0 ) // || i.value().d_mod->d_hasErrors )
    {
        const ModuleSlot* ms = find(file.toLatin1());
        if( ms )
            return ms->file;
        foreach( File* lib, d_libs )
        {
            if( lib->d_filePath == file )
                return lib;
        }
    }
    return f.data();
}

Declaration *Project2::findModule(const QByteArray &name) const
{
    const ModuleSlot* ms = find(name);
    if( ms )
        return ms->decl;
    return 0;
}

Project2::UsageByMod Project2::getUsage(Declaration *n) const
{
    UsageByMod res;
    for( int i = 0; i < d_modules.size(); i++ )
    {
        const SymList& syms = d_modules[i].xref.uses.value(n);
        if( !syms.isEmpty() )
            res << qMakePair(d_modules[i].decl, syms);
    }

    return res;
}

DeclList Project2::getSubs(Declaration* d) const
{
    return d_subs.value(d);
}

QString Project2::getWorkingDir(bool resolved) const
{
    if( d_workingDir.isEmpty() )
    {
        if( !d_filePath.isEmpty() )
            return QFileInfo(d_filePath).dir().path();
        else
            return QCoreApplication::applicationDirPath();
    }
    else if( !resolved )
        return d_workingDir;
    // else
    return resolve(d_workingDir);
}

void Project2::setWorkingDir(const QString& wd)
{
    d_workingDir = wd;
    touch();
}

QString Project2::getBuildDir(bool resolved) const
{
    if( d_buildDir.isEmpty() )
    {
        if( !d_filePath.isEmpty() )
            return QFileInfo(d_filePath).dir().absoluteFilePath("build");
        else
            return QCoreApplication::applicationDirPath() + "/build";
    }
    else if( !resolved )
        return d_buildDir;
    // else
    return resolve(d_buildDir);
}

void Project2::setBuildDir(const QString& bd)
{
    d_buildDir = bd;
    touch();
}

QString Project2::getRuntimeOverride(bool resolved) const
{
    if( d_runtimeOverride.isEmpty() )
        return QString();
    else if( !resolved )
        return d_runtimeOverride;
    // else
    const QString path = resolve(d_runtimeOverride);
    return QFileInfo(d_filePath).dir().absoluteFilePath(path);
}

void Project2::setRuntimeOverride(const QString & path)
{
    d_runtimeOverride = path;
    touch();
}

void Project2::setOptions(const QByteArrayList& o)
{
    d_options = o;
    touch();
}

void Project2::setArgs(const QByteArray & a)
{
    d_args = a;
    touch();
}

static inline QByteArray escapeDot(QByteArray name)
{
    return "\"" + name + "\"";
}

quint32 Project2::getSloc() const
{
    return d_sloc;
}

bool Project2::parse()
{
    const QString runtime = getRuntimeOverride(true);
    clear(false, runtime.isEmpty());
    if( !runtime.isEmpty() )
    {
        if( !d_modMan.loadMil(runtime) )
        {
            errors << Error("Cannot load runtime override", RowCol(), runtime);
            return false;
        }
        if( !d_modMan.getModel().findModuleByName(Token::getSymbol("MIC$")) )
        {
            errors << Error("Runtime must define module MIC$", RowCol(), runtime);
            return false;
        }
    }
    QString configError;
    QHash<QByteArray,QByteArray> config;
    if( !PpLexer::parseConfig(d_options, config, configError) )
    {
        errors << Error(configError, RowCol(), d_filePath);
        return false;
    }
    d_modMan.setConfig(config);

    if( useBuiltInOakwood() )
    {
        parseLib("Args");
        parseLib("Out");
        parseLib("Files");
        parseLib("Time");
        parseLib("Math");
        parseLib("MathL");
#ifdef _MIC_HAVE_SCREEN_
        if( oakwoodScreen() )
            parseLib("Screen");
#endif
    }

    bool res = false;
    int all = 0, ok = 0;

    for( int i = 0; i < d_groups.size(); i++ )
    {
        for( int j = 0; j < d_groups[i].d_files.size(); j++ )
        {
            QFileInfo info(d_groups[i].d_files[j]->d_filePath);
            Import imp;
            imp.path = d_groups[i].d_package;
            imp.path.append(Token::getSymbol(d_groups[i].d_files[j]->d_name));
            Declaration* module = loadModule(imp); // recursively compiles all imported files
            all++;
            if( module && !module->invalid )
                ok++;
        }
    }

    return all == ok;
    emit sigReparsed();
    return res;
}

bool Project2::generateC(const QString &outDir)
{
    Mil::AstModel& model = d_modMan.getModel();
    const Mil::DeclList modules = model.getModules();
    const QSet<Mil::Declaration*> skipped = ModuleManager::modulesToSkip(modules, false, false);
    QStringList cFiles;
    bool haveScreen = false;
#ifdef _MIC_HAVE_SCREEN_
    haveScreen = true;
#endif
    copyCResources(outDir, cFiles, false, true);

    QDir dir(outDir);
    // TODO: check if files can be created and written
    foreach( Mil::Declaration* module, modules )
        module->nobody = !Mil::CeeGen::requiresBody(module);
    foreach( Mil::Declaration* module, modules )
    {
        if( skipped.contains(module) )
            continue;
        Mil::CeeGen cg(&d_modMan.getModel());
        QFile header( dir.absoluteFilePath(escapeFilename(module->name) + ".h"));
        header.open(QFile::WriteOnly);
        QFile* body = 0;
        QFile b( dir.absoluteFilePath(escapeFilename(module->name) + ".c"));
        if( !module->nobody )
        {
            b.open(QFile::WriteOnly);
            body = &b;
        }

        cg.generate(module, &header, body);
    }

    // TODO: check if getMain was set
    QFile main(dir.absoluteFilePath("main+.c"));
    main.open(QFile::WriteOnly);
    QTextStream out(&main);
    out << "// main+.c" << endl;
    out << Mil::CeeGen::genDedication() << endl << endl;

    Mil::DeclList roots = model.getRootModules();
    for( int i = roots.size() - 1; i >= 0; --i )
    {
        if( skipped.contains(roots[i]) )
            roots.removeAt(i);
    }
    foreach( Mil::Declaration* module, roots )
        out << "#include \"" <<  escapeFilename(module->name) << ".h\"" << endl;

    if( haveScreen )
        out << "#include \"Args.h\"" << endl;
    out << endl;

    out << "int main(int argc, char** argv) {" << endl;
    if( haveScreen )
        out << "    Args_setArgcArgv(argc, argv);" << endl;
    foreach( Mil::Declaration* module, roots )
        // if a module is not in "used", it is never imported and thus a root module
        out << "    " <<  module->name << "$begin$();" << endl;
    out << "    return 0;" << endl;
    out << "}" << endl;

    return true;
}


bool Project2::generateMil(const QString &outDir)
{
    const Mil::DeclList modules = d_modMan.getModel().getModules();
    const QSet<Mil::Declaration*> skipped = ModuleManager::modulesToSkip(modules, true, false);
    QSet<Mil::Declaration*> used;
    QDir dir(outDir);
    // TODO: check if files can be created and written
    foreach( Mil::Declaration* module, modules )
    {
        if( skipped.contains(module) )
            continue;
        Mil::Declaration* sub = module->subs;
        while(sub)
        {
            if( sub->kind == Mil::Declaration::Import )
            {
                Mil::Declaration* imported = sub->imported;
                if( imported && !imported->generic )
                    used.insert(imported);
            }
            sub = sub->next;
        }
        QFile body( dir.absoluteFilePath(QString::fromLatin1(module->name) + ".mil"));
        body.open(QFile::WriteOnly);
        Mil::IlAsmRenderer r(&body, d_dbg);
        Mil::AstSerializer::render(&r,module, d_dbg ? Mil::AstSerializer::RowsOnly : Mil::AstSerializer::None);
    }
    return true;
}

bool Project2::generateX86(const QString &outDir, QStringList& objFiles, bool indirectMain)
{
     QStringList res = Mil::Backend::compileX86(d_modMan.getModel(), outDir, d_dbg, indirectMain, true);
     if( res.isEmpty() )
         return false;
     objFiles = res;
     return true;
}

bool Project2::generateRV32(const QString &outDir, QStringList &objFiles, bool indirectMain)
{
    QStringList res = Mil::Backend::compileRv32(d_modMan.getModel(), outDir, d_dbg, indirectMain, true);
    if( res.isEmpty() )
        return false;
    objFiles = res;
    return true;
}

bool Project2::copyCResources(const QString &outDir, QStringList &cFiles, bool withInit, bool sdl)
{
    cFiles << writeC("runtime", "MIC+", outDir);

    if( withInit )
    {
        const QString to = QDir(outDir).absoluteFilePath("mic_init_glibc.c");
        QFile::copy(":/runtime/mic_init_glibc.c", to);
        cFiles << to;
    }

    if( useBuiltInOakwood() )
    {
        cFiles << writeC("oakwood", "Args", outDir);
        cFiles << writeC("oakwood", "Out", outDir);
        cFiles << writeC("oakwood", "Files", outDir);
        cFiles << writeC("oakwood", "Time", outDir);
        cFiles << writeC("oakwood", "Math", outDir);
        cFiles << writeC("oakwood", "MathL", outDir);
#ifdef _MIC_HAVE_SCREEN_
        if( oakwoodScreen() )
        {
            const QString what = sdl ? "ScreenSdl.c" : "ScreenXcb.c";
            const QString to = QDir(outDir).absoluteFilePath(what);
            const bool res = QFile::copy(QString(":/oakwood/%1").arg(what), to);
            cFiles << to;
        }
#endif
    }else
    {
        QFile f(QDir(outDir).absoluteFilePath("mic_args_dummy+.c"));
        f.open(QIODevice::WriteOnly);
        f.write("void Args_setArgcArgv(unsigned int c, char** v){}");
        cFiles << f.fileName();
    }
    return !cFiles.contains(QString());
}

extern "C" {
void Args_setArgcArgv(unsigned int c, char** v);
}

bool Project2::interpret(const QString& outDir)
{
    Mil::Interpreter r(&d_modMan.getModel());

    if( d_useBuiltInOakwood )
        Mil::VmOakwood::addTo(&r,d_useOakwoodScreen);

    if( !r.compile() )
        return false;

    if( !outDir.isEmpty() )
    {
        QList<Mil::Declaration*> mods = d_modMan.getModel().getModules();
        for(int i = mods.size()-1; i >= 0; i--)
        {
            // we have to dump here because when doing it in the precompile loop only the begin$ is ready
            Mil::Declaration* module = mods[i];
            QFile body( QDir(outDir).absoluteFilePath(QString::fromLatin1(module->name) + ".mll"));
            body.open(QFile::WriteOnly);
            QTextStream out(&body);
            r.dumpModule(out, module);
        }
        return true; // just write ll and return
    }

    QByteArrayList args = d_args.simplified().split(' ');
    QVector<char*> argv;
    argv.reserve(10);
    argv.append("Micron Interpreter");
    if( !args.isEmpty() )
    {
        for( int i = 0; i < args.size(); i++ )
        {
            if( !args[i].isEmpty() )
                argv.append(args[i].data());
        }
    }
    Args_setArgcArgv( argv.size(), argv.data() );

    return r.run();
}

bool Project2::generateMrl(const QString &outDir)
{
    Mil::Interpreter r(&d_modMan.getModel());

    if( d_useBuiltInOakwood )
        Mil::VmOakwood::addTo(&r, d_useOakwoodScreen);

    d_modMan.getModel().calcMemoryLayouts(sizeof(void*), 8);

    if( !r.compile() )
        return false;

    Mil::Rl::Code mrl(*r.getCode(), sizeof(void*));
    if( !mrl.compile() )
        qWarning() << "Mil::Rl::Code::compile failed";
    if( !mrl.compactAll() )
        qWarning() << "Mil::Rl::Code::compactAll failed";

    QList<Mil::Declaration*> mods = d_modMan.getModel().getModules();
    for(int i = mods.size()-1; i >= 0; i--)
    {
        Mil::Declaration* module = mods[i];
        QFile body( QDir(outDir).absoluteFilePath(QString::fromLatin1(module->name) + ".mrl"));
        body.open(QFile::WriteOnly);
        QTextStream out(&body);
        mrl.dumpModule(out, module);
    }
    return true;
}

Declaration *Project2::loadModule(const Import &imp)
{
    // toFile also finds modules with incomplete path, such as Interface instead of som.Interface
    // we must thus look for the file first, so that we can complete the Import spec if necessary
    Import lookup = imp;
    if( !imp.instance.isEmpty() )
        // an instance imported by name is only available as prebuilt, e.g. List++<hash>.mob
        lookup.path.last() = Mil::CeeGen::escapeFilename(imp.path.last() + imp.instance);
    File* file = toFile(lookup);
    if( file == 0 )
        file = findInSearchPaths(lookup);
    if( file == 0 && !imp.metaActuals.isEmpty() )
    {
        // no generic source; the instance might be available as mob
        lookup.path.last() = Mil::CeeGen::escapeFilename(imp.path.last() + Import::suffixOf(imp.metaActuals));
        file = toFile(lookup);
        if( file == 0 )
            file = findInSearchPaths(lookup);
    }
    if( file == 0 )
    {
        QString importer;
        if( imp.importer )
            importer = imp.importer->data.value<ModuleData>().source;
        errors << Error("cannot find source file of imported module", imp.importedAt, importer);
        d_modules.append(ModuleSlot(imp,0,0));
        return 0;
    }

    Import fixedImp = imp;
    if( file->d_group && !file->d_group->d_package.isEmpty() )
    {
        // Take care that the new module is in the package where it was actually found
        // So that e.g. Interface is in som.Interface, even when imported from Vector
        fixedImp.path = file->d_group->d_package;
        fixedImp.path.append(imp.path.back());
    }

    ModuleSlot* ms = find(fixedImp);
    if( ms != 0 )
        return ms->decl;

    // immediately add it so that circular module refs lead to an error
    d_modules.append(ModuleSlot(fixedImp,file,0));
    ms = &d_modules.back();

    if( !file->d_filePath.endsWith(".mic") )
    {
        // handle mil and mob files directly via ModuleManager
        ModuleManager::ProviderKind kind = ModuleManager::NotFound;
        if( file->d_filePath.endsWith(".mil") )
            kind = ModuleManager::MilSource;
        else if( file->d_filePath.endsWith(".mob") )
            kind = ModuleManager::MilObject;
        if( kind == ModuleManager::NotFound )
        {
            errors << Error("unknown/unsupported file format", imp.importedAt, file->d_filePath);
            return 0;
        }

        Declaration* res = d_modMan.loadProvider( ModuleManager::Location(kind, file->d_filePath), &d_mdl, this);
        if( res == 0 )
        {
            errors << Error(d_modMan.getError(), imp.importedAt, file->d_filePath);
            return 0;
        }
        res->invalid = false;
        d_dependencyOrder << res;
        if( fixedImp.metaActuals.isEmpty() )
            file->d_mod = res;
        ms->decl = res;
        // dump(res);
        return res;
    }

//#define _SPLITTER_ // TEST
#ifdef _SPLITTER_
    Mil::IlAstRenderer ast(&mm.getMil());
    QFile out(file->d_filePath + ".dump.mil");
    out.open(QIODevice::WriteOnly);
    Mil::IlAsmRenderer asm_(&out,false);
    Mil::RenderSplitter imr(QList<Mil::AbstractRenderer*>() << &ast << &asm_);

#else
    Mil::IlAstRenderer imr(&d_modMan.getModel());
#endif

    d_depth++;
    Lex2 lex;
    lex.sourcePath = file->d_filePath; // to keep file name if invalid
    lex.lex.setConfig(d_modMan.getConfig());
    QBuffer buf; // keep buffer here so it remains valid for the parse if needed
    if( !file->d_cache.isEmpty() )
    {
        buf.setData(file->d_cache);
        buf.open(QIODevice::ReadOnly);
        lex.lex.setStream(&buf, file->d_filePath);
    }else
        lex.lex.setStream(file->d_filePath);

    Mil::Emitter e(&imr, d_dbg ? Mil::Emitter::RowsOnly : Mil::Emitter::None);
    Mic::Parser2 p(&d_mdl,&lex, &e, this, true);
    p.setInterpreter(d_modMan.getInterpreter());
    p.setConfig(&d_modMan.getConfig());
    p.RunParser(fixedImp);
    d_sloc += lex.lex.getSloc();
    if( p.getModule() )
        qDebug() << "*** parsing" << p.getModule()->name << "depth" << d_depth << (p.getModule()->generic?"generic":""); // TEST
    else
        qDebug() << "*** parse" << file->d_name; // TEST
    Mic::Declaration* res = 0;
    bool hasErrors = false;
    if( !p.errors.isEmpty() )
    {
        foreach( const Mic::Parser2::Error& e, p.errors )
        {
            //qDebug() << e.path << e.row << e.col << e.msg;
            errors << Error(e.msg, RowCol(e.row, e.col), e.path);
        }
        hasErrors = true;
    }

    if( !imr.errors.isEmpty() )
    {
        foreach( const Mil::AbstractRenderer::Error& e, imr.errors )
            errors << Error(e.msg, RowCol(), e.where + ":" + QByteArray::number(e.pc));
        hasErrors = true;
    }

    res = p.takeModule();
    if( res )
    {
        res->invalid = hasErrors;
        d_dependencyOrder << res;
    }

    if( fixedImp.metaActuals.isEmpty() )
        file->d_mod = res; // in case of generic modules, file->d_mod points to the non-instantiated version

    if( res && imr.getModule() )
        imr.getModule()->generic = res->generic;

    ms->xref = p.takeXref();
    QHash<Declaration*,DeclList>::const_iterator i;
    for( i = ms->xref.subs.begin(); i != ms->xref.subs.end(); ++i )
        d_subs[i.key()] += i.value();

    ms->decl = res;
    // dump(res);
    d_depth--;
    return res;
}

Declaration* Project2::resolveModule(const QByteArray& milModuleName)
{    
    // a reconstructed MIL/object interface references another module by its
    // (possibly $-qualified) MIL name; make it present in any provider format
    const ModuleSlot* ms = find(milModuleName);
    if( ms != 0 )
        return ms->decl;
    return loadModule(Import::fromMilName(milModuleName));
}

bool Project2::dump(Declaration *module)
{
    QTextStream out(stdout);
    return Mic::AstModel::sourceDump(module, out);
}

QStringList Project2::findFiles(const QDir& dir, bool recursive)
{
    QStringList res;
    QStringList files;

    if( recursive )
    {
        files = dir.entryList( QDir::Dirs | QDir::NoDotAndDotDot, QDir::Name );

        foreach( const QString& f, files )
            res += findFiles( QDir( dir.absoluteFilePath(f) ), recursive );
    }

    QStringList suff = d_suffixes;
    for(int i = 0; i < suff.size(); i++ )
        suff[i] = "*" + suff[i];
    files = dir.entryList( suff, QDir::Files, QDir::Name );
    foreach( const QString& f, files )
    {
        res.append( dir.absoluteFilePath(f) );
    }
    return res;
}

void Project2::touch()
{
    if( !d_dirty )
    {
        d_dirty = true;
        emit sigModified(d_dirty);
    }
}

int Project2::findPackage(const VirtualPath& path) const
{
    int pos = -1;
    for( int i = 0; i < d_groups.size(); i++ )
    {
        if( d_groups[i].d_package == path )
        {
            pos = i;
            break;
        }
    }
    return pos;
}

Project2::ModuleSlot *Project2::find(const Import &imp)
{
    for(int i = 0; i < d_modules.size(); i++ )
    {
        if( d_modules[i].imp == imp )
            return &d_modules[i];
    }
    if( !imp.metaActuals.isEmpty() )
    {
        const QByteArray suffix = Import::suffixOf(imp.metaActuals);
        for(int i = 0; i < d_modules.size(); i++ )
        {
            const Import& other = d_modules[i].imp;
            if( other.path == imp.path && !other.metaActuals.isEmpty() &&
                    Import::suffixOf(other.metaActuals) == suffix )
                errors << Error(QString("generic instance name collision: '%1' and '%2'").arg(
                                    QString::fromUtf8(Import::canonicalOf(other.metaActuals)),
                                    QString::fromUtf8(Import::canonicalOf(imp.metaActuals))),
                                imp.importedAt, QString());
        }
    }
    return 0;
}

const Project2::ModuleSlot *Project2::find(const QByteArray & name) const
{
    for( int i = 0; i < d_modules.size(); i++ )
        if( d_modules[i].decl && d_modules[i].decl->name == name ) // TODO: search by string pointer?
            return &d_modules[i];
    return 0;
}

const Project2::ModuleSlot *Project2::find(Declaration * m) const
{
    for( int i = 0; i < d_modules.size(); i++ )
    {
        if( d_modules[i].decl == m )
            return &d_modules[i];
    }
    return 0;
}

Project2::File *Project2::toFile(const Import &imp)
{
    QByteArrayList path = imp.path;
    path.pop_back();
    const QByteArray name = imp.path.back();
    const FileGroup* fg = findFileGroup(path);
    if( fg != 0 )
    {
        for( int i = 0; i < fg->d_files.size(); i++ )
        {
            if( fg->d_files[i]->d_name == name )
                return fg->d_files[i];
        }
        if( imp.importer )
        {
            path = imp.importer->data.value<ModuleData>().path;
            path.pop_back();
            path += imp.path;
            path.pop_back();
            fg = findFileGroup(path);
            if( fg != 0 )
            {
                for( int i = 0; i < fg->d_files.size(); i++ )
                {
                    if( fg->d_files[i]->d_name == name )
                        return fg->d_files[i];
                }
            }
        }
    }
    foreach(File* f, d_libs)
    {
        if( (f->d_mod && f->d_mod->name.constData() == name.constData()) || f->d_name == name )
            return f;
    }
    return 0;
}

void Project2::setSearchPaths(const QStringList& paths)
{
    d_searchPaths = paths;
}

Project2::File* Project2::findInSearchPaths(const Import& imp)
{
    // an import which is not part of the project is looked up in the -I directories
    if( d_searchPaths.isEmpty() )
        return 0;
    static const char* const exts[] = { ".mic", ".mil", ".mob" };
    const QString rel = QString::fromUtf8(imp.path.join('/'));
    for( int k = 0; k < 3; k++ )
    {
        foreach( const QString& dir, d_searchPaths )
        {
            const QString path = QDir(dir).absoluteFilePath(rel + exts[k]);
            if( !QFile::exists(path) )
                continue;
            File* f = new File();
            f->d_filePath = path;
            f->d_name = imp.path.back();
            d_libs.append(f);
            return f;
        }
    }
    return 0;
}

void Project2::parseLib(const QString & name)
{
    Mil::RenderSplitter imr; // dummy target
    Lex2 lex;
    QString path = QString(":/oakwood/%1.mic").arg(name);
    lex.sourcePath = path; // to keep file name if invalid
    lex.lex.setConfig(d_modMan.getConfig());
    lex.lex.setStream(path);
    Mil::Emitter e(&imr, Mil::Emitter::RowsAndCols);
    Mic::Parser2 p(&d_mdl,&lex, &e, this, true);
    p.setInterpreter(d_modMan.getInterpreter());
    p.setConfig(&d_modMan.getConfig());
    p.RunParser();
    ModuleSlot ms;
    ms.decl = p.takeModule();
    ms.xref = p.takeXref();
    File* f = new File();
    f->d_filePath = path;
    f->d_mod = ms.decl;
    f->d_name = name.toUtf8();
    d_libs << f;
    ms.file = f;
    d_modules.append(ms);
}

QString Project2::writeC(const QString& where, const QString &what, const QString &out)
{
    QDir dir(out);
    const bool a = QFile::copy(QString(":/%1/%2.h").arg(where).arg(what), dir.absoluteFilePath(what+".h"));
    const QString to = dir.absoluteFilePath(what+"+.c");
    QFile::remove(to);
    const bool b = QFile::copy(QString(":/%1/%2+.c").arg(where).arg(what), to);
    return to;
    // qDebug() << what << a << b;
}

QString Project2::resolve(const QString &in) const
{
    QString res = in;
    res.replace("%PRODIR%", QFileInfo(d_filePath).absolutePath() );
    QString path;
#ifdef Q_OS_MAC
    QDir cur = QCoreApplication::applicationDirPath();
    if( cur.path().endsWith("/Contents/MacOS") )
    {
        // we're in a bundle
        cur.cdUp();
        cur.cdUp();
        cur.cdUp();
    }
    path = cur.path();
#else
    path = QCoreApplication::applicationDirPath();
#endif
    res.replace("%APPDIR%", path );
    return res;
}

bool Project2::save()
{
    if( d_filePath.isEmpty() )
        return false;

    QDir dir = QFileInfo(d_filePath).dir();

    QSettings out(d_filePath,QSettings::IniFormat);
    if( !out.isWritable() )
        return false;

    out.setValue("Suffixes", d_suffixes );
    out.setValue("BuiltInOakwood", d_useBuiltInOakwood );
    out.setValue("OakwoodScreen", d_useOakwoodScreen );
    out.setValue("MainModule", d_main.first );
    out.setValue("MainProc", d_main.second );
    out.setValue("WorkingDir", d_workingDir );
    out.setValue("BuildDir", d_buildDir );
    out.setValue("RuntimeOverride", d_runtimeOverride );
    out.setValue("Options", d_options.join(' ') );
    out.setValue("Arguments", d_args );

    const FileGroup* root = getRootFileGroup();
    out.beginWriteArray("Modules", root ? root->d_files.size() : 0 ); // nested arrays don't work
    for( int i = 0; root && i < root->d_files.size(); i++ )
    {
        const QString absPath = root->d_files[i]->d_filePath;
        const QString relPath = dir.relativeFilePath( absPath );
        out.setArrayIndex(i);
        out.setValue("AbsPath", absPath );
        out.setValue("RelPath", relPath );
    }
    out.endArray();

    out.beginWriteArray("Packages", d_groups.size() );
    for( int i = 0; i < d_groups.size(); i++ )
    {
        out.setArrayIndex(i);
        out.setValue("Name", d_groups[i].d_package.join('.') ); // '/' in key gives strange effects
    }
    out.endArray();

    for( int i = 0; i < d_groups.size(); i++ )
    {
        if(d_groups[i].d_package.isEmpty())
            continue;
        out.beginWriteArray(QString::fromUtf8("." + d_groups[i].d_package.join('.')), d_groups[i].d_files.size() );
        for( int j = 0; j < d_groups[i].d_files.size(); j++ )
        {
            const QString absPath = d_groups[i].d_files[j]->d_filePath;
            const QString relPath = dir.relativeFilePath( absPath );
            out.setArrayIndex(j);
            out.setValue("AbsPath", absPath );
            out.setValue("RelPath", relPath );
        }
        out.endArray();
    }

    d_dirty = false;
    emit sigModified(d_dirty);
    return true;
}

bool Project2::loadFrom(const QString& filePath)
{
    clear(true, false); // the runtime is loaded by parse, when the module files are known

    d_filePath = filePath;

    QDir dir = QFileInfo(d_filePath).dir();

    QSettings in(d_filePath,QSettings::IniFormat);

    d_suffixes = in.value("Suffixes").toStringList();
    if( d_suffixes.isEmpty() )
        d_suffixes << ".mic";
    // always accept prebuilt module providers so mixed-format projects work
    if( !d_suffixes.contains(".mil") )
        d_suffixes << ".mil";
    if( !d_suffixes.contains(".mob") )
        d_suffixes << ".mob";
    d_useBuiltInOakwood = in.value("BuiltInOakwood").toBool();
    d_useOakwoodScreen = in.value("OakwoodScreen").toBool();
    d_main.first = in.value("MainModule").toByteArray();
    d_main.second = in.value("MainProc").toByteArray();
    d_workingDir = in.value("WorkingDir").toString();
    d_buildDir = in.value("BuildDir").toString();
    d_runtimeOverride = in.value("RuntimeOverride").toString();
    const QByteArray options = in.value("Options").toByteArray();
    d_options = options.isEmpty() ? QByteArrayList() : options.split(' ');
    d_args = in.value("Arguments").toByteArray();

    int count = in.beginReadArray("Modules");
    for( int i = 0; i < count; i++ )
    {
        in.setArrayIndex(i);
        QString absPath = in.value("AbsPath").toString();
        const QString relPath = in.value("RelPath").toString();
        if( QFileInfo(absPath).exists() )
            addFile(absPath);
        else
        {
            absPath = dir.absoluteFilePath(relPath);
            if( QFileInfo(absPath).exists() )
                addFile(absPath);
            else
                qCritical() << "Could not open module" << relPath;
        }
    }
    in.endArray();

    QList<QByteArrayList> paths;
    count = in.beginReadArray("Packages");
    for( int i = 0; i < count; i++ )
    {
        in.setArrayIndex(i);
        QString name = in.value("Name").toString();
        paths << name.toLatin1().split('.');
        addPackagePath( paths.back() );
    }
    in.endArray();

    for( int j = 0; j < paths.size(); j++ )
    {
        count = in.beginReadArray(QString::fromUtf8("." + paths[j].join('.')));
        for( int i = 0; i < count; i++ )
        {
            in.setArrayIndex(i);
            QString absPath = in.value("AbsPath").toString();
            const QString relPath = in.value("RelPath").toString();
            if( QFileInfo(absPath).exists() )
                addFile(absPath, paths[j]);
            else
            {
                absPath = dir.absoluteFilePath(relPath);
                if( QFileInfo(absPath).exists() )
                    addFile(absPath, paths[j]);
                else
                    qCritical() << "Could not open module" << relPath;
            }
        }
        in.endArray();
    }

    d_dirty = false;
    emit sigModified(d_dirty);
    emit sigRenamed();
    return true;
}

bool Project2::saveTo(const QString& filePath)
{
    d_filePath = filePath;
    const bool res = save();
    emit sigRenamed();
    return res;
}

#ifdef QT_NO_QOBJECT
void Project2::sigModified(bool){}
void Project2::sigRenamed(){}
void Project2::sigReparsed(){}
#endif


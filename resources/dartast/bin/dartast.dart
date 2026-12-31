// dartast: Dart source -> the package:analyzer syntax tree, as JSON.
//
//   dartast parse            one compilation unit on stdin
//   dartast index <root>     every .dart file under <root>
//   dartast vocab <file>     every class declared in <file>, with its supertypes
//
// Every answer is ONE JSON object on stdout: {"ok": ...} or {"error": "..."}.
// A parse failure is a value, never a crash.
//
// Tags are the analyzer's own interface names, read off the runtime type, so
// a node kind a newer analyzer adds reaches the tier as a new tag instead of
// being dropped by a table written here.

import 'dart:convert';
import 'dart:io';

import 'package:analyzer/dart/analysis/utilities.dart';
import 'package:analyzer/dart/ast/ast.dart';
import 'package:analyzer/dart/ast/token.dart';
import 'package:analyzer/dart/ast/visitor.dart';
import 'package:analyzer/source/line_info.dart';

Future<void> main(List<String> args) async {
  Object answer;
  try {
    answer = await run(args);
  } catch (e) {
    answer = {'error': 'dartast failed: $e'};
  }
  stdout.write(jsonEncode(answer));
  stdout.write('\n');
  await stdout.flush();
  exit(0);
}

Future<Object> run(List<String> args) async {
  final mode = args.isEmpty ? '' : args.first;
  switch (mode) {
    case 'parse':
      final src = await stdin.transform(utf8.decoder).join();
      return unitAnswer(src);
    case 'index':
      if (args.length < 2) return {'error': 'usage: dartast index <root>'};
      return {'ok': indexRoot(args[1])};
    case 'vocab':
      if (args.length < 2) return {'error': 'usage: dartast vocab <file>'};
      return vocab(File(args[1]).readAsStringSync());
    default:
      return {'error': 'usage: dartast parse | index <root> | vocab <file>'};
  }
}

// ---------------------------------------------------------------- one unit

Map<String, Object?> unitAnswer(String src) {
  final r = parseString(content: src, throwIfDiagnostics: false);
  final errs = r.errors.map((e) {
    final loc = r.lineInfo.getLocation(e.offset);
    return 'line ${loc.lineNumber}, column ${loc.columnNumber}: ${e.message}';
  }).toList();
  if (errs.isNotEmpty) return {'error': errs.join('; ')};
  return {'ok': Unit(r.unit, r.lineInfo).toJson()};
}

String tagOf(Object n) {
  final s = n.runtimeType.toString();
  return s.endsWith('Impl') ? s.substring(0, s.length - 4) : s;
}

class Unit {
  final CompilationUnit unit;
  final LineInfo li;
  Unit(this.unit, this.li);

  Map<String, int> span(int offset, int end) {
    final a = li.getLocation(offset);
    final b = li.getLocation(end > offset ? end - 1 : offset);
    return {
      'line': a.lineNumber,
      'col': a.columnNumber,
      'endLine': b.lineNumber,
      'endCol': b.columnNumber + 1,
    };
  }

  Map<String, Object?> toJson() => {
        'lines': li.lineCount,
        'directives': unit.directives.map(directive).toList(),
        'declarations': unit.declarations.map(declaration).toList(),
        'identifiers': identifiers(),
      };

  Map<String, Object?> directive(Directive d) {
    final s = span(d.offset, d.end);
    String? uri;
    String? prefix;
    if (d is UriBasedDirective) uri = d.uri.stringValue;
    if (d is ImportDirective) prefix = d.prefix?.name;
    return {
      'tag': tagOf(d),
      'uri': uri,
      'prefix': prefix,
      'src': d.toSource(),
      'line': s['line'],
      'endLine': s['endLine'],
    };
  }

  Token? nameToken(AstNode d) {
    if (d is TopLevelVariableDeclaration) return d.variables.variables.first.name;
    if (d is FieldDeclaration) return d.fields.variables.first.name;
    if (d is ClassDeclaration) return d.namePart.typeName;
    if (d is EnumDeclaration) return d.namePart.typeName;
    if (d is ExtensionTypeDeclaration) return d.namePart.typeName;
    try {
      final t = (d as dynamic).name;
      if (t is Token) return t;
    } on NoSuchMethodError {
      // A node kind with no `name` getter binds no name: the answer is null.
    }
    return null;
  }

  /// The first identifier token of `d` after its doc comment and metadata:
  /// an unnamed constructor's class name, which is where it is spelled.
  Token? firstIdentifier(AnnotatedNode d) {
    Token? t = d.firstTokenAfterCommentAndMetadata;
    while (t != null && t != d.endToken) {
      if (t.type == TokenType.IDENTIFIER) return t;
      t = t.next;
    }
    return null;
  }

  Map<String, Object?> declaration(AstNode d, {bool member = false}) {
    final s = span(d.offset, d.end);
    var tok = nameToken(d);
    String name = tok?.lexeme ?? '';
    if (d is ConstructorDeclaration && tok == null) {
      name = 'new';
      tok = firstIdentifier(d);
    }
    final out = <String, Object?>{
      'tag': tagOf(d),
      'name': name,
      'line': s['line'],
      'endLine': s['endLine'],
    };
    if (tok != null) {
      final n = span(tok.offset, tok.end);
      out['nameLine'] = n['line'];
      out['nameCol'] = n['col'];
      out['nameEndCol'] = n['endCol'];
    }
    if (!member) {
      final ms = <AstNode>[];
      d.visitChildren(MemberCollector(ms));
      out['members'] = ms.map((m) => declaration(m, member: true)).toList();
    }
    final fn = function(d);
    if (fn != null) out['fn'] = fn;
    if (!member) {
      final sup = supers(d);
      if (sup.isNotEmpty) out['supers'] = sup;
    }
    return out;
  }

  /// The types `d` extends, mixes in, implements or is `on`, spelled as the
  /// source wrote them (`Base`, `p.Base`).
  List<String> supers(AstNode d) {
    final out = <String>[];
    void add(Iterable<NamedType> ts) {
      for (final t in ts) {
        final p = t.importPrefix?.name.lexeme;
        out.add(p == null ? t.name.lexeme : '$p.${t.name.lexeme}');
      }
    }

    if (d is ClassDeclaration) {
      if (d.extendsClause != null) add([d.extendsClause!.superclass]);
      add(d.withClause?.mixinTypes ?? const []);
      add(d.implementsClause?.interfaces ?? const []);
    } else if (d is MixinDeclaration) {
      add(d.onClause?.superclassConstraints ?? const []);
      add(d.implementsClause?.interfaces ?? const []);
    } else if (d is EnumDeclaration) {
      add(d.withClause?.mixinTypes ?? const []);
      add(d.implementsClause?.interfaces ?? const []);
    } else if (d is ExtensionTypeDeclaration) {
      add(d.implementsClause?.interfaces ?? const []);
    } else if (d is ClassTypeAlias) {
      add([d.superclass]);
      add(d.withClause.mixinTypes);
      add(d.implementsClause?.interfaces ?? const []);
    }
    return out;
  }

  // ---------------------------------------------------- evidence material

  Map<String, Object?>? function(AstNode d) {
    FormalParameterList? params;
    TypeAnnotation? ret;
    FunctionBody body;
    if (d is FunctionDeclaration) {
      params = d.functionExpression.parameters;
      ret = d.returnType;
      body = d.functionExpression.body;
    } else if (d is MethodDeclaration) {
      params = d.parameters;
      ret = d.returnType;
      body = d.body;
    } else {
      return null;
    }
    return {
      'returnType': ret == null ? null : type(ret),
      'params': params == null
          ? null
          : params.parameters.map(parameter).toList(),
      'body': bodyExpr(body),
    };
  }

  Map<String, Object?> parameter(FormalParameter p) {
    final t = p.type;
    return {
      'name': p.name?.lexeme,
      'type': t == null ? null : type(t),
      'kind': p.isNamed
          ? 'named'
          : (p.isRequiredPositional ? 'positional' : 'optional'),
      'shape': tagOf(p),
    };
  }

  Map<String, Object?> type(TypeAnnotation t) {
    final out = <String, Object?>{
      'tag': tagOf(t),
      'spelling': t.toSource(),
      'nullable': t.question != null,
    };
    if (t is NamedType) {
      out['name'] = t.name.lexeme;
      out['prefix'] = t.importPrefix?.name.lexeme;
      out['args'] =
          (t.typeArguments?.arguments ?? const <TypeAnnotation>[]).map(type).toList();
    }
    return out;
  }

  Map<String, Object?> unsupported(String what) =>
      {'t': 'unsupported', 'what': what};

  Map<String, Object?> bodyExpr(FunctionBody b) {
    if (b is ExpressionFunctionBody) return expr(b.expression);
    if (b is BlockFunctionBody) {
      final st = b.block.statements;
      if (st.length == 1 && st.first is ReturnStatement) {
        final e = (st.first as ReturnStatement).expression;
        return e == null ? unsupported('return without a value') : expr(e);
      }
      return unsupported('block of ${st.length} statements');
    }
    return unsupported(tagOf(b));
  }

  Map<String, Object?> expr(Expression e) {
    if (e is IntegerLiteral) return {'t': 'int', 'v': e.value};
    if (e is BooleanLiteral) return {'t': 'bool', 'v': e.value};
    if (e is SimpleIdentifier) return {'t': 'id', 'name': e.name};
    if (e is ParenthesizedExpression) return {'t': 'paren', 'e': expr(e.expression)};
    if (e is BinaryExpression) {
      return {
        't': 'binary',
        'op': e.operator.lexeme,
        'l': expr(e.leftOperand),
        'r': expr(e.rightOperand),
      };
    }
    if (e is ConditionalExpression) {
      return {
        't': 'cond',
        'c': expr(e.condition),
        'a': expr(e.thenExpression),
        'b': expr(e.elseExpression),
      };
    }
    if (e is PrefixExpression) {
      return {'t': 'prefix', 'op': e.operator.lexeme, 'e': expr(e.operand)};
    }
    if (e is MethodInvocation) {
      final args = e.argumentList.arguments;
      if (e.target != null) return unsupported('${e.target!.toSource()}.${e.methodName.name}');
      if (args.any((a) => a is NamedArgument)) return unsupported('named argument');
      return {
        't': 'call',
        'fn': e.methodName.name,
        'args': args.map((a) => expr(a.argumentExpression)).toList(),
      };
    }
    return unsupported(tagOf(e));
  }

  // --------------------------------------------------------- identifiers

  List<Map<String, Object?>> identifiers() {
    final out = <Map<String, Object?>>[];
    unit.accept(IdentifierCollector(this, out));
    return out;
  }
}

/// Collects the ClassMembers of one declaration without descending into them.
class MemberCollector extends RecursiveAstVisitor<void> {
  final List<AstNode> out;
  MemberCollector(this.out);

  @override
  void visitMethodDeclaration(MethodDeclaration node) => out.add(node);
  @override
  void visitFieldDeclaration(FieldDeclaration node) => out.add(node);
  @override
  void visitConstructorDeclaration(ConstructorDeclaration node) => out.add(node);
}

/// Every USE of a name: identifier expressions and type names, never a name
/// inside a comment, a string, or a declaration's own name token.
class IdentifierCollector extends RecursiveAstVisitor<void> {
  final Unit u;
  final List<Map<String, Object?>> out;
  IdentifierCollector(this.u, this.out);

  @override
  void visitComment(Comment node) {}

  void add(Token t, String? target) {
    final s = u.span(t.offset, t.end);
    out.add({
      'name': t.lexeme,
      'line': s['line'],
      'col': s['col'],
      'endCol': s['endCol'],
      'target': target,
    });
  }

  @override
  void visitSimpleIdentifier(SimpleIdentifier node) {
    final p = node.parent;
    String? target;
    if (p is PrefixedIdentifier && identical(p.identifier, node)) {
      target = p.prefix.name;
    } else if (p is PropertyAccess && identical(p.propertyName, node)) {
      target = p.target?.toSource();
    } else if (p is MethodInvocation && identical(p.methodName, node)) {
      target = p.target?.toSource();
    }
    add(node.token, target);
    super.visitSimpleIdentifier(node);
  }

  @override
  void visitNamedType(NamedType node) {
    add(node.name, node.importPrefix?.name.lexeme);
    super.visitNamedType(node);
  }
}

// ---------------------------------------------------------------- a root

Map<String, Object?> indexRoot(String root) {
  final base = Directory(root).absolute;
  final files = <File>[];
  void walk(Directory d) {
    for (final e in d.listSync(followLinks: false)) {
      final name = e.uri.pathSegments.where((s) => s.isNotEmpty).last;
      if (e is Directory) {
        if (name.startsWith('.') || name == 'build') continue;
        walk(e);
      } else if (e is File && name.endsWith('.dart')) {
        files.add(e);
      }
    }
  }

  walk(base);
  files.sort((a, b) => a.path.compareTo(b.path));
  final prefix = base.path.endsWith('/') ? base.path : '${base.path}/';
  return {
    'files': files.map((f) {
      final rel = f.path.startsWith(prefix) ? f.path.substring(prefix.length) : f.path;
      try {
        final a = unitAnswer(f.readAsStringSync());
        return {'file': rel, ...a};
      } catch (e) {
        return {'file': rel, 'error': '$e'};
      }
    }).toList(),
  };
}

// ---------------------------------------------------------------- vocab

Map<String, Object?> vocab(String src) {
  final r = parseString(content: src, throwIfDiagnostics: false);
  final classes = <String, List<String>>{};
  for (final d in r.unit.declarations) {
    if (d is ClassDeclaration) {
      final sup = <String>[
        if (d.extendsClause != null) d.extendsClause!.superclass.name.lexeme,
        ...?d.implementsClause?.interfaces.map((t) => t.name.lexeme),
      ];
      classes[d.namePart.typeName.lexeme] = sup;
    }
  }
  return {'ok': {'classes': classes}};
}

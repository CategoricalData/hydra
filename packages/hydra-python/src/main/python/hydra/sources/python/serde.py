"""Python serializer: converts Python AST to concrete syntax (source code).

Host-native DSL source (authoritative; the former Haskell copy was removed in #346).
Serializes the Python syntax model into properly formatted Python source code.
"""

import sys

from hydra.core.model import Name
from hydra.core.overlay.python.dsl.python import Given, None_
from hydra.core.packaging import EntityMetadata, Module, ModuleName

import hydra.core.dsl.lib.equality as Equality
import hydra.core.dsl.lib.lists as Lists
import hydra.core.dsl.lib.logic as Logic
import hydra.core.dsl.lib.optionals as Optionals
import hydra.core.dsl.lib.strings as Strings
from hydra.core.overlay.python.dsl.phantoms import *  # noqa: F401,F403
from hydra.core.overlay.python.dsl.meta.defs import check_complete
import hydra.core.dsl.names
import hydra.core.dsl.lib.literals
import hydra.core.dsl.constants
import hydra.core.dsl.serialization


# ----------------------------------------------------------------------
# Module setup
# ----------------------------------------------------------------------

NS = ModuleName("hydra.python.serde")

from hydra.sources.python._source_dsl import (
    KERNEL_TYPES_NAMESPACES,
    make_def,
    make_local_str,
    proj as _proj_fq,
    unqualified_dep,
)

# Namespace order (imports precede importers):
#   [Constants.ns, Serialization.ns] L.++ (PySyntax.ns:KernelTypes.kernelTypesNamespaces)
DEPENDENCIES = [
    unqualified_dep(ModuleName("hydra.core.constants")),
    unqualified_dep(ModuleName("hydra.core.formatting")),
    unqualified_dep(ModuleName("hydra.core.names")),
    unqualified_dep(ModuleName("hydra.core.serialization")),
    unqualified_dep(ModuleName("hydra.core.print.docs")),
    unqualified_dep(ModuleName("hydra.python.syntax")),
] + KERNEL_TYPES_NAMESPACES


_PLACEHOLDER = Module(
    NS,
    Given(EntityMetadata(
        Given("Python serializer: converts Python AST to concrete syntax"),
        (),
        (),
        None_(),
        ())),
    DEPENDENCIES,
    (),
)


_def = make_def(_PLACEHOLDER)
_local = make_local_str("hydra.python.serde")


def _flat_let(bindings, body):
    """Emit a single flat `let` with multiple bindings (matches Haskell `lets [...]`)."""
    return lets([field_op(name, val) for name, val in bindings], body)


def _proj(type_name: str, field_name: str, var_name: str):
    """Apply a project to a variable: project(hydra.python.syntax.TypeName, fieldName) @@ var(varName)."""
    return _proj_fq(f"hydra.python.syntax.{type_name}", field_name, var_name)


def _unwrap(type_name: str, var_name: str):
    return unwrap(Name(f"hydra.python.syntax.{type_name}"))(var(var_name))


def _cst(s: str):
    """Serialization.cst @@ string(s)"""
    return hydra.core.dsl.serialization.cst(string(s))


def _space_sep(items_list):
    """Serialization.spaceSep @@ list [items...]"""
    return hydra.core.dsl.serialization.space_sep(items_list)


def _newline_sep(items_list):
    return hydra.core.dsl.serialization.newline_sep(items_list)


def _no_sep(items_list):
    return hydra.core.dsl.serialization.no_sep(items_list)


def _comma_sep_inline(items_list):
    """Serialization.commaSep @@ Serialization.inlineStyle @@ items"""
    return hydra.core.dsl.serialization.comma_sep(hydra.core.dsl.serialization.inline_style, items_list)


def _comma_sep_adaptive(items_list):
    return hydra.core.dsl.serialization.comma_sep_adaptive(items_list)


# ----------------------------------------------------------------------
# Type-name shorthand (for cases / project)
# ----------------------------------------------------------------------

def _ty(name: str) -> Name:
    return Name(f"hydra.python.syntax.{name}")


# ----------------------------------------------------------------------
# Definitions (alphabetical)
# ----------------------------------------------------------------------


def _annotated_rhs_to_expr():
    body = _space_sep(list_([
        _cst("="),
        match(
            _ty("AnnotatedRhs"), var("arhs"), None_(),
            [
                field("star",
                    lam(
                        "ses",
                        hydra.core.dsl.serialization.comma_sep(hydra.core.dsl.serialization.inline_style, Lists.map(_local("starExpressionToExpr"), var("ses"))),
                    ),
                ),
                field("yield",
                    lam("_", _cst("yield ...")),
                ),
            ],
        ),
    ]))
    return (_def("annotatedRhsToExpr")
        .doc("Serialize an annotated RHS")
        .lam("arhs")
        .to(body))


def _annotated_statement_to_expr():
    body = lets(
        [
            field("doc_", _proj("AnnotatedStatement", "comment", "as_")),
            field("stmt", _proj("AnnotatedStatement", "statement", "as_")),
        ],
        _newline_sep(list_([
            hydra.core.dsl.serialization.cst(_local("toPythonComments")(var("doc_"))),
            _local("statementToExpr")(var("stmt")),
        ])),
    )
    return (_def("annotatedStatementToExpr")
        .doc("Serialize an annotated statement (with optional doc comment)")
        .lam("as_")
        .to(body))


def _annotation_to_expr():
    body = _space_sep(list_([
        _cst(":"),
        _local("expressionToExpr")(_unwrap("Annotation", "ann")),
    ]))
    return (_def("annotationToExpr")
        .doc("Serialize a type annotation")
        .lam("ann")
        .to(body))


def _args_to_expr():
    body = lets(
        [
            field("pos", _proj("Args", "positional", "args")),
            field("ks", _proj("Args", "kwargOrStarred", "args")),
            field("kss", _proj("Args", "kwargOrDoubleStarred", "args")),
        ],
        _comma_sep_adaptive(Lists.concat(list_([
            Lists.map(_local("posArgToExpr"), var("pos")),
            Lists.map(_local("kwargOrStarredToExpr"), var("ks")),
            Lists.map(_local("kwargOrDoubleStarredToExpr"), var("kss")),
        ]))),
    )
    return (_def("argsToExpr")
        .doc("Serialize function arguments")
        .lam("args")
        .to(body))


def _assignment_to_expr():
    body = match(
        _ty("Assignment"), var("a"), None_(),
        [
            field("typed", lam("t", _local("typedAssignmentToExpr")(var("t")))),
            field("untyped", lam("u", _local("untypedAssignmentToExpr")(var("u")))),
            field("aug", lam("_", _cst("... += ..."))),
        ],
    )
    return (_def("assignmentToExpr")
        .doc("Serialize an assignment")
        .lam("a")
        .to(body))


def _assignment_expression_to_expr():
    body = lets(
        [
            field("name", _proj("AssignmentExpression", "name", "ae")),
            field("expr", _proj("AssignmentExpression", "expression", "ae")),
        ],
        _space_sep(list_([
            _local("nameToExpr")(var("name")),
            _cst(":="),
            _local("expressionToExpr")(var("expr")),
        ])),
    )
    return (_def("assignmentExpressionToExpr")
        .doc("Serialize an assignment expression (walrus operator)")
        .lam("ae")
        .to(body))


def _atom_to_expr():
    body = match(
        _ty("Atom"), var("atom"), None_(),
        [
            field("dict", lam("d", _local("dictToExpr")(var("d")))),
            field("dictcomp", lam("_", _cst("{...}"))),
            field("ellipsis", constant(_cst("..."))),
            field("false", constant(_cst("False"))),
            field("genexp", lam("_", _cst("(...)"))),
            field("group", lam("g", _local("groupToExpr")(var("g")))),
            field("list", lam("l", _local("listToExpr")(var("l")))),
            field("listcomp", lam("_", _cst("[...]"))),
            field("name", lam("n", _local("nameToExpr")(var("n")))),
            field("none", constant(_cst("None"))),
            field("number", lam("n", _local("numberToExpr")(var("n")))),
            field("set", lam("s", _local("setToExpr")(var("s")))),
            field("setcomp", lam("_", _cst("{...}"))),
            field("string", lam("s", _local("stringToExpr")(var("s")))),
            field("true", constant(_cst("True"))),
            field("tuple", lam("t", _local("tupleToExpr")(var("t")))),
        ],
    )
    return (_def("atomToExpr")
        .doc("Serialize a Python atom (literal or basic expression)")
        .lam("atom")
        .to(body))


def _attribute_to_expr():
    body = hydra.core.dsl.serialization.dot_sep(Lists.map(_local("nameToExpr"), _unwrap("Attribute", "attr")))
    return (_def("attributeToExpr")
        .doc("Serialize an attribute access")
        .lam("attr")
        .to(body))


def _await_primary_to_expr():
    body = lets(
        [
            field("await_", _proj("AwaitPrimary", "await", "ap")),
            field("primary", _proj("AwaitPrimary", "primary", "ap")),
        ],
        Logic.if_else(
            var("await_"),
            _space_sep(list_([
                _cst("await"),
                _local("primaryToExpr")(var("primary")),
            ])),
            _local("primaryToExpr")(var("primary")),
        ),
    )
    return (_def("awaitPrimaryToExpr")
        .doc("Serialize an await primary expression")
        .lam("ap")
        .to(body))


def _bitwise_op_body(local_name, type_name, lhs_local, rhs_local, op_str):
    return lets(
        [
            field("lhs", _proj(type_name, "lhs", lhs_local)),
            field("rhs", _proj(type_name, "rhs", lhs_local)),
        ],
        hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
            Optionals.map(
                lam("l", _space_sep(list_([
                    _local(local_name)(var("l")),
                    _cst(op_str),
                ]))),
                var("lhs"),
            ),
            just(_local(rhs_local)(var("rhs"))),
        ]))),
    )


def _bitwise_and_to_expr():
    return (_def("bitwiseAndToExpr")
        .doc("Serialize a bitwise AND expression")
        .lam("band")
        .to(
            _bitwise_op_body(
                "bitwiseAndToExpr", "BitwiseAnd", "band", "shiftExpressionToExpr", "&",
            )))


def _bitwise_or_to_expr():
    return (_def("bitwiseOrToExpr")
        .doc("Serialize a bitwise OR expression")
        .lam("bor")
        .to(
            _bitwise_op_body(
                "bitwiseOrToExpr", "BitwiseOr", "bor", "bitwiseXorToExpr", "|",
            )))


def _bitwise_xor_to_expr():
    return (_def("bitwiseXorToExpr")
        .doc("Serialize a bitwise XOR expression")
        .lam("bxor")
        .to(
            _bitwise_op_body(
                "bitwiseXorToExpr", "BitwiseXor", "bxor", "bitwiseAndToExpr", "^",
            )))


def _block_to_expr():
    body = match(
        _ty("Block"), var("b"), None_(),
        [
            field("indented",
                lam(
                    "groups",
                    hydra.core.dsl.serialization.tab_indent_double_space(Lists.map(
                            lam(
                                "stmts",
                                _newline_sep(Lists.map(_local("statementToExpr"), var("stmts"))),
                            ),
                            var("groups"),
                        )),
                ),
            ),
            field("simple",
                lam(
                    "ss",
                    hydra.core.dsl.serialization.semicolon_sep(Lists.map(_local("simpleStatementToExpr"), var("ss"))),
                ),
            ),
        ],
    )
    return (_def("blockToExpr")
        .doc("Serialize a block")
        .lam("b")
        .to(body))


def _capture_pattern_to_expr():
    body = _local("patternCaptureTargetToExpr")(_unwrap("CapturePattern", "cp"))
    return (_def("capturePatternToExpr")
        .doc("Serialize a capture pattern")
        .lam("cp")
        .to(body))


def _case_block_to_expr():
    body = lets(
        [
            field("patterns", _proj("CaseBlock", "patterns", "cb")),
            field("guard", _proj("CaseBlock", "guard", "cb")),
            field("body", _proj("CaseBlock", "body", "cb")),
        ],
        _newline_sep(list_([
            _no_sep(list_([
                hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
                    just(_cst("case")),
                    just(_local("patternsToExpr")(var("patterns"))),
                    Optionals.map(_local("guardToExpr"), var("guard")),
                ]))),
                _cst(":"),
            ])),
            _local("blockToExpr")(var("body")),
        ])),
    )
    return (_def("caseBlockToExpr")
        .doc("Serialize a case block")
        .lam("cb")
        .to(body))


def _class_definition_to_expr():
    body = lets(
        [
            field("decs", _proj("ClassDefinition", "decorators", "cd")),
            field("name", _proj("ClassDefinition", "name", "cd")),
            field("args", _proj("ClassDefinition", "arguments", "cd")),
            field("body", _proj("ClassDefinition", "body", "cd")),
            field("argPart",
                Optionals.map(
                    lam("a", _no_sep(list_([
                        _cst("("),
                        _local("argsToExpr")(var("a")),
                        _cst(")"),
                    ]))),
                    var("args"),
                ),
            ),
        ],
        hydra.core.dsl.serialization.newline_sep(Optionals.givens(list_([
            Optionals.map(_local("decoratorsToExpr"), var("decs")),
            just(hydra.core.dsl.serialization.no_sep(Optionals.givens(list_([
                just(_space_sep(list_([
                    _cst("class"),
                    _local("nameToExpr")(var("name")),
                ]))),
                var("argPart"),
                just(_cst(":")),
            ])))),
            just(_local("blockToExpr")(var("body"))),
        ]))),
    )
    return (_def("classDefinitionToExpr")
        .doc("Serialize a class definition")
        .lam("cd")
        .to(body))


def _class_pattern_to_expr():
    body = lets(
        [
            field("noa", _proj("ClassPattern", "nameOrAttribute", "cp")),
            field("pos", _proj("ClassPattern", "positionalPatterns", "cp")),
            field("kw", _proj("ClassPattern", "keywordPatterns", "cp")),
        ],
        hydra.core.dsl.serialization.no_sep(Optionals.givens(list_([
            just(_local("nameOrAttributeToExpr")(var("noa"))),
            just(_cst("(")),
            Optionals.map(_local("positionalPatternsToExpr"), var("pos")),
            Optionals.map(_local("keywordPatternsToExpr"), var("kw")),
            just(_cst(")")),
        ]))),
    )
    return (_def("classPatternToExpr")
        .doc("Serialize a class pattern")
        .lam("cp")
        .to(body))


def _closed_pattern_to_expr():
    body = match(
        _ty("ClosedPattern"), var("cp"), None_(),
        [
            field("literal", lam("_", _cst("..."))),
            field("capture", lam("c", _local("capturePatternToExpr")(var("c")))),
            field("wildcard", constant(_cst("_"))),
            field("value", lam("v", _local("valuePatternToExpr")(var("v")))),
            field("group", lam("_", _cst("(...)"))),
            field("sequence", lam("_", _cst("[...]"))),
            field("mapping", lam("_", _cst("{...}"))),
            field("class", lam("c", _local("classPatternToExpr")(var("c")))),
        ],
    )
    return (_def("closedPatternToExpr")
        .doc("Serialize a closed pattern")
        .lam("cp")
        .to(body))


def _compare_op_bitwise_or_pair_to_expr():
    body = _space_sep(list_([
        hydra.core.dsl.serialization.cst(_local("compareOpToString")(project(_ty("CompareOpBitwiseOrPair"), Name("operator"))(var("pair")))),
        _local("bitwiseOrToExpr")(project(_ty("CompareOpBitwiseOrPair"), Name("rhs"))(var("pair"))),
    ]))
    return (_def("compareOpBitwiseOrPairToExpr")
        .doc("Serialize a (compare-op, bitwise-or) pair as `<op> <rhs>`")
        .lam("pair")
        .to(body))


def _compare_op_to_string():
    body = match(
        _ty("CompareOp"), var("op"), None_(),
        [
            field("eq", constant(string("=="))),
            field("noteq", constant(string("!="))),
            field("lte", constant(string("<="))),
            field("lt", constant(string("<"))),
            field("gte", constant(string(">="))),
            field("gt", constant(string(">"))),
            field("notin", constant(string("not in"))),
            field("in", constant(string("in"))),
            field("isnot", constant(string("is not"))),
            field("is", constant(string("is"))),
        ],
    )
    return (_def("compareOpToString")
        .doc("Render a Python comparison operator to its source-code form")
        .lam("op")
        .to(body))


def _comparison_to_expr():
    body = _flat_let(
        [
            ("lhs", _proj("Comparison", "lhs", "cmp")),
            ("rhs", _proj("Comparison", "rhs", "cmp")),
        ],
        Logic.if_else(
            Lists.is_empty(var("rhs")),
            _local("bitwiseOrToExpr")(var("lhs")),
            _space_sep(
                Lists.cons(
                    _local("bitwiseOrToExpr")(var("lhs")),
                    Lists.map(_local("compareOpBitwiseOrPairToExpr"), var("rhs")),
                ),
            ),
        ),
    )
    return (_def("comparisonToExpr")
        .doc("Serialize a comparison expression: `<lhs>` if rhs is empty, otherwise `<lhs> <op1> <rhs1> <op2> <rhs2> ...`")
        .lam("cmp")
        .to(body))


def _compound_statement_to_expr():
    body = match(
        _ty("CompoundStatement"), var("cs"), None_(),
        [
            field("function", lam("f", _local("functionDefinitionToExpr")(var("f")))),
            field("if", lam("_", _cst("if ..."))),
            field("classDef", lam("c", _local("classDefinitionToExpr")(var("c")))),
            field("with", lam("_", _cst("with ..."))),
            field("for", lam("_", _cst("for ..."))),
            field("try", lam("_", _cst("try ..."))),
            field("while", lam("w", _local("whileStatementToExpr")(var("w")))),
            field("match", lam("m", _local("matchStatementToExpr")(var("m")))),
        ],
    )
    return (_def("compoundStatementToExpr")
        .doc("Serialize a compound (multi-line) Python statement")
        .lam("cs")
        .to(body))


def _conditional_to_expr():
    body = lets(
        [
            field("body", _proj("Conditional", "body", "c")),
            field("cond", _proj("Conditional", "if", "c")),
            field("elseExpr", _proj("Conditional", "else", "c")),
        ],
        _space_sep(list_([
            _local("disjunctionToExpr")(var("body")),
            _cst("if"),
            _local("disjunctionToExpr")(var("cond")),
            _cst("else"),
            _local("expressionToExpr")(var("elseExpr")),
        ])),
    )
    return (_def("conditionalToExpr")
        .doc("Serialize a conditional expression (ternary)")
        .lam("c")
        .to(body))


def _conjunction_to_expr():
    body = hydra.core.dsl.serialization.symbol_sep(string("and"), hydra.core.dsl.serialization.inline_style, Lists.map(_local("inversionToExpr"), _unwrap("Conjunction", "c")))
    return (_def("conjunctionToExpr")
        .doc("Serialize a conjunction (and expression)")
        .lam("c")
        .to(body))


def _decorators_to_expr():
    body = hydra.core.dsl.serialization.newline_sep(Lists.map(
            lam(
                "ne",
                _no_sep(list_([
                    _cst("@"),
                    _local("namedExpressionToExpr")(var("ne")),
                ])),
            ),
            _unwrap("Decorators", "decs"),
        ))
    return (_def("decoratorsToExpr")
        .doc("Serialize decorators")
        .lam("decs")
        .to(body))


def _dict_to_expr():
    body = hydra.core.dsl.serialization.curly_braces_list(nothing(), hydra.core.dsl.serialization.half_block_style, Lists.map(_local("doubleStarredKvpairToExpr"), _unwrap("Dict", "d")))
    return (_def("dictToExpr")
        .doc("Serialize a Python dictionary")
        .lam("d")
        .to(body))


def _disjunction_to_expr():
    body = hydra.core.dsl.serialization.symbol_sep(string("or"), hydra.core.dsl.serialization.inline_style, Lists.map(_local("conjunctionToExpr"), _unwrap("Disjunction", "d")))
    return (_def("disjunctionToExpr")
        .doc("Serialize a disjunction (or expression)")
        .lam("d")
        .to(body))


def _dotted_as_name_to_expr():
    body = lets(
        [
            field("name", _proj("DottedAsName", "name", "dan")),
            field("alias", _proj("DottedAsName", "as", "dan")),
        ],
        hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
            just(_local("dottedNameToExpr")(var("name"))),
            Optionals.map(
                lam("a", _space_sep(list_([
                    _cst("as"),
                    _local("nameToExpr")(var("a")),
                ]))),
                var("alias"),
            ),
        ]))),
    )
    return (_def("dottedAsNameToExpr")
        .doc("Serialize a dotted as name")
        .lam("dan")
        .to(body))


def _dotted_name_to_expr():
    body = hydra.core.dsl.serialization.cst(Strings.join(
            string("."),
            Lists.map(
                lam("n", unwrap(_ty("Name"))(var("n"))),
                _unwrap("DottedName", "dn"),
            ),
        ))
    return (_def("dottedNameToExpr")
        .doc("Serialize a dotted name (e.g., module.submodule)")
        .lam("dn")
        .to(body))


def _double_starred_kvpair_to_expr():
    body = match(
        _ty("DoubleStarredKvpair"), var("dskv"), None_(),
        [
            field("pair", lam("p", _local("kvpairToExpr")(var("p")))),
            field("starred", lam("e", _no_sep(list_([
                _cst("**"),
                _local("bitwiseOrToExpr")(var("e")),
            ])))),
        ],
    )
    return (_def("doubleStarredKvpairToExpr")
        .doc("Serialize a double-starred key-value pair")
        .lam("dskv")
        .to(body))


def _expression_to_expr():
    body = match(
        _ty("Expression"), var("expr"), None_(),
        [
            field("simple", lam("d", _local("disjunctionToExpr")(var("d")))),
            field("conditional", lam("c", _local("conditionalToExpr")(var("c")))),
            field("lambda", lam("l", _local("lambdaToExpr")(var("l")))),
        ],
    )
    return (_def("expressionToExpr")
        .doc("Serialize a Python expression")
        .lam("expr")
        .to(body))


def _factor_to_expr():
    body = match(
        _ty("Factor"), var("f"), None_(),
        [
            field("positive",
                lam("inner", _no_sep(list_([
                    _cst("+"),
                    _local("factorToExpr")(var("inner")),
                ]))),
            ),
            field("negative",
                lam("inner", _no_sep(list_([
                    _cst("-"),
                    _local("factorToExpr")(var("inner")),
                ]))),
            ),
            field("complement",
                lam("inner", _no_sep(list_([
                    _cst("~"),
                    _local("factorToExpr")(var("inner")),
                ]))),
            ),
            field("simple", lam("p", _local("powerToExpr")(var("p")))),
        ],
    )
    return (_def("factorToExpr")
        .doc("Serialize a factor expression")
        .lam("f")
        .to(body))


def _function_def_raw_to_expr():
    body = lets(
        [
            field("async_", _proj("FunctionDefRaw", "async", "fdr")),
            field("name", _proj("FunctionDefRaw", "name", "fdr")),
            field("tparams", _proj("FunctionDefRaw", "typeParams", "fdr")),
            field("params", _proj("FunctionDefRaw", "params", "fdr")),
            field("retType", _proj("FunctionDefRaw", "returnType", "fdr")),
            field("block", _proj("FunctionDefRaw", "block", "fdr")),
            field("asyncKw",
                Logic.if_else(
                    var("async_"),
                    just(_cst("async")),
                    nothing(),
                ),
            ),
            field("tparamPart",
                Logic.if_else(
                    Lists.is_empty(var("tparams")),
                    nothing(),
                    just(hydra.core.dsl.serialization.bracket_list(hydra.core.dsl.serialization.inline_style, Lists.map(_local("typeParameterToExpr"), var("tparams")))),
                ),
            ),
            field("paramPart",
                Optionals.map(_local("parametersToExpr"), var("params")),
            ),
            field("retPart",
                Optionals.map(
                    lam("t", _space_sep(list_([
                        _cst("->"),
                        _local("expressionToExpr")(var("t")),
                    ]))),
                    var("retType"),
                ),
            ),
        ],
        _newline_sep(list_([
            _no_sep(list_([
                hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
                    var("asyncKw"),
                    just(_cst("def")),
                    just(hydra.core.dsl.serialization.no_sep(Optionals.givens(list_([
                        just(_local("nameToExpr")(var("name"))),
                        var("tparamPart"),
                        just(_cst("(")),
                        var("paramPart"),
                        just(_cst(")")),
                    ])))),
                    var("retPart"),
                ]))),
                _cst(":"),
            ])),
            _local("blockToExpr")(var("block")),
        ])),
    )
    return (_def("functionDefRawToExpr")
        .doc("Serialize a raw function definition")
        .lam("fdr")
        .to(body))


def _function_definition_to_expr():
    body = lets(
        [
            field("decs", _proj("FunctionDefinition", "decorators", "fd")),
            field("raw", _proj("FunctionDefinition", "raw", "fd")),
        ],
        hydra.core.dsl.serialization.newline_sep(Optionals.givens(list_([
            Optionals.map(_local("decoratorsToExpr"), var("decs")),
            just(_local("functionDefRawToExpr")(var("raw"))),
        ]))),
    )
    return (_def("functionDefinitionToExpr")
        .doc("Serialize a function definition")
        .lam("fd")
        .to(body))


def _group_to_expr():
    body = match(
        _ty("Group"), var("g"), None_(),
        [
            field("expression", lam("ne", _local("namedExpressionToExpr")(var("ne")))),
            field("yield", lam("_", _cst("(yield ...)"))),
        ],
    )
    return (_def("groupToExpr")
        .doc("Serialize a parenthesized group")
        .lam("g")
        .to(body))


def _guard_to_expr():
    body = _space_sep(list_([
        _cst("if"),
        _local("namedExpressionToExpr")(_unwrap("Guard", "g")),
    ]))
    return (_def("guardToExpr")
        .doc("Serialize a guard clause")
        .lam("g")
        .to(body))


def _import_from_to_expr():
    body = lets(
        [
            field("prefixes", _proj("ImportFrom", "prefixes", "if_")),
            field("name", _proj("ImportFrom", "dottedName", "if_")),
            field("targets", _proj("ImportFrom", "targets", "if_")),
            field("lhs",
                hydra.core.dsl.serialization.no_sep(Optionals.givens(Lists.concat(list_([
                    Lists.map(
                        lam("p", just(_local("relativeImportPrefixToExpr")(var("p")))),
                        var("prefixes"),
                    ),
                    list_([Optionals.map(_local("dottedNameToExpr"), var("name"))]),
                ])))),
            ),
        ],
        _space_sep(list_([
            _cst("from"),
            var("lhs"),
            _cst("import"),
            _local("importFromTargetsToExpr")(var("targets")),
        ])),
    )
    return (_def("importFromToExpr")
        .doc("Serialize an import from statement")
        .lam("if_")
        .to(body))


def _import_from_as_name_to_expr():
    body = lets(
        [
            field("name", _proj("ImportFromAsName", "name", "ifan")),
            field("alias", _proj("ImportFromAsName", "as", "ifan")),
        ],
        Optionals.match(
            var("alias"),
            _local("nameToExpr")(var("name")),
            lam(
                "a",
                _space_sep(list_([
                    _local("nameToExpr")(var("name")),
                    _cst("as"),
                    _local("nameToExpr")(var("a")),
                ])),
            ),
        ),
    )
    return (_def("importFromAsNameToExpr")
        .doc("Serialize an import from as name")
        .lam("ifan")
        .to(body))


def _import_from_targets_to_expr():
    body = match(
        _ty("ImportFromTargets"), var("t"), None_(),
        [
            field("simple",
                lam(
                    "names",
                    _comma_sep_inline(Lists.map(_local("importFromAsNameToExpr"), var("names"))),
                ),
            ),
            field("parens",
                lam(
                    "names",
                    _no_sep(list_([
                        _cst("("),
                        _comma_sep_inline(Lists.map(_local("importFromAsNameToExpr"), var("names"))),
                        _cst(")"),
                    ])),
                ),
            ),
            field("star", constant(_cst("*"))),
        ],
    )
    return (_def("importFromTargetsToExpr")
        .doc("Serialize import from targets")
        .lam("t")
        .to(body))


def _import_name_to_expr():
    body = _space_sep(list_([
        _cst("import"),
        _comma_sep_inline(Lists.map(_local("dottedAsNameToExpr"), _unwrap("ImportName", "in_"))),
    ]))
    return (_def("importNameToExpr")
        .doc("Serialize an import name")
        .lam("in_")
        .to(body))


def _import_statement_to_expr():
    body = match(
        _ty("ImportStatement"), var("is_"), None_(),
        [
            field("name", lam("n", _local("importNameToExpr")(var("n")))),
            field("from", lam("f", _local("importFromToExpr")(var("f")))),
        ],
    )
    return (_def("importStatementToExpr")
        .doc("Serialize an import statement")
        .lam("is_")
        .to(body))


def _inversion_to_expr():
    body = match(
        _ty("Inversion"), var("i"), None_(),
        [
            field("not",
                lam("other", _space_sep(list_([
                    _cst("not"),
                    _local("inversionToExpr")(var("other")),
                ]))),
            ),
            field("simple", lam("c", _local("comparisonToExpr")(var("c")))),
        ],
    )
    return (_def("inversionToExpr")
        .doc("Serialize an inversion (not expression)")
        .lam("i")
        .to(body))


def _keyword_pattern_to_expr():
    body = lets(
        [
            field("name", _proj("KeywordPattern", "name", "kp")),
            field("pat", _proj("KeywordPattern", "pattern", "kp")),
        ],
        _no_sep(list_([
            _local("nameToExpr")(var("name")),
            _cst("="),
            _local("patternToExpr")(var("pat")),
        ])),
    )
    return (_def("keywordPatternToExpr")
        .doc("Serialize a keyword pattern")
        .lam("kp")
        .to(body))


def _keyword_patterns_to_expr():
    body = _comma_sep_inline(Lists.map(_local("keywordPatternToExpr"), _unwrap("KeywordPatterns", "kp")))
    return (_def("keywordPatternsToExpr")
        .doc("Serialize keyword patterns")
        .lam("kp")
        .to(body))


def _kvpair_to_expr():
    body = lets(
        [
            field("k", _proj("Kvpair", "key", "kv")),
            field("v", _proj("Kvpair", "value", "kv")),
        ],
        _space_sep(list_([
            _no_sep(list_([
                _local("expressionToExpr")(var("k")),
                _cst(":"),
            ])),
            _local("expressionToExpr")(var("v")),
        ])),
    )
    return (_def("kvpairToExpr")
        .doc("Serialize a key-value pair")
        .lam("kv")
        .to(body))


def _kwarg_to_expr():
    body = lets(
        [
            field("name", _proj("Kwarg", "name", "k")),
            field("expr", _proj("Kwarg", "value", "k")),
        ],
        _no_sep(list_([
            _local("nameToExpr")(var("name")),
            _cst("="),
            _local("expressionToExpr")(var("expr")),
        ])),
    )
    return (_def("kwargToExpr")
        .doc("Serialize a keyword argument")
        .lam("k")
        .to(body))


def _kwarg_or_double_starred_to_expr():
    body = match(
        _ty("KwargOrDoubleStarred"), var("kds"), None_(),
        [
            field("kwarg", lam("k", _local("kwargToExpr")(var("k")))),
            field("doubleStarred",
                lam("e", _no_sep(list_([
                    _cst("**"),
                    _local("expressionToExpr")(var("e")),
                ]))),
            ),
        ],
    )
    return (_def("kwargOrDoubleStarredToExpr")
        .doc("Serialize a kwarg or double starred")
        .lam("kds")
        .to(body))


def _kwarg_or_starred_to_expr():
    body = match(
        _ty("KwargOrStarred"), var("ks"), None_(),
        [
            field("kwarg", lam("k", _local("kwargToExpr")(var("k")))),
            field("starred", lam("se", _local("starredExpressionToExpr")(var("se")))),
        ],
    )
    return (_def("kwargOrStarredToExpr")
        .doc("Serialize a kwarg or starred")
        .lam("ks")
        .to(body))


def _lambda_to_expr():
    body = lets(
        [
            field("params", _proj("Lambda", "params", "l")),
            field("body", _proj("Lambda", "body", "l")),
        ],
        hydra.core.dsl.serialization.parens(_space_sep(list_([
            _cst("lambda"),
            _no_sep(list_([
                _local("lambdaParametersToExpr")(var("params")),
                _cst(":"),
            ])),
            _local("expressionToExpr")(var("body")),
        ]))),
    )
    return (_def("lambdaToExpr")
        .doc("Serialize a lambda expression")
        .lam("l")
        .to(body))


def _lambda_param_no_default_to_expr():
    body = _local("nameToExpr")(_unwrap("LambdaParamNoDefault", "p"))
    return (_def("lambdaParamNoDefaultToExpr")
        .doc("Serialize a lambda parameter without default")
        .lam("p")
        .to(body))


def _lambda_parameters_to_expr():
    body = lets(
        [
            field("nodef", _proj("LambdaParameters", "paramNoDefault", "lp")),
        ],
        _comma_sep_inline(Lists.map(_local("lambdaParamNoDefaultToExpr"), var("nodef"))),
    )
    return (_def("lambdaParametersToExpr")
        .doc("Serialize lambda parameters")
        .lam("lp")
        .to(body))


def _lambda_star_etc_to_expr():
    body = match(
        _ty("LambdaStarEtc"), var("lse"), None_(),
        [
            field("paramNoDefault", lam("p", _local("lambdaParamNoDefaultToExpr")(var("p")))),
            field("star", lam("_", _cst("*..."))),
            field("paramMaybeDefault", lam("_", _cst("..."))),
            field("kwds", lam("_", _cst("**..."))),
        ],
    )
    return (_def("lambdaStarEtcToExpr")
        .doc("Serialize lambda star etc")
        .lam("lse")
        .to(body))


def _list_to_expr():
    body = hydra.core.dsl.serialization.bracket_list_adaptive(Lists.map(_local("starNamedExpressionToExpr"), _unwrap("List", "l")))
    return (_def("listToExpr")
        .doc("Serialize a Python list")
        .lam("l")
        .to(body))


def _match_statement_to_expr():
    body = lets(
        [
            field("subj", _proj("MatchStatement", "subject", "ms")),
            field("cases", _proj("MatchStatement", "cases", "ms")),
        ],
        _newline_sep(list_([
            _space_sep(list_([
                _cst("match"),
                _no_sep(list_([
                    _local("subjectExpressionToExpr")(var("subj")),
                    _cst(":"),
                ])),
            ])),
            hydra.core.dsl.serialization.tab_indent_double_space(Lists.map(_local("caseBlockToExpr"), var("cases"))),
        ])),
    )
    return (_def("matchStatementToExpr")
        .doc("Serialize a match statement")
        .lam("ms")
        .to(body))


def _module_to_expr():
    body = lets(
        [
            field("warning",
                hydra.core.dsl.serialization.cst(_local("toPythonComments")(hydra.core.dsl.constants.warning_auto_generated_file)),  # noqa: E501
            ),
            field("groups",
                Lists.map(
                    lam(
                        "group",
                        _newline_sep(Lists.map(_local("statementToExpr"), var("group"))),
                    ),
                    _unwrap("Module", "mod"),
                ),
            ),
        ],
        hydra.core.dsl.serialization.double_newline_sep(Lists.cons(var("warning"), var("groups"))),
    )
    return (_def("moduleToExpr")
        .doc("Serialize a Python module to an AST expression")
        .lam("mod")
        .to(body))


def _name_to_expr():
    body = hydra.core.dsl.serialization.cst(_unwrap("Name", "n"))
    return (_def("nameToExpr")
        .doc("Serialize a Python name/identifier")
        .lam("n")
        .to(body))


def _name_or_attribute_to_expr():
    body = hydra.core.dsl.serialization.dot_sep(Lists.map(_local("nameToExpr"), _unwrap("NameOrAttribute", "noa")))
    return (_def("nameOrAttributeToExpr")
        .doc("Serialize a name or attribute")
        .lam("noa")
        .to(body))


def _named_expression_to_expr():
    body = match(
        _ty("NamedExpression"), var("ne"), None_(),
        [
            field("simple", lam("e", _local("expressionToExpr")(var("e")))),
            field("assignment", lam("ae", _local("assignmentExpressionToExpr")(var("ae")))),
        ],
    )
    return (_def("namedExpressionToExpr")
        .doc("Serialize a named expression")
        .lam("ne")
        .to(body))


def _number_to_expr():
    body = match(
        _ty("Number"), var("num"), None_(),
        [
            field("float",
                lam("f", hydra.core.dsl.serialization.cst(_local("pythonFloatLiteralText")(hydra.core.dsl.lib.literals.print_float64(var("f"))))),
            ),
            field("imaginary",
                lam("f", hydra.core.dsl.serialization.cst(Strings.concat2(
                    _local("pythonFloatLiteralText")(hydra.core.dsl.lib.literals.print_float64(var("f"))),
                    string("j"),
                ))),
            ),
            field("integer",
                lam("i", hydra.core.dsl.serialization.cst(hydra.core.dsl.lib.literals.print_bigint(var("i")))),
            ),
        ],
    )
    return (_def("numberToExpr")
        .doc("Serialize a Python number literal")
        .lam("num")
        .to(body))


def _or_pattern_to_expr():
    body = hydra.core.dsl.serialization.symbol_sep(string("|"), hydra.core.dsl.serialization.inline_style, Lists.map(_local("closedPatternToExpr"), _unwrap("OrPattern", "op")))
    return (_def("orPatternToExpr")
        .doc("Serialize an or pattern")
        .lam("op")
        .to(body))


def _param_to_expr():
    body = lets(
        [
            field("name", _proj("Param", "name", "p")),
            field("ann", _proj("Param", "annotation", "p")),
        ],
        hydra.core.dsl.serialization.no_sep(Optionals.givens(list_([
            just(_local("nameToExpr")(var("name"))),
            Optionals.map(_local("annotationToExpr"), var("ann")),
        ]))),
    )
    return (_def("paramToExpr")
        .doc("Serialize a parameter")
        .lam("p")
        .to(body))


def _param_no_default_to_expr():
    body = _local("paramToExpr")(_proj("ParamNoDefault", "param", "pnd"))
    return (_def("paramNoDefaultToExpr")
        .doc("Serialize a parameter without default")
        .lam("pnd")
        .to(body))


def _param_no_default_parameters_to_expr():
    body = lets(
        [
            field("nodef", _proj("ParamNoDefaultParameters", "paramNoDefault", "pndp")),
        ],
        _comma_sep_adaptive(Lists.map(_local("paramNoDefaultToExpr"), var("nodef"))),
    )
    return (_def("paramNoDefaultParametersToExpr")
        .doc("Serialize parameters without defaults")
        .lam("pndp")
        .to(body))


def _parameters_to_expr():
    body = match(
        _ty("Parameters"), var("p"), None_(),
        [
            field("paramNoDefault", lam("pnd", _local("paramNoDefaultParametersToExpr")(var("pnd")))),
            field("slashNoDefault", lam("_", _cst("..."))),
            field("slashWithDefault", lam("_", _cst("..."))),
        ],
    )
    return (_def("parametersToExpr")
        .doc("Serialize function parameters")
        .lam("p")
        .to(body))


def _pattern_to_expr():
    body = match(
        _ty("Pattern"), var("p"), None_(),
        [
            field("or", lam("op", _local("orPatternToExpr")(var("op")))),
            field("as", lam("_", _cst("... as ..."))),
        ],
    )
    return (_def("patternToExpr")
        .doc("Serialize a pattern")
        .lam("p")
        .to(body))


def _pattern_capture_target_to_expr():
    body = _local("nameToExpr")(_unwrap("PatternCaptureTarget", "pct"))
    return (_def("patternCaptureTargetToExpr")
        .doc("Serialize a pattern capture target")
        .lam("pct")
        .to(body))


def _patterns_to_expr():
    body = match(
        _ty("Patterns"), var("ps"), None_(),
        [
            field("pattern", lam("p", _local("patternToExpr")(var("p")))),
            field("sequence", lam("_", _cst("..."))),
        ],
    )
    return (_def("patternsToExpr")
        .doc("Serialize patterns")
        .lam("ps")
        .to(body))


def _pos_arg_to_expr():
    body = match(
        _ty("PosArg"), var("pa"), None_(),
        [
            field("starred", lam("se", _local("starredExpressionToExpr")(var("se")))),
            field("assignment", lam("ae", _local("assignmentExpressionToExpr")(var("ae")))),
            field("expression", lam("e", _local("expressionToExpr")(var("e")))),
        ],
    )
    return (_def("posArgToExpr")
        .doc("Serialize a positional argument")
        .lam("pa")
        .to(body))


def _positional_patterns_to_expr():
    body = _comma_sep_inline(Lists.map(_local("patternToExpr"), _unwrap("PositionalPatterns", "pp")))
    return (_def("positionalPatternsToExpr")
        .doc("Serialize positional patterns")
        .lam("pp")
        .to(body))


def _power_to_expr():
    body = lets(
        [
            field("lhs", _proj("Power", "lhs", "p")),
            field("rhs", _proj("Power", "rhs", "p")),
        ],
        hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
            just(_local("awaitPrimaryToExpr")(var("lhs"))),
            Optionals.map(
                lam("r", _space_sep(list_([
                    _cst("**"),
                    _local("factorToExpr")(var("r")),
                ]))),
                var("rhs"),
            ),
        ]))),
    )
    return (_def("powerToExpr")
        .doc("Serialize a power expression")
        .lam("p")
        .to(body))


def _primary_to_expr():
    body = match(
        _ty("Primary"), var("p"), None_(),
        [
            field("simple", lam("a", _local("atomToExpr")(var("a")))),
            field("compound", lam("pwr", _local("primaryWithRhsToExpr")(var("pwr")))),
        ],
    )
    return (_def("primaryToExpr")
        .doc("Serialize a primary expression")
        .lam("p")
        .to(body))


def _primary_rhs_to_expr():
    body = match(
        _ty("PrimaryRhs"), var("rhs"), None_(),
        [
            field("call",
                lam("args", _no_sep(list_([
                    _cst("("),
                    _local("argsToExpr")(var("args")),
                    _cst(")"),
                ]))),
            ),
            field("project",
                lam("name", _no_sep(list_([
                    _cst("."),
                    _local("nameToExpr")(var("name")),
                ]))),
            ),
            field("slices",
                lam("slices", _no_sep(list_([
                    _cst("["),
                    _local("slicesToExpr")(var("slices")),
                    _cst("]"),
                ]))),
            ),
            field("genexp", lam("_", _cst("[...]"))),
        ],
    )
    return (_def("primaryRhsToExpr")
        .doc("Serialize a primary RHS")
        .lam("rhs")
        .to(body))


def _primary_with_rhs_to_expr():
    body = lets(
        [
            field("prim", _proj("PrimaryWithRhs", "primary", "pwr")),
            field("rhs", _proj("PrimaryWithRhs", "rhs", "pwr")),
        ],
        _no_sep(list_([
            _local("primaryToExpr")(var("prim")),
            _local("primaryRhsToExpr")(var("rhs")),
        ])),
    )
    return (_def("primaryWithRhsToExpr")
        .doc("Serialize a primary with RHS")
        .lam("pwr")
        .to(body))


def _raise_expression_to_expr():
    body = lets(
        [
            field("expr", _proj("RaiseExpression", "expression", "re")),
            field("from_", _proj("RaiseExpression", "from", "re")),
        ],
        hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
            just(_local("expressionToExpr")(var("expr"))),
            Optionals.map(
                lam("f", _space_sep(list_([
                    _cst("from"),
                    _local("expressionToExpr")(var("f")),
                ]))),
                var("from_"),
            ),
        ]))),
    )
    return (_def("raiseExpressionToExpr")
        .doc("Serialize a raise expression")
        .lam("re")
        .to(body))


def _raise_statement_to_expr():
    body = hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
        just(_cst("raise")),
        Optionals.map(_local("raiseExpressionToExpr"), _unwrap("RaiseStatement", "rs")),
    ])))
    return (_def("raiseStatementToExpr")
        .doc("Serialize a raise statement")
        .lam("rs")
        .to(body))


def _relative_import_prefix_to_expr():
    body = match(
        _ty("RelativeImportPrefix"), var("p"), None_(),
        [
            field("dot", constant(_cst("."))),
            field("ellipsis", constant(_cst("..."))),
        ],
    )
    return (_def("relativeImportPrefixToExpr")
        .doc("Serialize a relative import prefix")
        .lam("p")
        .to(body))


def _return_statement_to_expr():
    body = _space_sep(list_([
        _cst("return"),
        _comma_sep_inline(Lists.map(_local("starExpressionToExpr"), _unwrap("ReturnStatement", "rs"))),
    ]))
    return (_def("returnStatementToExpr")
        .doc("Serialize a return statement")
        .lam("rs")
        .to(body))


def _set_to_expr():
    body = hydra.core.dsl.serialization.braces_list_adaptive(Lists.map(_local("starNamedExpressionToExpr"), _unwrap("Set", "s")))
    return (_def("setToExpr")
        .doc("Serialize a Python set")
        .lam("s")
        .to(body))


def _shift_expression_to_expr():
    body = _local("sumToExpr")(_proj("ShiftExpression", "rhs", "se"))
    return (_def("shiftExpressionToExpr")
        .doc("Serialize a shift expression")
        .lam("se")
        .to(body))


def _simple_statement_to_expr():
    body = match(
        _ty("SimpleStatement"), var("ss"), None_(),
        [
            field("assignment", lam("a", _local("assignmentToExpr")(var("a")))),
            field("starExpressions",
                lam("es", _newline_sep(Lists.map(_local("starExpressionToExpr"), var("es")))),
            ),
            field("return", lam("r", _local("returnStatementToExpr")(var("r")))),
            field("raise", lam("r", _local("raiseStatementToExpr")(var("r")))),
            field("pass", constant(_cst("pass"))),
            field("break", constant(_cst("break"))),
            field("continue", constant(_cst("continue"))),
            field("import", lam("i", _local("importStatementToExpr")(var("i")))),
            field("typeAlias", lam("t", _local("typeAliasToExpr")(var("t")))),
            field("assert", lam("_", _cst("assert ..."))),
            field("global", lam("_", _cst("global ..."))),
            field("nonlocal", lam("_", _cst("nonlocal ..."))),
            field("del", lam("_", _cst("del ..."))),
        ],
    )
    return (_def("simpleStatementToExpr")
        .doc("Serialize a simple (single-line) Python statement")
        .lam("ss")
        .to(body))


def _simple_type_parameter_to_expr():
    body = _local("nameToExpr")(_proj("SimpleTypeParameter", "name", "stp"))
    return (_def("simpleTypeParameterToExpr")
        .doc("Serialize a simple type parameter")
        .lam("stp")
        .to(body))


def _single_target_to_expr():
    body = match(
        _ty("SingleTarget"), var("st"), None_(),
        [
            field("name", lam("n", _local("nameToExpr")(var("n")))),
            field("parens", lam("_", _cst("(...)"))),
            field("subscriptAttributeTarget", lam("_", _cst("..."))),
        ],
    )
    return (_def("singleTargetToExpr")
        .doc("Serialize a single target")
        .lam("st")
        .to(body))


def _slice_to_expr():
    body = match(
        _ty("Slice"), var("s"), None_(),
        [
            field("named", lam("ne", _local("namedExpressionToExpr")(var("ne")))),
            field("slice_", lam("_", _cst(":"))),
        ],
    )
    return (_def("sliceToExpr")
        .doc("Serialize a slice")
        .lam("s")
        .to(body))


def _slice_or_starred_expression_to_expr():
    body = match(
        _ty("SliceOrStarredExpression"), var("s"), None_(),
        [
            field("slice", lam("sl", _local("sliceToExpr")(var("sl")))),
            field("starred", lam("se", _local("starredExpressionToExpr")(var("se")))),
        ],
    )
    return (_def("sliceOrStarredExpressionToExpr")
        .doc("Serialize a slice or starred expression")
        .lam("s")
        .to(body))


def _slices_to_expr():
    body = lets(
        [
            field("hd", _proj("Slices", "head", "s")),
            field("tl", _proj("Slices", "tail", "s")),
        ],
        _comma_sep_inline(Lists.cons(
            _local("sliceToExpr")(var("hd")),
            Lists.map(_local("sliceOrStarredExpressionToExpr"), var("tl")),
        )),
    )
    return (_def("slicesToExpr")
        .doc("Serialize slices")
        .lam("s")
        .to(body))


def _star_atom_to_expr():
    body = match(
        _ty("StarAtom"), var("sa"), None_(),
        [
            field("name", lam("n", _local("nameToExpr")(var("n")))),
            field("targetWithStarAtom", lam("_", _cst("(...)"))),
            field("starTargetsTupleSeq", lam("_", _cst("(...)"))),
            field("starTargetsListSeq", lam("_", _cst("[...]"))),
        ],
    )
    return (_def("starAtomToExpr")
        .doc("Serialize a star atom")
        .lam("sa")
        .to(body))


def _star_expression_to_expr():
    body = match(
        _ty("StarExpression"), var("se"), None_(),
        [
            field("star",
                lam("bor", _no_sep(list_([
                    _cst("*"),
                    _local("bitwiseOrToExpr")(var("bor")),
                ]))),
            ),
            field("simple", lam("e", _local("expressionToExpr")(var("e")))),
        ],
    )
    return (_def("starExpressionToExpr")
        .doc("Serialize a star expression")
        .lam("se")
        .to(body))


def _star_named_expression_to_expr():
    body = match(
        _ty("StarNamedExpression"), var("sne"), None_(),
        [
            field("star",
                lam("bor", _no_sep(list_([
                    _cst("*"),
                    _local("bitwiseOrToExpr")(var("bor")),
                ]))),
            ),
            field("simple", lam("ne", _local("namedExpressionToExpr")(var("ne")))),
        ],
    )
    return (_def("starNamedExpressionToExpr")
        .doc("Serialize a star named expression")
        .lam("sne")
        .to(body))


def _star_target_to_expr():
    body = match(
        _ty("StarTarget"), var("st"), None_(),
        [
            field("unstarred", lam("t", _local("targetWithStarAtomToExpr")(var("t")))),
            field("starred",
                lam("inner", _no_sep(list_([
                    _cst("*"),
                    _local("starTargetToExpr")(var("inner")),
                ]))),
            ),
        ],
    )
    return (_def("starTargetToExpr")
        .doc("Serialize a star target")
        .lam("st")
        .to(body))


def _starred_expression_to_expr():
    body = _no_sep(list_([
        _cst("*"),
        _local("expressionToExpr")(_unwrap("StarredExpression", "se")),
    ]))
    return (_def("starredExpressionToExpr")
        .doc("Serialize a starred expression")
        .lam("se")
        .to(body))


def _statement_to_expr():
    body = match(
        _ty("Statement"), var("stmt"), None_(),
        [
            field("annotated", lam("a", _local("annotatedStatementToExpr")(var("a")))),
            field("simple",
                lam("ss", _newline_sep(Lists.map(_local("simpleStatementToExpr"), var("ss")))),
            ),
            field("compound", lam("c", _local("compoundStatementToExpr")(var("c")))),
        ],
    )
    return (_def("statementToExpr")
        .doc("Serialize a Python statement")
        .lam("stmt")
        .to(body))


def _string_prefix_to_text():
    body = match(
        _ty("StringPrefix"), var("p"), None_(),
        [
            field("raw", constant(string("r"))),
            field("bytes", constant(string("b"))),
            field("rawBytes", constant(string("rb"))),
            field("unicode", constant(string("u"))),
        ],
    )
    return (_def("stringPrefixToText")
        .doc("Serialize a Python string prefix to its source-form characters")
        .lam("p")
        .to(body))


def _string_to_expr():
    body = lets(
        [
            field("content", _proj("String", "value", "s")),
            field("prefix", Optionals.match(_proj("String", "prefix", "s"), string(""), _local("stringPrefixToText"))),
            field("style", _proj("String", "quoteStyle", "s")),
        ],
        match(
            _ty("QuoteStyle"), var("style"), None_(),
            [
                field("single",
                    constant(hydra.core.dsl.serialization.cst(Strings.concat2(var("prefix"), _local("escapePythonString")(false(), var("content"))))),
                ),
                field("double",
                    constant(hydra.core.dsl.serialization.cst(Strings.concat2(var("prefix"), _local("escapePythonString")(true(), var("content"))))),
                ),
                field("tripleSingle",
                    constant(_no_sep(list_([
                        hydra.core.dsl.serialization.cst(Strings.concat2(var("prefix"), string("'''"))),
                        hydra.core.dsl.serialization.cst(var("content")),
                        hydra.core.dsl.serialization.cst(string("'''")),
                    ]))),
                ),
                field("tripleDouble",
                    constant(lets(
                        [
                            field("split",
                                lambdas(
                                    ["old", "str"],
                                    Strings.split_on(var("old"), var("str")),
                                ),
                            ),
                            field("endsWith",
                                lambdas(
                                    ["suffix", "str"],
                                    Optionals.match(Lists.last(var("split")(var("suffix"), var("str"))), false(),
                                        lam("x", Equality.equal(var("x"), string("")))),
                                ),
                            ),
                            # A raw triple-double-quoted string cannot represent """, nor end with " or a backslash
                            field("unsafe",
                                Logic.and_(
                                    Logic.not_(Strings.is_empty(var("content"))),
                                    Logic.or_(
                                        Logic.or_(
                                            Logic.not_(Equality.equal(Lists.length(var("split")(string('"""'), var("content"))), int32(1))),
                                            var("endsWith")(string('"'), var("content")),
                                        ),
                                        var("endsWith")(string("\\"), var("content")),
                                    ),
                                ),
                            ),
                            # Fall back to a non-raw string, with backslashes and double quotes escaped
                            field("fallbackPrefix",
                                Optionals.match(_proj("String", "prefix", "s"), string(""),
                                    lam("p", match(
                                        _ty("StringPrefix"), var("p"), None_(),
                                        [
                                            field("raw", constant(string(""))),
                                            field("bytes", constant(string("b"))),
                                            field("rawBytes", constant(string("b"))),
                                            field("unicode", constant(string("u"))),
                                        ],
                                    ))),
                            ),
                            field("escaped",
                                Strings.join(string('\\"'),
                                    Strings.split_on(string('"'),
                                        Strings.join(string("\\\\"), Strings.split_on(string("\\"), var("content"))))),
                            ),
                            field("openPrefix", Logic.if_else(var("unsafe"), var("fallbackPrefix"), var("prefix"))),
                            field("body", Logic.if_else(var("unsafe"), var("escaped"), var("content"))),
                        ],
                        _no_sep(list_([
                            hydra.core.dsl.serialization.cst(Strings.concat2(var("openPrefix"), string('"""'))),
                            hydra.core.dsl.serialization.cst(var("body")),
                            hydra.core.dsl.serialization.cst(string('"""')),
                        ])),
                    )),
                ),
            ],
        ),
    )
    return (_def("stringToExpr")
        .doc("Serialize a Python string literal")
        .lam("s")
        .to(body))


def _subject_expression_to_expr():
    body = match(
        _ty("SubjectExpression"), var("se"), None_(),
        [
            field("simple", lam("ne", _local("namedExpressionToExpr")(var("ne")))),
            field("tuple", lam("_", _cst("*..."))),
        ],
    )
    return (_def("subjectExpressionToExpr")
        .doc("Serialize a subject expression")
        .lam("se")
        .to(body))


def _sum_to_expr():
    body = _local("termToExpr")(_proj("Sum", "rhs", "s"))
    return (_def("sumToExpr")
        .doc("Serialize a sum expression")
        .lam("s")
        .to(body))


def _t_primary_to_expr():
    body = match(
        _ty("TPrimary"), var("tp"), None_(),
        [
            field("atom", lam("a", _local("atomToExpr")(var("a")))),
            field("primaryAndName", lam("pn", _local("tPrimaryAndNameToExpr")(var("pn")))),
            field("primaryAndSlices", lam("_", _cst("..."))),
            field("primaryAndGenexp", lam("_", _cst("..."))),
            field("primaryAndArguments", lam("_", _cst("..."))),
        ],
    )
    return (_def("tPrimaryToExpr")
        .doc("Serialize a target-side primary expression")
        .lam("tp")
        .to(body))


def _t_primary_and_name_to_expr():
    body = lets(
        [
            field("prim", _proj("TPrimaryAndName", "primary", "pn")),
            field("name_", _proj("TPrimaryAndName", "name", "pn")),
        ],
        _no_sep(list_([
            _local("tPrimaryToExpr")(var("prim")),
            _cst("."),
            _local("nameToExpr")(var("name_")),
        ])),
    )
    return (_def("tPrimaryAndNameToExpr")
        .doc("Serialize a TPrimaryAndName as primary.name")
        .lam("pn")
        .to(body))


def _target_with_star_atom_to_expr():
    body = match(
        _ty("TargetWithStarAtom"), var("t"), None_(),
        [
            field("atom", lam("a", _local("starAtomToExpr")(var("a")))),
            field("project", lam("pn", _local("tPrimaryAndNameToExpr")(var("pn")))),
            field("slices", lam("_", _cst("..."))),
        ],
    )
    return (_def("targetWithStarAtomToExpr")
        .doc("Serialize a target with star atom")
        .lam("t")
        .to(body))


def _term_to_expr():
    body = _local("factorToExpr")(_proj("Term", "rhs", "t"))
    return (_def("termToExpr")
        .doc("Serialize a term expression")
        .lam("t")
        .to(body))


def _tuple_to_expr():
    body = lets(
        [
            field("es", _unwrap("Tuple", "t")),
        ],
        Optionals.with_default(
            hydra.core.dsl.serialization.paren_list_adaptive(Lists.map(_local("starNamedExpressionToExpr"), var("es"))),
            Optionals.map(
                lam(
                    "firstEs",
                    Logic.if_else(
                        Equality.equal(Lists.length(var("es")), int32(1)),
                        hydra.core.dsl.serialization.parens(_no_sep(list_([
                            _local("starNamedExpressionToExpr")(var("firstEs")),
                            _cst(","),
                        ]))),
                        hydra.core.dsl.serialization.paren_list_adaptive(Lists.map(_local("starNamedExpressionToExpr"), var("es"))),
                    ),
                ),
                Lists.head(var("es")),
            ),
        ),
    )
    return (_def("tupleToExpr")
        .doc("Serialize a Python tuple")
        .lam("t")
        .to(body))


def _type_alias_to_expr():
    body = lets(
        [
            field("name", _proj("TypeAlias", "name", "ta")),
            field("tparams", _proj("TypeAlias", "typeParams", "ta")),
            field("expr", _proj("TypeAlias", "expression", "ta")),
            field("alias",
                hydra.core.dsl.serialization.no_sep(Optionals.givens(list_([
                    just(_local("nameToExpr")(var("name"))),
                    Logic.if_else(
                        Lists.is_empty(var("tparams")),
                        nothing(),
                        just(hydra.core.dsl.serialization.bracket_list(hydra.core.dsl.serialization.inline_style, Lists.map(_local("typeParameterToExpr"), var("tparams")))),
                    ),
                ]))),
            ),
        ],
        _space_sep(list_([
            _cst("type"),
            var("alias"),
            _cst("="),
            _local("expressionToExpr")(var("expr")),
        ])),
    )
    return (_def("typeAliasToExpr")
        .doc("Serialize a type alias")
        .lam("ta")
        .to(body))


def _type_parameter_to_expr():
    body = match(
        _ty("TypeParameter"), var("tp"), None_(),
        [
            field("simple", lam("s", _local("simpleTypeParameterToExpr")(var("s")))),
            field("star", lam("_", _cst("*..."))),
            field("doubleStar", lam("_", _cst("**..."))),
        ],
    )
    return (_def("typeParameterToExpr")
        .doc("Serialize a type parameter")
        .lam("tp")
        .to(body))


def _typed_assignment_to_expr():
    body = lets(
        [
            field("lhs", _proj("TypedAssignment", "lhs", "ta")),
            field("typ", _proj("TypedAssignment", "type", "ta")),
            field("rhs", _proj("TypedAssignment", "rhs", "ta")),
        ],
        hydra.core.dsl.serialization.space_sep(Optionals.givens(list_([
            just(_no_sep(list_([
                _local("singleTargetToExpr")(var("lhs")),
                _cst(":"),
            ]))),
            just(_local("expressionToExpr")(var("typ"))),
            Optionals.map(_local("annotatedRhsToExpr"), var("rhs")),
        ]))),
    )
    return (_def("typedAssignmentToExpr")
        .doc("Serialize a typed assignment")
        .lam("ta")
        .to(body))


def _untyped_assignment_to_expr():
    body = lets(
        [
            field("targets", _proj("UntypedAssignment", "targets", "ua")),
            field("rhs", _proj("UntypedAssignment", "rhs", "ua")),
        ],
        _space_sep(Lists.concat(list_([
            Lists.map(_local("starTargetToExpr"), var("targets")),
            list_([_local("annotatedRhsToExpr")(var("rhs"))]),
        ]))),
    )
    return (_def("untypedAssignmentToExpr")
        .doc("Serialize an untyped assignment")
        .lam("ua")
        .to(body))


def _value_pattern_to_expr():
    body = _local("attributeToExpr")(_unwrap("ValuePattern", "vp"))
    return (_def("valuePatternToExpr")
        .doc("Serialize a value pattern")
        .lam("vp")
        .to(body))


def _while_statement_to_expr():
    body = lets(
        [
            field("cond", _proj("WhileStatement", "condition", "ws")),
            field("body", _proj("WhileStatement", "body", "ws")),
            field("else_", _proj("WhileStatement", "else", "ws")),
        ],
        hydra.core.dsl.serialization.newline_sep(Optionals.givens(list_([
            just(_newline_sep(list_([
                _space_sep(list_([
                    _cst("while"),
                    _no_sep(list_([
                        _local("namedExpressionToExpr")(var("cond")),
                        _cst(":"),
                    ])),
                ])),
                _local("blockToExpr")(var("body")),
            ]))),
            Optionals.map(
                lam("eb", _newline_sep(list_([
                    _cst("else:"),
                    _local("blockToExpr")(var("eb")),
                ]))),
                var("else_"),
            ),
        ]))),
    )
    return (_def("whileStatementToExpr")
        .doc("Serialize a while statement")
        .lam("ws")
        .to(body))


def _escape_python_string():
    body = lets(
        [
            field("replace",
                lambdas(
                    ["old", "new", "str"],
                    Strings.join(var("new"),
                        Strings.split_on(var("old"), var("str"))),
                ),
            ),
            field("s1",
                var("replace")(string("\\"), string("\\\\"), var("s")),
            ),
            field("s2",
                var("replace")(string("\0"), string("\\x00"), var("s1")),
            ),
            field("s3",
                var("replace")(string("\n"), string("\\n"), var("s2")),
            ),
            field("s4",
                var("replace")(string("\t"), string("\\t"), var("s3")),
            ),
            field("s5",
                var("replace")(string("\r"), string("\\r"), var("s4")),
            ),
            field("escaped",
                Logic.if_else(
                    var("doubleQuoted"),
                    var("replace")(string('"'), string('\\"'), var("s5")),
                    var("replace")(string("'"), string("\\'"), var("s5")),
                ),
            ),
            field("quote",
                Logic.if_else(
                    var("doubleQuoted"),
                    string('"'),
                    string("'"),
                ),
            ),
        ],
        Strings.concat2(var("quote"),
            Strings.concat2(var("escaped"), var("quote"))),
    )
    return (_def("escapePythonString")
        .doc("Escape special characters in a Python string and wrap in quotes")
        .lam("doubleQuoted").lam("s")
        .to(body))


def _python_float_literal_text():
    body = Logic.if_else(
        Equality.equal(var("s"), string("NaN")),
        string("float('nan')"),
        Logic.if_else(
            Equality.equal(var("s"), string("Infinity")),
            string("float('inf')"),
            Logic.if_else(
                Equality.equal(var("s"), string("-Infinity")),
                string("float('-inf')"),
                var("s"),
            ),
        ),
    )
    return (_def("pythonFloatLiteralText")
        .lam("s")
        .to(body))


def _python_doc_entity_ref():
    body = match(
        Name("hydra.core.packaging.EntityReference"), var("ref"), None_(),
        [
            field("definition",
                lam("d",
                    match(
                        Name("hydra.core.packaging.DefinitionReference"), var("d"), None_(),
                        [
                            field("primitive", lam("n", Strings.concat2(string(":func:`"), Strings.concat2(hydra.core.dsl.names.local_name_of(var("n")), string("`"))))),
                            field("term",      lam("n", Strings.concat2(string(":func:`"), Strings.concat2(hydra.core.dsl.names.local_name_of(var("n")), string("`"))))),
                            field("type",      lam("n", Strings.concat2(string(":class:`"), Strings.concat2(hydra.core.dsl.names.local_name_of(var("n")), string("`"))))),
                        ],
                    ))),
            field("module",    lam("m", Strings.concat2(string(""), unwrap(Name("hydra.core.packaging.ModuleName"))(var("m"))))),
            field("package",   lam("p", Strings.concat2(string(""), unwrap(Name("hydra.core.packaging.PackageName"))(var("p"))))),
            field("termExpr", lam("s", Strings.concat2(string("``"), Strings.concat2(var("s"), string("``"))))),
            field("typeExpr", lam("s", Strings.concat2(string("``"), Strings.concat2(var("s"), string("``"))))),
        ],
    )
    return (_def("pythonDocEntityRef")
        .doc("Render a hydra.core.packaging.EntityReference as Sphinx/RST link syntax")
        .to(lam("ref", body)))


def _to_python_comments():
    body = Logic.if_else(
        Equality.equal(var("doc_"), string("")),
        string(""),
        Strings.join(
            string("\n"),
            Lists.map(
                lam(
                    "line",
                    Logic.if_else(
                        Equality.equal(var("line"), string("")),
                        string("#"),
                        Strings.concat2(string("# "), var("line")),
                    ),
                ),
                var("hydra.core.formatting.lines")(var("hydra.core.print.docs.renderDocStringWith")(var("hydra.python.serde.pythonDocEntityRef"))(var("doc_"))),
            ),
        ),
    )
    return (_def("toPythonComments")
        .to(
            doc(
            "Convert a doc string to Python comment format. Empty source lines"
            " emit `#` (no trailing space) so blank comment lines don't carry"
            " trailing whitespace into the generated file.",
            lambdas(["doc_"], body),
        )))


def _build_module() -> Module:
    return Module(
        _PLACEHOLDER.name,
        _PLACEHOLDER.metadata,
        _PLACEHOLDER.dependencies,
        (
            to_definition(_annotated_rhs_to_expr()),
            to_definition(_annotated_statement_to_expr()),
            to_definition(_annotation_to_expr()),
            to_definition(_args_to_expr()),
            to_definition(_assignment_to_expr()),
            to_definition(_assignment_expression_to_expr()),
            to_definition(_atom_to_expr()),
            to_definition(_attribute_to_expr()),
            to_definition(_await_primary_to_expr()),
            to_definition(_bitwise_and_to_expr()),
            to_definition(_bitwise_or_to_expr()),
            to_definition(_bitwise_xor_to_expr()),
            to_definition(_block_to_expr()),
            to_definition(_capture_pattern_to_expr()),
            to_definition(_case_block_to_expr()),
            to_definition(_class_definition_to_expr()),
            to_definition(_class_pattern_to_expr()),
            to_definition(_closed_pattern_to_expr()),
            to_definition(_compare_op_bitwise_or_pair_to_expr()),
            to_definition(_compare_op_to_string()),
            to_definition(_comparison_to_expr()),
            to_definition(_compound_statement_to_expr()),
            to_definition(_conditional_to_expr()),
            to_definition(_conjunction_to_expr()),
            to_definition(_decorators_to_expr()),
            to_definition(_dict_to_expr()),
            to_definition(_disjunction_to_expr()),
            to_definition(_dotted_as_name_to_expr()),
            to_definition(_dotted_name_to_expr()),
            to_definition(_double_starred_kvpair_to_expr()),
            to_definition(_expression_to_expr()),
            to_definition(_factor_to_expr()),
            to_definition(_function_def_raw_to_expr()),
            to_definition(_function_definition_to_expr()),
            to_definition(_group_to_expr()),
            to_definition(_guard_to_expr()),
            to_definition(_import_from_to_expr()),
            to_definition(_import_from_as_name_to_expr()),
            to_definition(_import_from_targets_to_expr()),
            to_definition(_import_name_to_expr()),
            to_definition(_import_statement_to_expr()),
            to_definition(_inversion_to_expr()),
            to_definition(_keyword_pattern_to_expr()),
            to_definition(_keyword_patterns_to_expr()),
            to_definition(_kvpair_to_expr()),
            to_definition(_kwarg_to_expr()),
            to_definition(_kwarg_or_double_starred_to_expr()),
            to_definition(_kwarg_or_starred_to_expr()),
            to_definition(_lambda_to_expr()),
            to_definition(_lambda_param_no_default_to_expr()),
            to_definition(_lambda_parameters_to_expr()),
            to_definition(_lambda_star_etc_to_expr()),
            to_definition(_list_to_expr()),
            to_definition(_match_statement_to_expr()),
            to_definition(_module_to_expr()),
            to_definition(_name_to_expr()),
            to_definition(_name_or_attribute_to_expr()),
            to_definition(_named_expression_to_expr()),
            to_definition(_number_to_expr()),
            to_definition(_or_pattern_to_expr()),
            to_definition(_param_to_expr()),
            to_definition(_param_no_default_to_expr()),
            to_definition(_param_no_default_parameters_to_expr()),
            to_definition(_parameters_to_expr()),
            to_definition(_pattern_to_expr()),
            to_definition(_pattern_capture_target_to_expr()),
            to_definition(_patterns_to_expr()),
            to_definition(_pos_arg_to_expr()),
            to_definition(_positional_patterns_to_expr()),
            to_definition(_power_to_expr()),
            to_definition(_primary_to_expr()),
            to_definition(_primary_rhs_to_expr()),
            to_definition(_primary_with_rhs_to_expr()),
            to_definition(_raise_expression_to_expr()),
            to_definition(_raise_statement_to_expr()),
            to_definition(_relative_import_prefix_to_expr()),
            to_definition(_return_statement_to_expr()),
            to_definition(_set_to_expr()),
            to_definition(_shift_expression_to_expr()),
            to_definition(_simple_statement_to_expr()),
            to_definition(_simple_type_parameter_to_expr()),
            to_definition(_single_target_to_expr()),
            to_definition(_slice_to_expr()),
            to_definition(_slice_or_starred_expression_to_expr()),
            to_definition(_slices_to_expr()),
            to_definition(_star_atom_to_expr()),
            to_definition(_star_expression_to_expr()),
            to_definition(_star_named_expression_to_expr()),
            to_definition(_star_target_to_expr()),
            to_definition(_starred_expression_to_expr()),
            to_definition(_statement_to_expr()),
            to_definition(_string_prefix_to_text()),
            to_definition(_string_to_expr()),
            to_definition(_subject_expression_to_expr()),
            to_definition(_sum_to_expr()),
            to_definition(_t_primary_to_expr()),
            to_definition(_t_primary_and_name_to_expr()),
            to_definition(_target_with_star_atom_to_expr()),
            to_definition(_term_to_expr()),
            to_definition(_tuple_to_expr()),
            to_definition(_type_alias_to_expr()),
            to_definition(_type_parameter_to_expr()),
            to_definition(_typed_assignment_to_expr()),
            to_definition(_untyped_assignment_to_expr()),
            to_definition(_value_pattern_to_expr()),
            to_definition(_while_statement_to_expr()),
            to_definition(_escape_python_string()),
            to_definition(_python_float_literal_text()),
            to_definition(_python_doc_entity_ref()),
            to_definition(_to_python_comments()),
        ),
    )


module_ = _build_module()
check_complete(sys.modules[__name__], module_.definitions)

// lr1_closure.cpp -- regression test for LR(1) closure cache and FIRST convergence
// Grammar distilled from a GraphQL query grammar (all semantic actions simplified
// to int, production structure preserved):
//   baseline (624b4d1): "{ ...f @d(x: 1) }" fails to parse
//   fixed: compile-time and runtime parses both succeed
#include <ctpg/ctpg.hpp>
#include <catch2/catch.hpp>
#include <string>
#include <iostream>

namespace test_lr1_closure
{
using namespace ctpg;
using namespace ctpg::buffers;
using namespace ctpg::ftors;

constexpr char fragment_pattern[] = "fragment";
constexpr char on_pattern[] = "on";
constexpr char name_pattern[] = "[_A-Za-z][_0-9A-Za-z]*";
constexpr char int_pattern[] = "-?(0|[1-9][0-9]*)";
constexpr char float_pattern[] = "-?(0|[1-9][0-9]*)(\\.[0-9]+)?((e|E)(\\+|\\-)?[0-9]+)?";
constexpr char str_pattern[] = R"_("([^"\\\x00-\x1F]|\\["\\/bfnrt]|\\u[0-9A-Fa-f]{4})*")_";
constexpr regex_term<fragment_pattern> FRAGMENT("FRAGMENT");
constexpr regex_term<on_pattern> ON("ON");
constexpr regex_term<name_pattern> NAME("NAME");
constexpr regex_term<int_pattern> INT("INT");
constexpr regex_term<float_pattern> FLOAT("FLOAT");
constexpr regex_term<str_pattern> STR("STR");

constexpr nterm<int> document("document");
constexpr nterm<int> defs("defs");
constexpr nterm<int> def("def");
constexpr nterm<int> op("op");
constexpr nterm<int> fragment_def("fragment_def");
constexpr nterm<int> opt_name("opt_name");
constexpr nterm<int> var_defs("var_defs");
constexpr nterm<int> var_defs_opt("var_defs_opt");
constexpr nterm<int> var_def("var_def");
constexpr nterm<int> def_opt("def_opt");
constexpr nterm<int> g_type("g_type");
constexpr nterm<int> dirs("dirs");
constexpr nterm<int> dirs_opt("dirs_opt");
constexpr nterm<int> dir("dir");
constexpr nterm<int> dir_args_opt("dir_args_opt");
constexpr nterm<int> args("args");
constexpr nterm<int> args_opt("args_opt");
constexpr nterm<int> arg("arg");
constexpr nterm<int> value("value");
constexpr nterm<int> values("values");
constexpr nterm<int> obj_field("obj_field");
constexpr nterm<int> obj_fields("obj_fields");
constexpr nterm<int> sel("sel");
constexpr nterm<int> field("field");
constexpr nterm<int> field_head("field_head");
constexpr nterm<int> spread("spread");
constexpr nterm<int> inline_frag("inline_frag");
constexpr nterm<int> on_opt("on_opt");
constexpr nterm<int> field_sel("field_sel");
constexpr nterm<int> sels("sels");

constexpr parser p(
    document,
    terms(FRAGMENT, ON, NAME, INT, FLOAT, STR, "...", '!', '$', '(', ')', ',', ':', '=', '@',
          '[', ']', '{', '}'),
    nterms(document, defs, def, op, fragment_def, opt_name, var_defs, var_defs_opt, var_def, def_opt, g_type, dirs, dirs_opt, dir, dir_args_opt, args, args_opt, arg, value, values, obj_field, obj_fields, sel, field, field_head, spread, inline_frag, on_opt, field_sel, sels),
    rules(
        document(defs) >= [](auto&&...){ return 0; },
        defs(def) >= [](auto&&...){ return 0; },
        defs(defs, def) >= [](auto&&...){ return 0; },
        def(op) >= [](auto&&...){ return 0; },
        def(fragment_def) >= [](auto&&...){ return 0; },
        fragment_def(FRAGMENT, NAME, ON, NAME, dirs_opt, '{', sels, '}') >= [](auto&&...){ return 0; },
        op('{', sels, '}') >= [](auto&&...){ return 0; },
        op(NAME, opt_name, var_defs_opt, dirs_opt, '{', sels, '}') >= [](auto&&...){ return 0; },
        opt_name() >= [](auto&&...){ return 0; },
        opt_name(NAME) >= [](auto&&...){ return 0; },
        var_defs_opt() >= [](auto&&...){ return 0; },
        var_defs_opt('(', var_defs, ')') >= [](auto&&...){ return 0; },
        var_defs(var_def) >= [](auto&&...){ return 0; },
        var_defs(var_defs, var_def) >= [](auto&&...){ return 0; },
        var_def('$', NAME, ':', g_type, def_opt) >= [](auto&&...){ return 0; },
        def_opt() >= [](auto&&...){ return 0; },
        def_opt('=', value) >= [](auto&&...){ return 0; },
        g_type(NAME) >= [](auto&&...){ return 0; },
        g_type(g_type, '!') >= [](auto&&...){ return 0; },
        g_type('[', g_type, ']') >= [](auto&&...){ return 0; },
        dirs_opt() >= [](auto&&...){ return 0; },
        dirs_opt(dirs) >= [](auto&&...){ return 0; },
        dirs(dir) >= [](auto&&...){ return 0; },
        dirs(dirs, dir) >= [](auto&&...){ return 0; },
        dir('@', NAME, dir_args_opt) >= [](auto&&...){ return 0; },
        dir_args_opt() >= [](auto&&...){ return 0; },
        dir_args_opt('(', args, ')') >= [](auto&&...){ return 0; },
        args_opt() >= [](auto&&...){ return 0; },
        args_opt('(', args, ')') >= [](auto&&...){ return 0; },
        args(arg) >= [](auto&&...){ return 0; },
        args(args, arg) >= [](auto&&...){ return 0; },
        arg(NAME, ':', value) >= [](auto&&...){ return 0; },
        value(INT) >= [](auto&&...){ return 0; },
        value(FLOAT) >= [](auto&&...){ return 0; },
        value(STR) >= [](auto&&...){ return 0; },
        value(NAME) >= [](auto&&...){ return 0; },
        value('$', NAME) >= [](auto&&...){ return 0; },
        value('[', values, ']') >= [](auto&&...){ return 0; },
        value('[', ']') >= [](auto&&...){ return 0; },
        value('{', obj_fields, '}') >= [](auto&&...){ return 0; },
        value('{', '}') >= [](auto&&...){ return 0; },
        values(value) >= [](auto&&...){ return 0; },
        values(values, value) >= [](auto&&...){ return 0; },
        obj_field(NAME, ':', value) >= [](auto&&...){ return 0; },
        obj_fields(obj_field) >= [](auto&&...){ return 0; },
        obj_fields(obj_fields, obj_field) >= [](auto&&...){ return 0; },
        sel(field) >= [](auto&&...){ return 0; },
        sel(spread) >= [](auto&&...){ return 0; },
        sel(inline_frag) >= [](auto&&...){ return 0; },
        field(field_head, args_opt, dirs_opt, field_sel) >= [](auto&&...){ return 0; },
        spread("...", NAME, dirs_opt) >= [](auto&&...){ return 0; },
        inline_frag("...", on_opt, dirs_opt, field_sel) >= [](auto&&...){ return 0; },
        on_opt() >= [](auto&&...){ return 0; },
        on_opt(ON, NAME) >= [](auto&&...){ return 0; },
        field_head(NAME) >= [](auto&&...){ return 0; },
        field_head(NAME, ':', NAME) >= [](auto&&...){ return 0; },
        sels(sel) >= [](auto&&...){ return 0; },
        sels(sels, sel) >= [](auto&&...){ return 0; },
        field_sel() >= [](auto&&...){ return 0; },
        field_sel('{', sels, '}') >= [](auto&&...){ return 0; }
    )
);

// Compile-time parse: baseline (624b4d1) fails here due to missing closure items
constexpr bool compile_time_ok()
{
    constexpr char src[] = "{ ...f @d(x: 1) }";
    auto r = p.parse(cstring_buffer(src), std::cerr);
    return r.has_value();
}
static_assert(compile_time_ok(), "LALR closure cache regression");

} // namespace test_lr1_closure

TEST_CASE("LR1 closure cache and FIRST convergence", "[lr1]")
{
    using namespace test_lr1_closure;
    static_assert(compile_time_ok());

    const char* cases[] = {
        "{ ...f @d(x: 1) }",                          // spread + directive with args
        "{ ...f @d @e }",                             // spread + multiple directives
        "query Q { a } fragment f on T { x }",        // multiple definitions in one document
        "{ ... on T @d(x: 1) { a } }",                // inline fragment + directive with args
    };
    for (const char* src : cases)
    {
        std::string s(src);
        auto r = p.parse(string_buffer(std::move(s)), std::cerr);
        REQUIRE(r.has_value());
    }
}

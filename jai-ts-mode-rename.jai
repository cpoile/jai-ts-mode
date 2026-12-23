// SPDX-License-Identifier: MIT
// Invoked by jai-ts-mode-rename.el in a disposable source tree.
#import "Basic";
#import "Compiler";
#import "String";
#import "Code_Visit";

path :: (n: *Code_Node) -> string {
    if !n.enclosing_load || n.enclosing_load.from_a_string return "";
    return n.enclosing_load.fully_pathed_filename;
}

// Emit both ends of each binding. Keep all instantiations of a generic.
// Coordinates in this protocol are one-based UTF-8 byte columns.
record :: (n: *Code_Node, d: *Code_Declaration, name: string, root: string) {
    if !d || !name.count return;
    src := path(n);
    dst := path(d);
    if !begins_with(src, root) && !begins_with(dst, root) return;
    print("\nJAI-REF\t%\t%\t%\t%\t%\t%\t%\t%\n", src, n.l0, n.c0, name, dst, d.l0, d.c0, d.name);
}

inspect_nodes :: (nodes: [] *Code_Node, root: string) {
    // An overloaded callee's Code_Ident can still point at the *first*
    // declaration. The call's overload list gives the actual selection.
    Selected :: struct { id: *Code_Node; decl: *Code_Declaration; }
    selected: [..] Selected;
    defer array_free(selected);
    for n: nodes {
        if !n || n.kind != .PROCEDURE_CALL continue;
        call := cast(*Code_Procedure_Call)n;
        if !call.overloads || !call.overloads.count continue;
        fn := call.procedure_expression;
        if fn && fn.kind == .BINARY_OPERATOR fn = (cast(*Code_Binary_Operator)fn).right;
        if fn && fn.kind == .IDENT {
            array_add(*selected, .{fn, call.overloads.*[0]});
        }
    }
    for n: nodes {
        if !n continue;
        if n.kind == .IDENT {
            id := cast(*Code_Ident)n;
            d := id.resolved_declaration;
            for selected if it.id == n { d = it.decl; break; }
            record(n, d, id.name, root);
        } else if n.kind == .DECLARATION {
            d := cast(*Code_Declaration)n;
            record(n, d, d.name, root);
        }
    }
}

#run {
    opts := get_build_options();
    set_build_options_dc(.{do_output=false});
    args := opts.compile_time_command_line;
    entry := args[0];
    root := args[1];
    opts.compile_time_command_line = .[];
    opts.output_type = .NO_OUTPUT;
    // Match the module directory of the application, not this helper.
    opts.import_path[0] = args[2];
    w := compiler_create_workspace("Rename");
    set_build_options(opts, w);
    compiler_begin_intercept(w);
    add_build_file(entry, w);
    while true {
        m := compiler_wait_for_message();
        if m.workspace != w continue;
        if m.kind == .COMPLETE {
            if (cast(*Message_Complete)m).error_code == .NONE print("\nJAI-REF-DONE\n");
            break;
        }
        if m.kind != .TYPECHECKED continue;
        tc := cast(*Message_Typechecked)m;
        for e: tc.all {
            inspect_nodes(e.subexpressions, root);
            // Struct fields are missing from the flattened expressions.
            n := e.expression;
            if (n.kind == .STRUCT || n.kind == .ENUM) && begins_with(path(n), root) {
                extra: [..] *Code_Node;
                defer array_free(extra);
                get_recursive_nodes_breadth_first(n, *extra);
                count := extra.count;
                for i: 0..count-1 {
                    x := extra[i];
                    if !x continue;
                    if x.kind == .TYPE_INSTANTIATION {
                        expr := (cast(*Code_Type_Instantiation)x).type_valued_expression;
                        if expr array_add(*extra, expr);
                    }
                }
                inspect_nodes(extra, root);
            }
        }
    }
    compiler_end_intercept(w);
}

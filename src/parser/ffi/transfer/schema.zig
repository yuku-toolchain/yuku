const std = @import("std");
const ast = @import("parser").ast;
const dialect = @import("parser").dialect;

pub const Tag = ast.NodeTag;

const instantiation = .{ .null, .ts_type_parameter_instantiation };
const annotation = .{ .null, .ts_type_annotation };
const names = .{ .identifier_name, .string_literal };
const jsx_names = .{ .jsx_identifier, .jsx_namespaced_name, .jsx_member_expression };
const jsx_children = .{
    .jsx_text,
    .jsx_expression_container,
    .jsx_spread_child,
    .jsx_element,
    .jsx_fragment,
};
const signatures = .{
    .ts_property_signature,
    .ts_method_signature,
    .ts_call_signature_declaration,
    .ts_construct_signature_declaration,
    .ts_index_signature,
};
const signature = .{ .params = .{.formal_parameters} };
const pattern = .{ .type_annotation = annotation };

const by_name = .{
    .decorators = .{.decorator},
    .type_parameters = .{ .null, .ts_type_parameter_declaration },
    .type_arguments = instantiation,
    .return_type = annotation,
};

const structural: std.EnumSet(Tag) = .initMany(&.{
    .program,
    .function_body,
    .formal_parameters,
    .formal_parameter,
    .class_body,
    .method_definition,
    .property_definition,
    .static_block,
    .decorator,
    .template_element,
    .switch_case,
    .catch_clause,
    .variable_declarator,
    .object_property,
    .binding_property,
    .import_specifier,
    .import_default_specifier,
    .import_namespace_specifier,
    .import_attribute,
    .export_specifier,
    .label_identifier,
    .ts_type_annotation,
    .ts_type_parameter,
    .ts_type_parameter_declaration,
    .ts_type_parameter_instantiation,
    .ts_property_signature,
    .ts_method_signature,
    .ts_call_signature_declaration,
    .ts_construct_signature_declaration,
    .ts_index_signature,
    .ts_interface_body,
    .ts_interface_heritage,
    .ts_class_implements,
    .ts_enum_body,
    .ts_enum_member,
    .ts_module_block,
    .ts_parameter_property,
    .ts_this_parameter,
    .ts_external_module_reference,
    .jsx_opening_element,
    .jsx_closing_element,
    .jsx_opening_fragment,
    .jsx_closing_fragment,
    .jsx_attribute,
    .jsx_spread_attribute,
    .jsx_empty_expression,
    .jsx_text,
    .jsx_spread_child,
});

const fields = .{
    .arrow_function_expression = .{
        .params = .{.formal_parameters},
        .body = .{ .any, .function_body },
    },
    .formal_parameter = .{ .pattern = .{ .any, .ts_this_parameter } },
    .jsx_expression_container = .{ .expression = .{ .any, .jsx_empty_expression } },
    .function = .{
        .id = .{ .null, .binding_identifier },
        .params = .{.formal_parameters},
        .body = .{ .null, .function_body },
    },
    .formal_parameters = .{
        .items = .{ .formal_parameter, .ts_parameter_property },
        .rest = .{ .null, .binding_rest_element },
    },
    .array_expression = .{ .elements = .{.null} },
    .object_expression = .{ .properties = .{ .object_property, .spread_element } },
    .chain_expression = .{
        .expression = .{ .member_expression, .call_expression, .ts_non_null_expression },
    },
    .tagged_template_expression = .{ .quasi = .{.template_literal} },
    .yield_expression = .{ .argument = .{.null} },
    .meta_property = .{ .meta = .{.identifier_name}, .property = .{.identifier_name} },
    .class = .{
        .id = .{ .null, .binding_identifier },
        .super_class = .{.null},
        .super_type_arguments = instantiation,
        .implements = .{.ts_class_implements},
        .body = .{.class_body},
    },
    .class_body = .{
        .body = .{ .method_definition, .property_definition, .static_block, .ts_index_signature },
    },
    .method_definition = .{ .value = .{.function} },
    .property_definition = .{ .type_annotation = annotation, .value = .{.null} },
    .template_literal = .{ .quasis = .{.template_element} },
    .binding_identifier = pattern,
    .if_statement = .{ .alternate = .{.null} },
    .switch_statement = .{ .cases = .{.switch_case} },
    .switch_case = .{ .@"test" = .{.null} },
    .for_statement = .{ .init = .{.null}, .@"test" = .{.null}, .update = .{.null} },
    .break_statement = .{ .label = .{ .null, .label_identifier } },
    .continue_statement = .{ .label = .{ .null, .label_identifier } },
    .labeled_statement = .{ .label = .{.label_identifier} },
    .return_statement = .{ .argument = .{.null} },
    .try_statement = .{
        .block = .{.block_statement},
        .handler = .{ .null, .catch_clause },
        .finalizer = .{ .null, .block_statement },
    },
    .catch_clause = .{ .param = .{.null}, .body = .{.block_statement} },
    .variable_declaration = .{ .declarators = .{.variable_declarator} },
    .variable_declarator = .{ .init = .{.null} },
    .directive = .{ .expression = .{.string_literal} },
    .assignment_pattern = pattern,
    .binding_rest_element = pattern,
    .array_pattern = .{
        .elements = .{.null},
        .rest = .{ .null, .binding_rest_element },
        .type_annotation = annotation,
    },
    .object_pattern = .{
        .properties = .{.binding_property},
        .rest = .{ .null, .binding_rest_element },
        .type_annotation = annotation,
    },
    .import_expression = .{ .options = .{.null} },
    .import_declaration = .{
        .specifiers = .{
            .import_specifier,
            .import_default_specifier,
            .import_namespace_specifier,
        },
        .source = .{.string_literal},
        .attributes = .{.import_attribute},
    },
    .import_specifier = .{ .imported = names, .local = .{.binding_identifier} },
    .import_default_specifier = .{ .local = .{.binding_identifier} },
    .import_namespace_specifier = .{ .local = .{.binding_identifier} },
    .import_attribute = .{ .key = names, .value = .{.string_literal} },
    .export_named_declaration = .{
        .declaration = .{
            .null,
            .function,
            .class,
            .variable_declaration,
            .ts_type_alias_declaration,
            .ts_interface_declaration,
            .ts_enum_declaration,
            .ts_module_declaration,
            .ts_global_declaration,
            .ts_import_equals_declaration,
            .import_declaration,
        },
        .specifiers = .{.export_specifier},
        .source = .{ .null, .string_literal },
        .attributes = .{.import_attribute},
    },
    .export_all_declaration = .{
        .exported = .{ .null, .identifier_name, .string_literal },
        .source = .{.string_literal},
        .attributes = .{.import_attribute},
    },
    .export_specifier = .{
        .local = .{ .identifier_reference, .identifier_name, .string_literal },
        .exported = names,
    },
    .ts_type_reference = .{
        .type_name = .{ .identifier_reference, .ts_qualified_name, .this_expression },
    },
    .ts_qualified_name = .{ .right = .{.identifier_name} },
    .ts_import_type = .{
        .source = .{.string_literal},
        .options = .{ .null, .object_expression },
        .qualifier = .{ .null, .identifier_name, .ts_qualified_name },
    },
    .ts_type_parameter = .{
        .name = .{.binding_identifier},
        .constraint = .{.null},
        .default = .{.null},
    },
    .ts_type_parameter_declaration = .{ .params = .{.ts_type_parameter} },
    .ts_template_literal_type = .{ .quasis = .{.template_element} },
    .ts_named_tuple_member = .{ .label = .{.identifier_name} },
    .ts_infer_type = .{ .type_parameter = .{.ts_type_parameter} },
    .ts_function_type = .{
        .params = .{.formal_parameters},
        .return_type = .{.ts_type_annotation},
    },
    .ts_constructor_type = .{
        .params = .{.formal_parameters},
        .return_type = .{.ts_type_annotation},
    },
    .ts_type_predicate = .{
        .parameter_name = .{ .identifier_name, .ts_this_type },
        .type_annotation = annotation,
    },
    .ts_type_literal = .{ .members = signatures },
    .ts_mapped_type = .{
        .key = .{.binding_identifier},
        .name_type = .{.null},
        .type_annotation = .{.null},
    },
    .ts_property_signature = .{ .type_annotation = annotation },
    .ts_method_signature = signature,
    .ts_call_signature_declaration = signature,
    .ts_construct_signature_declaration = signature,
    .ts_index_signature = .{
        .parameters = .{.binding_identifier},
        .type_annotation = .{.ts_type_annotation},
    },
    .ts_type_alias_declaration = .{ .id = .{.binding_identifier} },
    .ts_interface_declaration = .{
        .id = .{.binding_identifier},
        .extends = .{.ts_interface_heritage},
        .body = .{.ts_interface_body},
    },
    .ts_interface_body = .{ .body = signatures },
    .ts_enum_declaration = .{ .id = .{.binding_identifier}, .body = .{.ts_enum_body} },
    .ts_enum_body = .{ .members = .{.ts_enum_member} },
    .ts_enum_member = .{
        .id = .{ .identifier_name, .string_literal, .template_literal },
        .initializer = .{.null},
    },
    .ts_module_declaration = .{
        .id = .{ .binding_identifier, .string_literal, .ts_qualified_name },
        .body = .{ .null, .ts_module_block },
    },
    .ts_global_declaration = .{ .id = .{.identifier_name}, .body = .{.ts_module_block} },
    .ts_parameter_property = .{ .parameter = .{ .binding_identifier, .assignment_pattern } },
    .ts_this_parameter = .{ .type_annotation = annotation },
    .ts_instantiation_expression = .{ .type_arguments = .{.ts_type_parameter_instantiation} },
    .ts_namespace_export_declaration = .{ .id = .{.identifier_name} },
    .ts_import_equals_declaration = .{
        .id = .{.binding_identifier},
        .module_reference = .{
            .ts_external_module_reference,
            .identifier_reference,
            .ts_qualified_name,
        },
    },
    .ts_external_module_reference = .{ .expression = .{.string_literal} },
    .jsx_element = .{
        .opening_element = .{.jsx_opening_element},
        .children = jsx_children,
        .closing_element = .{ .null, .jsx_closing_element },
    },
    .jsx_opening_element = .{
        .name = jsx_names,
        .attributes = .{ .jsx_attribute, .jsx_spread_attribute },
    },
    .jsx_closing_element = .{ .name = jsx_names },
    .jsx_fragment = .{
        .opening_fragment = .{.jsx_opening_fragment},
        .children = jsx_children,
        .closing_fragment = .{.jsx_closing_fragment},
    },
    .jsx_namespaced_name = .{ .namespace = .{.jsx_identifier}, .name = .{.jsx_identifier} },
    .jsx_member_expression = .{
        .object = .{ .jsx_identifier, .jsx_member_expression },
        .property = .{.jsx_identifier},
    },
    .jsx_attribute = .{
        .name = .{ .jsx_identifier, .jsx_namespaced_name },
        .value = .{
            .null,
            .string_literal,
            .jsx_expression_container,
            .jsx_element,
            .jsx_fragment,
        },
    },
    .dialect = .{ .children = .{ .null, .any } },
};

pub const QueryName = enum { none, root, left, right };

const query_names = .{
    .ts_type_query = .{ .expr_name = QueryName.root },
    .ts_qualified_name = .{ .left = QueryName.left, .right = QueryName.right },
};

pub const Field = struct {
    nullable: bool = false,
    open: bool = true,
    tags: []const Tag = &.{},
    query_name: QueryName = .none,

    pub fn queryTag(comptime field: Field) ?Tag {
        return if (field.query_name == .right) .private_identifier else null;
    }

    pub inline fn allows(comptime field: Field, tag: u8) bool {
        const closed = structural.bits;
        if (field.open and tag < closed.capacity() and !closed.isSet(tag)) return true;
        inline for (field.tags) |allowed| if (@backingInt(allowed) == tag) return true;
        return dialect.bound;
    }
};

pub fn of(comptime tag: []const u8, comptime name: []const u8) Field {
    comptime {
        const query = if (@hasField(@TypeOf(query_names), tag)) @field(query_names, tag) else .{};
        var field: Field = .{
            .query_name = if (@hasField(@TypeOf(query), name)) @field(query, name) else .none,
        };
        const rules = if (@hasField(@TypeOf(fields), tag)) @field(fields, tag) else .{};
        const kinds = if (@hasField(@TypeOf(rules), name))
            @field(rules, name)
        else if (@hasField(@TypeOf(by_name), name))
            @field(by_name, name)
        else
            return field;
        var open = false;
        for (kinds) |kind| {
            if (kind == .null) {
                field.nullable = true;
            } else if (kind == .any) {
                open = true;
            } else {
                field.tags = field.tags ++ &[_]Tag{kind};
            }
        }
        field.open = open or field.tags.len == 0;
        return field;
    }
}

comptime {
    @setEvalBranchQuota(100_000);
    for (@typeInfo(@TypeOf(fields)).@"struct".field_names) |tag| {
        std.debug.assert(@hasField(ast.NodeData, tag));
        const T = @FieldType(ast.NodeData, tag);
        for (@typeInfo(@TypeOf(@field(fields, tag))).@"struct".field_names) |name| {
            const Child = @FieldType(T, name);
            std.debug.assert(Child == ast.NodeIndex or Child == ast.IndexRange);
        }
    }
}

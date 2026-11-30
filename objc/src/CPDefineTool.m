/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *--------------------------------------------------------------------------------------------*/

#import "CPDefineTool.h"

NSDictionary<NSString *, id> *CPDefineTool(
    NSString *name,
    NSString * _Nullable description,
    NSDictionary<NSString *, id> * _Nullable parameters,
    CPToolHandler handler
) {
    NSMutableDictionary *tool = [NSMutableDictionary dictionary];
    tool[@"name"] = name;
    if (description) tool[@"description"] = description;
    if (parameters) tool[@"parameters"] = parameters;
    tool[@"_handler"] = [handler copy];
    return [tool copy];
}

NSDictionary<NSString *, id> *CPDefineSimpleTool(
    NSString *name,
    NSString * _Nullable description,
    CPToolHandler handler
) {
    return CPDefineTool(name, description, nil, handler);
}

NSDictionary<NSString *, id> *CPIdempotentTool(NSDictionary<NSString *, id> *tool) {
    NSMutableDictionary *marked = [tool mutableCopy];
    marked[@"idempotent"] = @YES;
    return [marked copy];
}

NSDictionary<NSString *, id> *CPDefineCommand(
    NSString *name,
    NSString * _Nullable description,
    CPCommandHandler handler
) {
    NSMutableDictionary *command = [NSMutableDictionary dictionary];
    command[@"name"] = name;
    if (description) command[@"description"] = description;
    command[@"_handler"] = [handler copy];
    return [command copy];
}

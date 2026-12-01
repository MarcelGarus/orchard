//! Host-owned notebook documents and their Yam runtime interface.
const std = @import("std");
const Heap = @import("heap.zig");
const Vm = @import("vm.zig");
const loader = @import("object_loader.zig");
const Obj = Heap.Obj;
const Allocator = std.mem.Allocator;

pub const Chapter = struct { title: []const u8, children: []const Cell };
pub const Cell = union(enum) { text: []const u8, code: []const u8, chapter: Chapter, eval: []const u8, tool: ToolCell };
pub const ToolCell = struct { tool: []const u8, input: []const u8 };
pub const Notebook = struct { root: Chapter };
const max_depth = 512;
const Error = Allocator.Error || error{ InvalidNotebook, InvalidTitle, InvalidNotebookObject, NotebookTooDeep };

/// Compiler libraries are lists of [name, function] entries.
pub fn lookup(library: Obj, name: []const u8) !Obj {
    if (!library.is_inner()) return error.InvalidCompilerLibrary;
    for (library.children()) |entry| {
        if (!entry.is_inner() or entry.size() != 2 or !entry.child(0).is_leaf())
            return error.InvalidCompilerLibrary;
        if (std.mem.eql(u8, Heap.get_symbol(entry.child(0)), name))
            return entry.child(1);
    }
    return error.MissingCompilerExport;
}

pub fn run_notebook(vm: anytype, compiler_image: []const u8, source: []const u8) !Obj {
    var arena = std.heap.ArenaAllocator.init(vm.ally);
    defer arena.deinit();
    const ally = arena.allocator();
    const notebook = try parse(ally, source);
    const document = try encode(ally, vm.heap, notebook.root);
    const checkpoint = vm.heap.checkpoint();
    const library = try loader.load(ally, vm.heap, compiler_image);
    const entry = try Vm.call_for_value(vm, try lookup(library, "compile_yam"), &.{document});
    const compiled = try vm.garbage_collect(checkpoint, entry);
    const app = try Vm.call_for_value_reporting(vm, compiled, &.{document}, report_crash);
    if (!app.is_inner() or app.size() != 2) return error.ExpectedApp;
    return vm.garbage_collect(checkpoint, app);
}

/// A crash during Yam execution carries the same [Type, value] pair as any
/// other Dynamic. The bootstrap compiler reports its own errors through Olive.
pub fn report_crash(context: []const u8, payload: Obj) void {
    if (payload.is_inner() and payload.size() == 2) {
        const type_ = payload.child(0);
        const value = payload.child(1);
        if (type_.is_inner() and type_.size() == 2 and type_.child(1).is_leaf()) {
            const name = Heap.get_symbol(type_.child(1));
            if (std.mem.eql(u8, name, "String") and value.is_leaf()) {
                std.debug.print("{s} crashed: {s}\n", .{ context, Heap.get_symbol(value) });
            } else {
                std.debug.print("{s} crashed with {s}: {f}\n", .{ context, name, value });
            }
            return;
        }
    }
    Vm.report_crash(context, payload);
}

const Line = struct {
    text: []const u8,
    indentation: usize,
    newline: bool,
    fn blank(self: Line) bool {
        return self.indentation == self.text.len;
    }
};
const Parser = struct {
    allocator: Allocator,
    lines: []const Line,
    at: usize = 0,
    fn skipBlank(self: *Parser) void {
        while (self.at < self.lines.len and self.lines[self.at].blank()) self.at += 1;
    }
    fn chapter(self: *Parser, depth: usize) Error!Chapter {
        if (depth > max_depth) return error.NotebookTooDeep;
        const line = self.lines[self.at];
        const header = line.text[line.indentation..];
        const title = if (std.mem.eql(u8, header, "chapter")) "" else if (std.mem.startsWith(u8, header, "chapter ")) header[8..] else return error.InvalidNotebook;
        try validateTitle(title);
        self.at += 1;
        self.skipBlank();
        var children: std.ArrayList(Cell) = .empty;
        const child_indent = if (self.at < self.lines.len) self.lines[self.at].indentation else 0;
        while (self.at < self.lines.len) {
            const child_line = self.lines[self.at];
            if (child_line.indentation <= line.indentation) break;
            if (child_line.indentation != child_indent) return error.InvalidNotebook;
            const child_header = child_line.text[child_indent..];
            if (std.mem.eql(u8, child_header, "chapter") or std.mem.startsWith(u8, child_header, "chapter ")) {
                try children.append(self.allocator, .{ .chapter = try self.chapter(depth + 1) });
            } else {
                const kind = std.meta.stringToEnum(std.meta.Tag(Cell), std.mem.trimEnd(u8, child_header, " \t")) orelse return error.InvalidNotebook;
                if (kind == .chapter) return error.InvalidNotebook;
                self.at += 1;
                try children.append(self.allocator, switch (kind) {
                    inline .text, .code, .eval => |tag| @unionInit(Cell, @tagName(tag), try self.body(child_indent, tag == .text)),
                    .tool => .{ .tool = try self.toolCell(child_indent) },
                    .chapter => unreachable,
                });
            }
            self.skipBlank();
        }
        return .{ .title = title, .children = children.items };
    }

    fn body(self: *Parser, header_indent: usize, flatten: bool) Error![]const u8 {
        const start = self.at;
        var indentation: usize = std.math.maxInt(usize);
        while (self.at < self.lines.len) : (self.at += 1) {
            const line = self.lines[self.at];
            if (!line.blank()) {
                if (line.indentation <= header_indent) break;
                indentation = @min(indentation, line.indentation);
            }
        }
        var contents: std.ArrayList(u8) = .empty;
        for (self.lines[start..self.at]) |line| {
            try contents.appendSlice(self.allocator, line.text[@min(indentation, line.indentation)..]);
            if (line.newline) try contents.append(self.allocator, '\n');
        }
        if (contents.items.len > 0 and contents.items[contents.items.len - 1] == '\n') contents.items.len -= 1;
        if (flatten) for (contents.items) |*byte| {
            if (byte.* == '\n') byte.* = ' ';
        };
        return contents.items;
    }

    fn toolCell(self: *Parser, header_indent: usize) Error!ToolCell {
        const start = self.at;
        self.skipBlank();
        if (self.at < self.lines.len) {
            const line = self.lines[self.at];
            const field_indent = line.indentation;
            const field = std.mem.trimEnd(u8, line.text[field_indent..], " \t");
            if (field_indent > header_indent and (std.mem.eql(u8, field, "tool") or std.mem.eql(u8, field, "using"))) {
                self.at += 1;
                const expression = try self.body(field_indent, false);
                if (self.at >= self.lines.len) return error.InvalidNotebook;
                const input = self.lines[self.at];
                if (input.indentation != field_indent or !std.mem.eql(u8, std.mem.trimEnd(u8, input.text[field_indent..], " \t"), "input"))
                    return error.InvalidNotebook;
                self.at += 1;
                return .{ .tool = expression, .input = try self.body(field_indent, false) };
            }
        }
        self.at = start;
        return .{ .tool = try self.body(header_indent, false), .input = "" };
    }
};

/// Returned strings/slices belong to allocator, or borrow source. An arena fits
/// the document lifetime and also reclaims partial allocations on parse errors.
pub fn parse(allocator: Allocator, source: []const u8) Error!Notebook {
    if (std.mem.indexOfScalar(u8, source, 0) != null) return error.InvalidNotebook;
    var lines: std.ArrayList(Line) = .empty;
    defer lines.deinit(allocator);
    var at: usize = 0;
    while (at < source.len) {
        const start = at;
        while (at < source.len and source[at] != '\n') at += 1;
        const newline = at < source.len;
        var end = at;
        if (newline) at += 1;
        if (end > start and source[end - 1] == '\r') end -= 1;
        const content = source[start..end];
        var indentation: usize = 0;
        while (indentation < content.len and content[indentation] == ' ') indentation += 1;
        if (indentation < content.len and content[indentation] == '\t') return error.InvalidNotebook;
        try lines.append(allocator, .{ .text = content, .indentation = indentation, .newline = newline });
    }
    var parser = Parser{ .allocator = allocator, .lines = lines.items };
    parser.skipBlank();
    if (parser.at == lines.items.len or lines.items[parser.at].indentation != 0) return error.InvalidNotebook;
    const root = try parser.chapter(0);
    parser.skipBlank();
    if (parser.at != lines.items.len) return error.InvalidNotebook;
    return .{ .root = root };
}

fn validateTitle(title: []const u8) Error!void {
    if (std.mem.indexOfAny(u8, title, "\r\n\x00") != null) return error.InvalidTitle;
}
fn indent(out: *std.ArrayList(u8), allocator: Allocator, depth: usize) Error!void {
    try out.appendNTimes(allocator, ' ', depth * 2);
}
fn writeTextLine(out: *std.ArrayList(u8), allocator: Allocator, text: []const u8, depth: usize) Error!void {
    const width = @max(1, 80 -| (depth * 2));
    var remaining = text;
    while (remaining.len > width) {
        // Replace one space with a line break: parsing rejoins it as a space.
        // Leave unbroken words intact rather than changing their contents.
        const limit = @min(remaining.len, width + 1);
        const at = std.mem.lastIndexOfScalar(u8, remaining[0..limit], ' ') orelse
            if (std.mem.indexOfScalar(u8, remaining[limit..], ' ')) |next| limit + next else break;
        if (at == 0) break;
        try indent(out, allocator, depth);
        try out.appendSlice(allocator, remaining[0..at]);
        try out.append(allocator, '\n');
        remaining = remaining[at + 1 ..];
    }
    if (remaining.len != 0) try indent(out, allocator, depth);
    try out.appendSlice(allocator, remaining);
    try out.append(allocator, '\n');
}
fn serializeChapter(out: *std.ArrayList(u8), allocator: Allocator, chapter: Chapter, depth: usize) Error!void {
    if (depth > max_depth) return error.NotebookTooDeep;
    try validateTitle(chapter.title);
    try indent(out, allocator, depth);
    try out.appendSlice(allocator, "chapter ");
    try out.appendSlice(allocator, chapter.title);
    try out.append(allocator, '\n');
    for (chapter.children) |cell| switch (cell) {
        .chapter => |child| try serializeChapter(out, allocator, child, depth + 1),
        .tool => |tool| {
            try indent(out, allocator, depth + 1);
            try out.appendSlice(allocator, "tool\n");
            try serializeBody(out, allocator, depth + 2, "tool", tool.tool);
            try serializeBody(out, allocator, depth + 2, "input", tool.input);
        },
        .text, .code, .eval => |content| try serializeBody(out, allocator, depth + 1, @tagName(cell), content),
    };
}
fn serializeBody(out: *std.ArrayList(u8), allocator: Allocator, depth: usize, tag: []const u8, content: []const u8) Error!void {
    if (std.mem.indexOfScalar(u8, content, 0) != null) return error.InvalidNotebook;
    try indent(out, allocator, depth);
    try out.appendSlice(allocator, tag);
    try out.append(allocator, '\n');
    if (content.len == 0) return;
    var lines = std.mem.splitScalar(u8, content, '\n');
    while (lines.next()) |line| {
        if (std.mem.eql(u8, tag, "text")) {
            try writeTextLine(out, allocator, line, depth + 1);
        } else {
            if (line.len != 0) try indent(out, allocator, depth + 1);
            try out.appendSlice(allocator, line);
            try out.append(allocator, '\n');
        }
    }
}

pub fn serialize(allocator: Allocator, notebook: Notebook) Error![]u8 {
    var output: std.ArrayList(u8) = .empty;
    errdefer output.deinit(allocator);
    try serializeChapter(&output, allocator, notebook.root, 0);
    return output.toOwnedSlice(allocator);
}

/// Chapter = [children, title], ToolCell = [input, tool], Cell = [variant name, payload].
pub fn encode(allocator: Allocator, heap: *Heap, chapter: Chapter) Error!Obj {
    return encodeChapter(allocator, heap, chapter, 0);
}
fn encodeChapter(allocator: Allocator, heap: *Heap, chapter: Chapter, depth: usize) Error!Obj {
    if (depth > max_depth) return error.NotebookTooDeep;
    try validateTitle(chapter.title);
    // Build children first: the collector relies on references pointing backward.
    var children: std.ArrayList(Obj) = .empty;
    defer children.deinit(allocator);
    for (chapter.children) |cell| {
        const payload = switch (cell) {
            .text, .code, .eval => |content| try heap.new_symbol(content),
            .tool => |tool| try heap.new_inner(&.{ try heap.new_symbol(tool.input), try heap.new_symbol(tool.tool) }),
            .chapter => |child| try encodeChapter(allocator, heap, child, depth + 1),
        };
        try children.append(allocator, try heap.new_inner(&.{ try heap.new_symbol(@tagName(cell)), payload }));
    }
    return heap.new_inner(&.{ try heap.new_inner(children.items), try heap.new_symbol(chapter.title) });
}
fn inner(obj: Obj, length: ?usize) Error!void {
    if (!obj.is_inner() or (length != null and obj.size() != length.?)) return error.InvalidNotebookObject;
}
fn string(allocator: Allocator, obj: Obj) Error![]const u8 {
    if (!obj.is_leaf()) return error.InvalidNotebookObject;
    const value = Heap.get_symbol(obj);
    if (std.mem.indexOfScalar(u8, value, 0) != null) return error.InvalidNotebookObject;
    return allocator.dupe(u8, value);
}
pub fn decode(allocator: Allocator, obj: Obj) Error!Notebook {
    return .{ .root = try decodeChapter(allocator, obj, 0) };
}
fn decodeChapter(allocator: Allocator, obj: Obj, depth: usize) Error!Chapter {
    if (depth > max_depth) return error.NotebookTooDeep;
    try inner(obj, 2);
    const title = try string(allocator, obj.child(1));
    try validateTitle(title);
    const list = obj.child(0);
    try inner(list, null);
    const children = try allocator.alloc(Cell, list.size());
    for (list.children(), children) |value, *child| {
        try inner(value, 2);
        const tag = value.child(0).symbol_as_enum(std.meta.Tag(Cell)) orelse return error.InvalidNotebookObject;
        child.* = switch (tag) {
            .text => .{ .text = try string(allocator, value.child(1)) },
            .code => .{ .code = try string(allocator, value.child(1)) },
            .chapter => .{ .chapter = try decodeChapter(allocator, value.child(1), depth + 1) },
            .eval => .{ .eval = try string(allocator, value.child(1)) },
            .tool => blk: {
                const tool = value.child(1);
                try inner(tool, 2);
                break :blk .{ .tool = .{ .input = try string(allocator, tool.child(0)), .tool = try string(allocator, tool.child(1)) } };
            },
        };
    }
    return .{ .title = title, .children = children };
}

pub fn save(dir: std.Io.Dir, io: std.Io, path: []const u8, allocator: Allocator, notebook: Notebook) !void {
    const source = try serialize(allocator, notebook);
    defer allocator.free(source);
    var file = try dir.createFileAtomic(io, path, .{ .replace = true });
    defer file.deinit(io);
    var buffer: [4096]u8 = undefined;
    var writer = file.file.writer(io, &buffer);
    try writer.interface.writeAll(source);
    try writer.interface.flush();
    try file.file.sync(io);
    try file.replace(io);
}

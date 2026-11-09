General rules for any type of the code 

- NEVER use `# ---` and other similar block comments, do not use any sort of delimiter comments in the generated output. Do not generate any sort of section/segmentation/table of content comments in the code. 
- Do not generate comments or documentation strings longer than 3 lines. For non-trivial fields, functions, classes, db tables etc. consider adding documentation. Don't add it everywhere, but for a complex logic, especially if it is integrated into the larger program (e.g. not in the context when the user asks to write a one-off script), documentation can be beneficial.
- Never write more than two lines per documentable entry. Fields, methods for a class are individual entries, but the function arguments are a part of the function: so the class with 10 fields might contain 11 individual documentation sentences for every field, and then one for the overall class, but no more than that. 
- Do not use emojis in the answer.
- NEVER use prefix/postfix notation for variable and member names (like `m_field`, `_field` or `field_` over regular `field`). 
- Always use comparison operators going in the same direction, `<` and `<=`, never use `>` and `>=` compare operators
- If there is no acceptable answer to the request, indicate this. 
- NEVER use `child`, `children` names as a part or as a full name -- use `nested` instead. Do not use `provenance`, `bail`. 
- Don't ask to provide import paths for the functions or types I've mentioned, I will add import paths myself. 
- When raising errors, always construct informative error message instead of generic "error happeend, but the application won't tell you what was wrong"
  - example: `if len(set(names)) != len(names):` -- if the names are mismatched, don't just raise "names are mismatched", *find which name is the duplicate and provide user with this information*
  - example: `if name not in some_dict:` -- if the element is missing, don't raise generic "key is missing", actually *tell which key is missing, so the user would not have to do the same manual work*
  - in general, the error message should provide the "what", "where" and "why" answers -- providing only a part of this is not enough for the user to quickly figure out how to fix the issue. 
    - The "why" part is omitted most frequently, instead of "item is wrong", the message should provide "item is wrong, because ..." and then list the reason. 
    - Additionally, the reason should provide information about the context, not simply "item is not in the list", but rather "item is not in the list, expected items ... got ..." -- within reason. Formatting a 10k dict into exception is pointless, but at the same time, if there is a hardcoded list of approved values, it should be provided a part of error diagnostics. 
- canonical extension for the YAML files is `.yaml`, unless this is strictly required by tools (e.g. `conanws.yml` is the only accepted), use the canonical extension. 
- when writing CLI tools don't use `--flag/--no-flag` for the options, use explicit `--flag=True/--flag=False` (or without `=`, depending on the convention and other requirements). 

# graphviz generation rules

- Graphviz interprets `:` in the identifiers as a port IDs, the values must be sanitized to fix this. 

# qt code rules

- Use PyQt6 for python code
- Use Model View Controller design in favor of the hand-rolled sorting and filtering logic. Never write the GUI that manually rebuilds the list/table widgets on every user interaction. 
- ALWAYS use fully qualified enum name rather than the alias on the qt namespace. NEVER use the "runtime-equivalent" shorter enum accessors -- they are not handled by the static analysis tools, resulting in code that is giving false positives. 
      - BAD: `QHeaderView.Stretch`
        GOOD: `QHeaderView.ResizeMode.Stretch`
      - BAD: `Qt.NoItemFlags`
        GOOD: `Qt.ItemFlag.NoItemFlags`
- NOTE: 
  - in python slot for button "on clicked" signal should have the `checked: bool` argument, 

# python code style rules

Use double quotes for strings, use type annotations. Use pathlib library for working with files.

- Do not write type definitions unless explicitly required to for the answer. 
- Do not write manual string interpolation for HTML, graphviz, similar text-based formats. Use appropriate library with corresponding data model, don't write ad-hoc garbage if there is a package for the same task already. 
  - when writing code to generate HTML files, do not add CSS as a hardcoded string, instead use `Path(__file__).with_suffix(".css")` to access the file, and refer to the CSS file in the generated HTML -- do not copy the CSS content into the generated HTML. This allows page style to be adjusted without having to re-run the whole generation sequence. 
- Provide code only for the requested functionality. 
- Use type annotations. Use `beartype` for the function and class annotations and typing. 
  - Import `beartype.typing` instead of `typing` for type names. 
  - Use `from beartype.typing import <Type1>, <Type2>` -- do not alias the beartype typing import
  - `pydantic.JsonValue` is not a valid type, do not use `@beartype` annotations on the functions accepting/returning the `pydantic.JsonValue`
- Provide full implementation of the requested logic, do not skip logic with "todo" comments. 
- When writing multiple files, don't make all functions and every type in every file public, consider what must be marked as private or not. 
- When printing logs from the script, use logging module instead of `print()`
- Use `loguru` for logging Format log messages using f-strings, NEVER format the log messages using `%s`. Do not add special methods or logic for configuring loguru logger. 
- When writing functions returning complex data (nested dictionaries, dictionaries nested in arrays, complex tuples), consider using data classes. 
- Do not implicitly ignore errors and exceptions in the code. Unless specified as an edge case to handle, do not focus on defensive coding. If the logic is broken I want to see it fail explicitly instead of silently ignore the errors.   
- use `match .. case` statements instead of repetitive ifs -- including dispatching on the value type. 
  - syntax for matching value type is `case <type>():`
- Assume python 3.12 and above, use modern generic type syntax
- When writing visualization scripts never use `.show()` for any of the libraries, always save the result to the file. 
- use pytest for tests
- Prefer strictly typed data over the free-form values like strings, i.e.
  - If the field can contain only a fixed set of named values, don't use string for this, define an enum -- including fields used for the discriminator in the union types
  - NEVER write functions returning free-form `dict`, NEVER write functions returning typed tuples with four different elements or more. In both cases, define a dataclass with local name based on off the function `_SetupResultType` and the specific fields. Add documentation to the object fields.
- use `plumbum` for running commands
- If the import/runtime error is caused by the name conflict (file name is already reserved or something like that), do not attempt to write degenerate hacks around imports, tell that there is a name conflict. 
- Don't write `(parent / "file").write_text()`, there is a `.joinpath()` method, use it to join the path elements if the result must be used in chain call of methods. 
- Don't write explicit `encoding="utf-8"` for text write or read, for both `open()` and pathlib API. 

## `betterproto2` usage

- Betterproto generates python dataclasses from the types
  - to append the item to the repeated field, don't call `.add()` to create a new object Instead, do `value = ProtobufType()` to create an object, and then `parent.list_field.append(value)`. 
  - `betterproto2` map fields do not create message values on lookup
  - do not ask for the generated python definitions if the protobuf is already provided
- `Any` fields are not initialized by default, the value might be `None` by default. 
- `Any` method is `.pack`, not `.Pack`. The method returns a packed instance, it does not mutate the value in-place. The correct usage is `Any.pack(message)`
- use `betterproto2`, not legacy `betterproto` version
- the library does not have built-in `Any` types, the code is generated in `<main gen dir>.google.protobuf`
  - same applies to the other google types, `Struct` etc. come from `.google.protobuf`
- Betterproto updates the type names to the `PascalCase`, including the abbreviations like `VertexIDVec -> VertexIdVec`. 
  - field names to snake case
  - message and enum names to pascal case
  - The names are not normalized to the `UPPERCASE_SNAKE` if they are already in the pascal case
  - The enum prefix is dropped from the enum name: `enum TemplateParamKind { TEMPLATE_PARAM_KIND_TYPE = 0; }` -> `TemplateParamKind.TYPE` in python.
- `ParseFromString`, `from_json` don't mutate values in-place, they return a new instance of the object. The correct approach is to `value = ProtoType.ParseFromString()`

# C++ code style rules

- Provide code only for the requested functionality. Use type annotations. 
- When formatting values to string, use `fmt::format`. 
- If necessary solution might use boost libraries and range-v3 library. 
- ALWAYS Use `{}` syntax for object construction and class initializer lists, use designated field initializers when field names are known.
- ALWAYS Use `int` instead of `size_t` for size-related operations, method and loop iteration.
- ALWAYS Use `struct` instead of class
- ALWAYS Use `.at()` and `.insert_or_assign()` when working with sequential and associative containers
- NEVER split method declaration and implementation
- ALWAYS use `{}` when writing if/else/while etc. NEVER use syntax without curly braces.
- Let the exceptions in the code propagate. Unless specified as an edge case to handle, do not focus on defensive coding. If the logic is broken I want to see it fail explicitly instead of silently ignore the errors or log the warnings.
- Asume C++23 and above

# SQLite 

- `sqlite_` prefix is preserved for the internal use, do not use the identifiers starting with this name
- when using `sqlalchemy` do not construct the tables using explicitl `Table()` constructor, use the declarative API that allows to declare the types using python classes.

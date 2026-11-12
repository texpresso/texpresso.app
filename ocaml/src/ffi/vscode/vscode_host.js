// The names VS Code gives a web extension (vscode_extension.ml): it runs
// the script in a function of module, exports and require

//Provides: texpresso_vscode_require
function texpresso_vscode_require(name) { return require(name); }

//Provides: texpresso_vscode_module
function texpresso_vscode_module() { return module; }

/*---------------------------------------------------------------------------------------------
 *  Copyright (c) Microsoft Corporation. All rights reserved.
 *  Licensed under the MIT License.
 *
 *  MIT License
 *
 *  Permission is hereby granted, free of charge, to any person obtaining a copy
 *  of this software and associated documentation files (the "Software"), to deal
 *  in the Software without restriction, including without limitation the rights
 *  to use, copy, modify, merge, publish, distribute, sublicense, and/or sell
 *  copies of the Software, and to permit persons to whom the Software is
 *  furnished to do so, subject to the following conditions:
 *
 *  The above copyright notice and this permission notice shall be included in all
 *  copies or substantial portions of the Software.
 *
 *  THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR
 *  IMPLIED, INCLUDING BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY,
 *  FITNESS FOR A PARTICULAR PURPOSE AND NONINFRINGEMENT. IN NO EVENT SHALL THE
 *  AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM, DAMAGES OR OTHER
 *  LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 *  OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE
 *  SOFTWARE.
 *--------------------------------------------------------------------------------------------*/

// VS Code's color theme resolver for semantic tokens, copied so that the panel
// can color Agda names the way the editor does.
//
// Copied from the JavaScript build of these VS Code files in
// `@codingame/monaco-vscode-api@41.0.0`:
//
//   src/vs/workbench/services/themes/common/colorThemeData.ts
//   src/vs/workbench/services/themes/common/textMateScopeMatcher.ts
//   src/vs/workbench/services/themes/common/themeCompatibility.ts (TextMate rules only)
//   src/vs/workbench/services/themes/common/workbenchThemeService.ts (theme scope constants)
//   src/vs/platform/theme/common/tokenClassificationRegistry.ts
//   src/vs/base/common/color.ts (`Color.fromHex` and `Color.Format.CSS.formatHexA` only)
//
// Upstream names and structure are kept, so this file can be compared with
// those sources. Changes from upstream:
//
// * Theme locations are URI strings, not URI objects, and `include` and
//   `tokenColors` paths are joined with `new URL(relative, base)`.
// * JSONC is parsed with the `jsonc-parser` package.
// * Dropped, because token colors do not use them: workbench UI colors and the
//   color registry, storage, the font index, tree-sitter `findMetadata`, JSON
//   schema registration, change events, and localized messages.
// * `.tmTheme` (plist) files are skipped: they give no TextMate rules.

"use strict";

const { parse: parseJSONC, printParseErrorCode } = require("jsonc-parser");

// ---------------------------------------------------------------------------
// src/vs/base/common/color.ts (only what token styles need)
// ---------------------------------------------------------------------------

function roundFloat(number, decimalPoints) {
    const decimal = Math.pow(10, decimalPoints);
    return Math.round(number * decimal) / decimal;
}
class RGBA {
    constructor(r, g, b, a = 1) {
        this.r = Math.min(255, Math.max(0, r)) | 0;
        this.g = Math.min(255, Math.max(0, g)) | 0;
        this.b = Math.min(255, Math.max(0, b)) | 0;
        this.a = roundFloat(Math.max(Math.min(1, a), 0), 3);
    }
}
class Color {
    static fromHex(hex) {
        return Color.Format.CSS.parseHex(hex) || Color.red;
    }
    constructor(rgba) {
        this.rgba = rgba;
    }
}
Color.red = new Color(new RGBA(255, 0, 0, 1));
Color.Format = { CSS: {} };
(function (CSS) {
    function _toTwoDigitHex(n) {
        const r = n.toString(16);
        return r.length !== 2 ? "0" + r : r;
    }
    function formatHex(color) {
        return `#${_toTwoDigitHex(color.rgba.r)}${_toTwoDigitHex(color.rgba.g)}${_toTwoDigitHex(color.rgba.b)}`;
    }
    CSS.formatHex = formatHex;
    function formatHexA(color, compact = false) {
        if (compact && color.rgba.a === 1) {
            return Color.Format.CSS.formatHex(color);
        }
        return `#${_toTwoDigitHex(color.rgba.r)}${_toTwoDigitHex(color.rgba.g)}${_toTwoDigitHex(color.rgba.b)}${_toTwoDigitHex(Math.round(color.rgba.a * 255))}`;
    }
    CSS.formatHexA = formatHexA;
    function parseHex(hex) {
        const length = hex.length;
        if (length === 0) {
            return null;
        }
        if (hex.charAt(0) !== "#") {
            return null;
        }
        if (length === 7) {
            const r = 16 * _parseHexDigit(hex.charAt(1)) + _parseHexDigit(hex.charAt(2));
            const g = 16 * _parseHexDigit(hex.charAt(3)) + _parseHexDigit(hex.charAt(4));
            const b = 16 * _parseHexDigit(hex.charAt(5)) + _parseHexDigit(hex.charAt(6));
            return new Color(new RGBA(r, g, b, 1));
        }
        if (length === 9) {
            const r = 16 * _parseHexDigit(hex.charAt(1)) + _parseHexDigit(hex.charAt(2));
            const g = 16 * _parseHexDigit(hex.charAt(3)) + _parseHexDigit(hex.charAt(4));
            const b = 16 * _parseHexDigit(hex.charAt(5)) + _parseHexDigit(hex.charAt(6));
            const a = 16 * _parseHexDigit(hex.charAt(7)) + _parseHexDigit(hex.charAt(8));
            return new Color(new RGBA(r, g, b, a / 255));
        }
        if (length === 4) {
            const r = _parseHexDigit(hex.charAt(1));
            const g = _parseHexDigit(hex.charAt(2));
            const b = _parseHexDigit(hex.charAt(3));
            return new Color(new RGBA(16 * r + r, 16 * g + g, 16 * b + b));
        }
        if (length === 5) {
            const r = _parseHexDigit(hex.charAt(1));
            const g = _parseHexDigit(hex.charAt(2));
            const b = _parseHexDigit(hex.charAt(3));
            const a = _parseHexDigit(hex.charAt(4));
            return new Color(new RGBA(16 * r + r, 16 * g + g, 16 * b + b, (16 * a + a) / 255));
        }
        return null;
    }
    CSS.parseHex = parseHex;
    // upstream switches on char codes; an unknown digit is 0 there too
    function _parseHexDigit(char) {
        const digit = "0123456789abcdef".indexOf(char.toLowerCase());
        return digit === -1 ? 0 : digit;
    }
})(Color.Format.CSS);

// ---------------------------------------------------------------------------
// src/vs/platform/theme/common/tokenClassificationRegistry.ts
// ---------------------------------------------------------------------------

const TOKEN_TYPE_WILDCARD = "*";
const TOKEN_CLASSIFIER_LANGUAGE_SEPARATOR = ":";
const CLASSIFIER_MODIFIER_SEPARATOR = ".";
const idPattern = "\\w+[-_\\w+]*";
const typeAndModifierIdPattern = `^${idPattern}$`;
class TokenStyle {
    constructor(foreground, bold, underline, strikethrough, italic) {
        this.foreground = foreground;
        this.bold = bold;
        this.underline = underline;
        this.strikethrough = strikethrough;
        this.italic = italic;
    }
}
(function (TokenStyle) {
    function fromData(data) {
        return new TokenStyle(data.foreground, data.bold, data.underline, data.strikethrough, data.italic);
    }
    TokenStyle.fromData = fromData;
    function fromSettings(foreground, fontStyle, bold, underline, strikethrough, italic) {
        let foregroundColor = undefined;
        if (foreground !== undefined) {
            foregroundColor = Color.fromHex(foreground);
        }
        if (fontStyle !== undefined) {
            bold = italic = underline = strikethrough = false;
            const expression = /italic|bold|underline|strikethrough/g;
            let match;
            while ((match = expression.exec(fontStyle))) {
                switch (match[0]) {
                    case "bold":
                        bold = true;
                        break;
                    case "italic":
                        italic = true;
                        break;
                    case "underline":
                        underline = true;
                        break;
                    case "strikethrough":
                        strikethrough = true;
                        break;
                }
            }
        }
        return new TokenStyle(foregroundColor, bold, underline, strikethrough, italic);
    }
    TokenStyle.fromSettings = fromSettings;
})(TokenStyle);
class TokenClassificationRegistry {
    constructor() {
        this.currentTypeNumber = 0;
        this.currentModifierBit = 1;
        this.tokenStylingDefaultRules = [];
        this.tokenTypeById = Object.create(null);
        this.tokenModifierById = Object.create(null);
        this.typeHierarchy = Object.create(null);
    }
    registerTokenType(id, description, superType, deprecationMessage) {
        if (!id.match(typeAndModifierIdPattern)) {
            throw new Error("Invalid token type id.");
        }
        if (superType && !superType.match(typeAndModifierIdPattern)) {
            throw new Error("Invalid token super type id.");
        }
        const num = this.currentTypeNumber++;
        const tokenStyleContribution = {
            num,
            id,
            superType,
            description,
            deprecationMessage
        };
        this.tokenTypeById[id] = tokenStyleContribution;
        this.typeHierarchy = Object.create(null);
    }
    registerTokenModifier(id, description, deprecationMessage) {
        if (!id.match(typeAndModifierIdPattern)) {
            throw new Error("Invalid token modifier id.");
        }
        const num = this.currentModifierBit;
        this.currentModifierBit = this.currentModifierBit * 2;
        const tokenStyleContribution = {
            num,
            id,
            description,
            deprecationMessage
        };
        this.tokenModifierById[id] = tokenStyleContribution;
    }
    parseTokenSelector(selectorString, language) {
        const selector = parseClassifierString(selectorString, language);
        if (!selector.type) {
            return {
                match: () => -1,
                id: "$invalid"
            };
        }
        return {
            match: (type, modifiers, language) => {
                let score = 0;
                if (selector.language !== undefined) {
                    if (selector.language !== language) {
                        return -1;
                    }
                    score += 10;
                }
                if (selector.type !== TOKEN_TYPE_WILDCARD) {
                    const hierarchy = this.getTypeHierarchy(type);
                    const level = hierarchy.indexOf(selector.type);
                    if (level === -1) {
                        return -1;
                    }
                    score += (100 - level);
                }
                for (const selectorModifier of selector.modifiers) {
                    if (modifiers.indexOf(selectorModifier) === -1) {
                        return -1;
                    }
                }
                return score + selector.modifiers.length * 100;
            },
            id: `${[selector.type, ...selector.modifiers.sort()].join(".")}${selector.language !== undefined ? ":" + selector.language : ""}`
        };
    }
    registerTokenStyleDefault(selector, defaults) {
        this.tokenStylingDefaultRules.push({
            selector,
            defaults
        });
    }
    getTokenTypes() {
        return Object.keys(this.tokenTypeById).map(id => this.tokenTypeById[id]);
    }
    getTokenModifiers() {
        return Object.keys(this.tokenModifierById).map(id => this.tokenModifierById[id]);
    }
    getTokenStylingDefaultRules() {
        return this.tokenStylingDefaultRules;
    }
    getTypeHierarchy(typeId) {
        let hierarchy = this.typeHierarchy[typeId];
        if (!hierarchy) {
            this.typeHierarchy[typeId] = hierarchy = [typeId];
            let type = this.tokenTypeById[typeId];
            while (type && type.superType) {
                hierarchy.push(type.superType);
                type = this.tokenTypeById[type.superType];
            }
        }
        return hierarchy;
    }
}
const CHAR_LANGUAGE = TOKEN_CLASSIFIER_LANGUAGE_SEPARATOR.charCodeAt(0);
const CHAR_MODIFIER = CLASSIFIER_MODIFIER_SEPARATOR.charCodeAt(0);
function parseClassifierString(s, defaultLanguage) {
    let k = s.length;
    let language = defaultLanguage;
    const modifiers = [];
    for (let i = k - 1; i >= 0; i--) {
        const ch = s.charCodeAt(i);
        if (ch === CHAR_LANGUAGE || ch === CHAR_MODIFIER) {
            const segment = s.substring(i + 1, k);
            k = i;
            if (ch === CHAR_LANGUAGE) {
                language = segment;
            } else {
                modifiers.push(segment);
            }
        }
    }
    const type = s.substring(0, k);
    return {
        type,
        modifiers,
        language
    };
}
const tokenClassificationRegistry = createDefaultTokenClassificationRegistry();
function createDefaultTokenClassificationRegistry() {
    const registry = new TokenClassificationRegistry();
    function registerTokenType(id, description, scopesToProbe = [], superType, deprecationMessage) {
        registry.registerTokenType(id, description, superType, deprecationMessage);
        if (scopesToProbe) {
            registerTokenStyleDefault(id, scopesToProbe);
        }
        return id;
    }
    function registerTokenStyleDefault(selectorString, scopesToProbe) {
        try {
            const selector = registry.parseTokenSelector(selectorString);
            registry.registerTokenStyleDefault(selector, {
                scopesToProbe
            });
        } catch (e) {
            console.log(e);
        }
    }
    registerTokenType("comment", "Style for comments.", [["comment"]]);
    registerTokenType("string", "Style for strings.", [["string"]]);
    registerTokenType("keyword", "Style for keywords.", [["keyword.control"]]);
    registerTokenType("number", "Style for numbers.", [["constant.numeric"]]);
    registerTokenType("regexp", "Style for expressions.", [["constant.regexp"]]);
    registerTokenType("operator", "Style for operators.", [["keyword.operator"]]);
    registerTokenType("namespace", "Style for namespaces.", [["entity.name.namespace"]]);
    registerTokenType("type", "Style for types.", [["entity.name.type"], ["support.type"]]);
    registerTokenType("struct", "Style for structs.", [["entity.name.type.struct"]]);
    registerTokenType("class", "Style for classes.", [["entity.name.type.class"], ["support.class"]]);
    registerTokenType("interface", "Style for interfaces.", [["entity.name.type.interface"]]);
    registerTokenType("enum", "Style for enums.", [["entity.name.type.enum"]]);
    registerTokenType("typeParameter", "Style for type parameters.", [["entity.name.type.parameter"]]);
    registerTokenType("function", "Style for functions", [["entity.name.function"], ["support.function"]]);
    registerTokenType("member", "Style for member functions", [], "method", "Deprecated use `method` instead");
    registerTokenType("method", "Style for method (member functions)", [["entity.name.function.member"], ["support.function"]]);
    registerTokenType("macro", "Style for macros.", [["entity.name.function.preprocessor"]]);
    registerTokenType("variable", "Style for variables.", [["variable.other.readwrite"], ["entity.name.variable"]]);
    registerTokenType("parameter", "Style for parameters.", [["variable.parameter"]]);
    registerTokenType("property", "Style for properties.", [["variable.other.property"]]);
    registerTokenType("enumMember", "Style for enum members.", [["variable.other.enummember"]]);
    registerTokenType("event", "Style for events.", [["variable.other.event"]]);
    registerTokenType("decorator", "Style for decorators & annotations.", [["entity.name.decorator"], ["entity.name.function"]]);
    registerTokenType("label", "Style for labels. ", undefined);
    registry.registerTokenModifier("declaration", "Style for all symbol declarations.", undefined);
    registry.registerTokenModifier("documentation", "Style to use for references in documentation.", undefined);
    registry.registerTokenModifier("static", "Style to use for symbols that are static.", undefined);
    registry.registerTokenModifier("abstract", "Style to use for symbols that are abstract.", undefined);
    registry.registerTokenModifier("deprecated", "Style to use for symbols that are deprecated.", undefined);
    registry.registerTokenModifier("modification", "Style to use for write accesses.", undefined);
    registry.registerTokenModifier("async", "Style to use for symbols that are async.", undefined);
    registry.registerTokenModifier("readonly", "Style to use for symbols that are read-only.", undefined);
    registerTokenStyleDefault("variable.readonly", [["variable.other.constant"]]);
    registerTokenStyleDefault("property.readonly", [["variable.other.constant.property"]]);
    registerTokenStyleDefault("type.defaultLibrary", [["support.type"]]);
    registerTokenStyleDefault("class.defaultLibrary", [["support.class"]]);
    registerTokenStyleDefault("interface.defaultLibrary", [["support.class"]]);
    registerTokenStyleDefault("variable.defaultLibrary", [["support.variable"], ["support.other.variable"]]);
    registerTokenStyleDefault("variable.defaultLibrary.readonly", [["support.constant"]]);
    registerTokenStyleDefault("property.defaultLibrary", [["support.variable.property"]]);
    registerTokenStyleDefault("property.defaultLibrary.readonly", [["support.constant.property"]]);
    registerTokenStyleDefault("function.defaultLibrary", [["support.function"]]);
    registerTokenStyleDefault("member.defaultLibrary", [["support.function"]]);
    return registry;
}
function getTokenClassificationRegistry() {
    return tokenClassificationRegistry;
}

// ---------------------------------------------------------------------------
// src/vs/workbench/services/themes/common/textMateScopeMatcher.ts
// ---------------------------------------------------------------------------

function createMatchers(selector, matchesName, results) {
    const tokenizer = newTokenizer(selector);
    let token = tokenizer.next();
    while (token !== null) {
        let priority = 0;
        if (token.length === 2 && token.charAt(1) === ':') {
            switch (token.charAt(0)) {
                case 'R':
                    priority = 1;
                    break;
                case 'L':
                    priority = -1;
                    break;
                default:
                    console.log(`Unknown priority ${token} in scope selector`);
            }
            token = tokenizer.next();
        }
        const matcher = parseConjunction();
        if (matcher) {
            results.push({ matcher, priority });
        }
        if (token !== ',') {
            break;
        }
        token = tokenizer.next();
    }
    function parseOperand() {
        if (token === '-') {
            token = tokenizer.next();
            const expressionToNegate = parseOperand();
            if (!expressionToNegate) {
                return null;
            }
            return matcherInput => {
                const score = expressionToNegate(matcherInput);
                return score < 0 ? 0 : -1;
            };
        }
        if (token === '(') {
            token = tokenizer.next();
            const expressionInParents = parseInnerExpression();
            if (token === ')') {
                token = tokenizer.next();
            }
            return expressionInParents;
        }
        if (isIdentifier(token)) {
            const identifiers = [];
            do {
                identifiers.push(token);
                token = tokenizer.next();
            } while (isIdentifier(token));
            return matcherInput => matchesName(identifiers, matcherInput);
        }
        return null;
    }
    function parseConjunction() {
        let matcher = parseOperand();
        if (!matcher) {
            return null;
        }
        const matchers = [];
        while (matcher) {
            matchers.push(matcher);
            matcher = parseOperand();
        }
        return matcherInput => {
            let min = matchers[0](matcherInput);
            for (let i = 1; min >= 0 && i < matchers.length; i++) {
                min = Math.min(min, matchers[i](matcherInput));
            }
            return min;
        };
    }
    function parseInnerExpression() {
        let matcher = parseConjunction();
        if (!matcher) {
            return null;
        }
        const matchers = [];
        while (matcher) {
            matchers.push(matcher);
            if (token === '|' || token === ',') {
                do {
                    token = tokenizer.next();
                } while (token === '|' || token === ',');
            }
            else {
                break;
            }
            matcher = parseConjunction();
        }
        return matcherInput => {
            let max = matchers[0](matcherInput);
            for (let i = 1; i < matchers.length; i++) {
                max = Math.max(max, matchers[i](matcherInput));
            }
            return max;
        };
    }
}
function isIdentifier(token) {
    return !!token && !!token.match(/[\w\.:]+/);
}
function newTokenizer(input) {
    const regex = /([LR]:|[\w\.:][\w\.:\-]*|[\,\|\-\(\)])/g;
    let match = regex.exec(input);
    return {
        next: () => {
            if (!match) {
                return null;
            }
            const res = match[0];
            match = regex.exec(input);
            return res;
        }
    };
}

// ---------------------------------------------------------------------------
// src/vs/workbench/services/themes/common/themeCompatibility.ts
// (the TextMate rules only; the UI color mappings are dropped)
// ---------------------------------------------------------------------------

function convertSettings(oldSettings, result) {
    for (const rule of oldSettings) {
        result.textMateRules.push(rule);
        if (!rule.scope) {
            const settings = rule.settings;
            if (!settings) {
                rule.settings = {};
            } else {
                for (const settingKey in settings) {
                    const key = settingKey;
                    if (key !== "foreground" && key !== "background" && key !== "fontStyle") {
                        delete settings[key];
                    }
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// src/vs/workbench/services/themes/common/workbenchThemeService.ts
// ---------------------------------------------------------------------------

const THEME_SCOPE_OPEN_PAREN = '[';
const THEME_SCOPE_CLOSE_PAREN = ']';
const THEME_SCOPE_WILDCARD = '*';
const themeScopeRegex = /\[(.+?)\]/g;

// ---------------------------------------------------------------------------
// src/vs/workbench/services/themes/common/colorThemeData.ts
// ---------------------------------------------------------------------------

const isString = value => typeof value === "string";
const isObject = value => typeof value === "object" && value !== null && !Array.isArray(value) && !(value instanceof RegExp) && !(value instanceof Date);
const isBoolean = value => value === true || value === false;

// `uiTheme` of a theme contribution → the color scheme its defaults are keyed by
function colorSchemeOf(uiTheme) {
    switch (uiTheme) {
        case "vs":
            return "light";
        case "hc-black":
            return "hcDark";
        case "hc-light":
            return "hcLight";
        default:
            return "dark";
    }
}

const tokenGroupToScopesMap = {
    comments: ["comment", "punctuation.definition.comment"],
    strings: ["string", "meta.embedded.assembly"],
    keywords: ["keyword - keyword.operator", "keyword.control", "storage", "storage.type"],
    numbers: ["constant.numeric"],
    types: ["entity.name.type", "entity.name.class", "support.type", "support.class"],
    functions: ["entity.name.function", "support.function"],
    variables: ["variable", "entity.name.variable"]
};
class ColorThemeData {
    constructor(id, label, settingsId) {
        this.themeTokenColors = [];
        this.customTokenColors = [];
        this.semanticTokenRules = [];
        this.customSemanticTokenRules = [];
        this.textMateThemingRules = undefined;
        this.tokenColorIndex = undefined;
        this.id = id;
        this.label = label;
        this.settingsId = settingsId;
        this.isLoaded = false;
    }
    get semanticHighlighting() {
        if (this.customSemanticHighlighting !== undefined) {
            return this.customSemanticHighlighting;
        }
        if (this.customSemanticHighlightingDeprecated !== undefined) {
            return this.customSemanticHighlightingDeprecated;
        }
        return !!this.themeSemanticHighlighting;
    }
    get tokenColors() {
        if (!this.textMateThemingRules) {
            const result = [];
            // upstream puts the editor foreground and background here, from the
            // UI colors; they only take places in the color index
            result.push({
                settings: {}
            });
            let hasDefaultTokens = false;
            function addRule(rule) {
                if (rule.scope && rule.settings) {
                    if (rule.scope === "token.info-token") {
                        hasDefaultTokens = true;
                    }
                    const ruleSettings = rule.settings;
                    result.push({
                        scope: rule.scope,
                        settings: {
                            foreground: normalizeColor(ruleSettings.foreground),
                            background: normalizeColor(ruleSettings.background),
                            fontStyle: ruleSettings.fontStyle
                        }
                    });
                }
            }
            this.themeTokenColors.forEach(addRule);
            this.customTokenColors.forEach(addRule);
            if (!hasDefaultTokens) {
                defaultThemeColors[this.type].forEach(addRule);
            }
            this.textMateThemingRules = result;
        }
        return this.textMateThemingRules;
    }
    getTokenStyle(type, modifiers, language, useDefault = true, definitions = {}) {
        const result = {
            foreground: undefined,
            bold: undefined,
            underline: undefined,
            strikethrough: undefined,
            italic: undefined
        };
        const score = {
            foreground: -1,
            bold: -1,
            underline: -1,
            strikethrough: -1,
            italic: -1
        };
        function _processStyle(matchScore, style, definition) {
            if (style.foreground && score.foreground <= matchScore) {
                score.foreground = matchScore;
                result.foreground = style.foreground;
                definitions.foreground = definition;
            }
            for (const p of ["bold", "underline", "strikethrough", "italic"]) {
                const property = p;
                const info = style[property];
                if (info !== undefined) {
                    if (score[property] <= matchScore) {
                        score[property] = matchScore;
                        result[property] = info;
                        definitions[property] = definition;
                    }
                }
            }
        }
        function _processSemanticTokenRule(rule) {
            const matchScore = rule.selector.match(type, modifiers, language);
            if (matchScore >= 0) {
                _processStyle(matchScore, rule.style, rule);
            }
        }
        this.semanticTokenRules.forEach(_processSemanticTokenRule);
        this.customSemanticTokenRules.forEach(_processSemanticTokenRule);
        let hasUndefinedStyleProperty = false;
        for (const k in score) {
            const key = k;
            if (score[key] === -1) {
                hasUndefinedStyleProperty = true;
            } else {
                score[key] = Number.MAX_VALUE;
            }
        }
        if (hasUndefinedStyleProperty) {
            for (const rule of tokenClassificationRegistry.getTokenStylingDefaultRules()) {
                const matchScore = rule.selector.match(type, modifiers, language);
                if (matchScore >= 0) {
                    let style;
                    if (rule.defaults.scopesToProbe) {
                        style = this.resolveScopes(rule.defaults.scopesToProbe);
                        if (style) {
                            _processStyle(matchScore, style, rule.defaults.scopesToProbe);
                        }
                    }
                    if (!style && useDefault !== false) {
                        const tokenStyleValue = rule.defaults[this.type];
                        style = this.resolveTokenStyleValue(tokenStyleValue);
                        if (style) {
                            _processStyle(matchScore, style, tokenStyleValue);
                        }
                    }
                }
            }
        }
        return TokenStyle.fromData(result);
    }
    resolveTokenStyleValue(tokenStyleValue) {
        if (tokenStyleValue === undefined) {
            return undefined;
        } else if (typeof tokenStyleValue === "string") {
            const {
                type,
                modifiers,
                language
            } = parseClassifierString(tokenStyleValue, "");
            return this.getTokenStyle(type, modifiers, language);
        } else if (typeof tokenStyleValue === "object") {
            return tokenStyleValue;
        }
        return undefined;
    }
    getTokenColorIndex() {
        if (!this.tokenColorIndex) {
            const index = new TokenColorIndex();
            this.tokenColors.forEach(rule => {
                index.add(rule.settings.foreground);
                index.add(rule.settings.background);
            });
            this.semanticTokenRules.forEach(r => index.add(r.style.foreground));
            tokenClassificationRegistry.getTokenStylingDefaultRules().forEach(r => {
                const defaultColor = r.defaults[this.type];
                if (defaultColor && typeof defaultColor === "object") {
                    index.add(defaultColor.foreground);
                }
            });
            this.customSemanticTokenRules.forEach(r => index.add(r.style.foreground));
            this.tokenColorIndex = index;
        }
        return this.tokenColorIndex;
    }
    get tokenColorMap() {
        return this.getTokenColorIndex().asArray();
    }
    getTokenStyleMetadata(typeWithLanguage, modifiers, defaultLanguage, useDefault = true, definitions = {}) {
        const {
            type,
            language
        } = parseClassifierString(typeWithLanguage, defaultLanguage);
        const style = this.getTokenStyle(type, modifiers, language, useDefault, definitions);
        if (!style) {
            return undefined;
        }
        return {
            foreground: this.getTokenColorIndex().get(style.foreground),
            bold: style.bold,
            underline: style.underline,
            strikethrough: style.strikethrough,
            italic: style.italic
        };
    }
    resolveScopes(scopes, definitions) {
        if (!this.themeTokenScopeMatchers) {
            this.themeTokenScopeMatchers = this.themeTokenColors.map(getScopeMatcher);
        }
        if (!this.customTokenScopeMatchers) {
            this.customTokenScopeMatchers = this.customTokenColors.map(getScopeMatcher);
        }
        for (const scope of scopes) {
            let foreground = undefined;
            let fontStyle = undefined;
            let foregroundScore = -1;
            let fontStyleScore = -1;
            let fontStyleThemingRule = undefined;
            let foregroundThemingRule = undefined;
            function findTokenStyleForScopeInScopes(scopeMatchers, themingRules) {
                for (let i = 0; i < scopeMatchers.length; i++) {
                    const score = scopeMatchers[i](scope);
                    if (score >= 0) {
                        const themingRule = themingRules[i];
                        const settings = themingRules[i].settings;
                        if (score >= foregroundScore && settings.foreground) {
                            foreground = settings.foreground;
                            foregroundScore = score;
                            foregroundThemingRule = themingRule;
                        }
                        if (score >= fontStyleScore && isString(settings.fontStyle)) {
                            fontStyle = settings.fontStyle;
                            fontStyleScore = score;
                            fontStyleThemingRule = themingRule;
                        }
                    }
                }
            }
            findTokenStyleForScopeInScopes(this.themeTokenScopeMatchers, this.themeTokenColors);
            findTokenStyleForScopeInScopes(this.customTokenScopeMatchers, this.customTokenColors);
            if (foreground !== undefined || fontStyle !== undefined) {
                if (definitions) {
                    definitions.foreground = foregroundThemingRule;
                    definitions.bold = definitions.italic = definitions.underline = definitions.strikethrough = fontStyleThemingRule;
                    definitions.scope = scope;
                }
                return TokenStyle.fromSettings(foreground, fontStyle);
            }
        }
        return undefined;
    }
    setCustomTokenColors(customTokenColors) {
        this.customTokenColors = [];
        this.customSemanticHighlightingDeprecated = undefined;
        this.addCustomTokenColors(customTokenColors);
        const themeSpecificTokenColors = this.getThemeSpecificColors(customTokenColors);
        if (isObject(themeSpecificTokenColors)) {
            this.addCustomTokenColors(themeSpecificTokenColors);
        }
        this.tokenColorIndex = undefined;
        this.textMateThemingRules = undefined;
        this.customTokenScopeMatchers = undefined;
    }
    setCustomSemanticTokenColors(semanticTokenColors) {
        this.customSemanticTokenRules = [];
        this.customSemanticHighlighting = undefined;
        if (semanticTokenColors) {
            this.customSemanticHighlighting = semanticTokenColors.enabled;
            if (semanticTokenColors.rules) {
                this.readSemanticTokenRules(semanticTokenColors.rules);
            }
            const themeSpecificColors = this.getThemeSpecificColors(semanticTokenColors);
            if (isObject(themeSpecificColors)) {
                if (themeSpecificColors.enabled !== undefined) {
                    this.customSemanticHighlighting = themeSpecificColors.enabled;
                }
                if (themeSpecificColors.rules) {
                    this.readSemanticTokenRules(themeSpecificColors.rules);
                }
            }
        }
        this.tokenColorIndex = undefined;
        this.textMateThemingRules = undefined;
    }
    isThemeScope(key) {
        return key.charAt(0) === THEME_SCOPE_OPEN_PAREN && key.charAt(key.length - 1) === THEME_SCOPE_CLOSE_PAREN;
    }
    isThemeScopeMatch(themeId) {
        const themeIdFirstChar = themeId.charAt(0);
        const themeIdLastChar = themeId.charAt(themeId.length - 1);
        const themeIdPrefix = themeId.slice(0, -1);
        const themeIdInfix = themeId.slice(1, -1);
        const themeIdSuffix = themeId.slice(1);
        return themeId === this.settingsId || (this.settingsId.includes(themeIdInfix) && themeIdFirstChar === THEME_SCOPE_WILDCARD && themeIdLastChar === THEME_SCOPE_WILDCARD) || (this.settingsId.startsWith(themeIdPrefix) && themeIdLastChar === THEME_SCOPE_WILDCARD) || (this.settingsId.endsWith(themeIdSuffix) && themeIdFirstChar === THEME_SCOPE_WILDCARD);
    }
    getThemeSpecificColors(colors) {
        let themeSpecificColors;
        for (const key in colors) {
            const scopedColors = colors[key];
            if (this.isThemeScope(key) && scopedColors instanceof Object && !Array.isArray(scopedColors)) {
                const themeScopeList = key.match(themeScopeRegex) || [];
                for (const themeScope of themeScopeList) {
                    const themeId = themeScope.substring(1, themeScope.length - 1);
                    if (this.isThemeScopeMatch(themeId)) {
                        if (!themeSpecificColors) {
                            themeSpecificColors = {};
                        }
                        const scopedThemeSpecificColors = scopedColors;
                        for (const subkey in scopedThemeSpecificColors) {
                            const originalColors = themeSpecificColors[subkey];
                            const overrideColors = scopedThemeSpecificColors[subkey];
                            if (Array.isArray(originalColors) && Array.isArray(overrideColors)) {
                                themeSpecificColors[subkey] = originalColors.concat(overrideColors);
                            } else if (overrideColors) {
                                themeSpecificColors[subkey] = overrideColors;
                            }
                        }
                    }
                }
            }
        }
        return themeSpecificColors;
    }
    readSemanticTokenRules(tokenStylingRuleSection) {
        for (const key in tokenStylingRuleSection) {
            if (!this.isThemeScope(key)) {
                try {
                    const rule = readSemanticTokenRule(key, tokenStylingRuleSection[key]);
                    if (rule) {
                        this.customSemanticTokenRules.push(rule);
                    }
                } catch (e) {}
            }
        }
    }
    addCustomTokenColors(customTokenColors) {
        for (const tokenGroup in tokenGroupToScopesMap) {
            const group = tokenGroup;
            const value = customTokenColors[group];
            if (value) {
                const settings = typeof value === "string" ? {
                    foreground: value
                } : value;
                const scopes = tokenGroupToScopesMap[group];
                for (const scope of scopes) {
                    this.customTokenColors.push({
                        scope,
                        settings
                    });
                }
            }
        }
        if (Array.isArray(customTokenColors.textMateRules)) {
            for (const rule of customTokenColors.textMateRules) {
                if (rule.scope && rule.settings) {
                    this.customTokenColors.push(rule);
                }
            }
        }
        if (customTokenColors.semanticHighlighting !== undefined) {
            this.customSemanticHighlightingDeprecated = customTokenColors.semanticHighlighting;
        }
    }
    // `extensionResourceLoaderService` is `{readExtensionResource: uri => Promise<string>}`,
    // with URI strings
    ensureLoaded(extensionResourceLoaderService) {
        return !this.isLoaded ? this.load(extensionResourceLoaderService) : Promise.resolve(undefined);
    }
    load(extensionResourceLoaderService) {
        if (!this.location) {
            return Promise.resolve(undefined);
        }
        this.themeTokenColors = [];
        this.clearCaches();
        const result = {
            textMateRules: [],
            semanticTokenRules: [],
            semanticHighlighting: false
        };
        return _loadColorTheme(extensionResourceLoaderService, this.location, result).then(_ => {
            this.isLoaded = true;
            this.semanticTokenRules = result.semanticTokenRules;
            this.themeTokenColors = result.textMateRules;
            this.themeSemanticHighlighting = result.semanticHighlighting;
        });
    }
    clearCaches() {
        this.tokenColorIndex = undefined;
        this.textMateThemingRules = undefined;
        this.themeTokenScopeMatchers = undefined;
        this.customTokenScopeMatchers = undefined;
    }
    get type() {
        return colorSchemeOf(this.uiTheme);
    }
    // upstream also takes the extension's data, for a CSS class name in `id`
    static fromExtensionTheme(theme, colorThemeLocation) {
        const baseTheme = theme.uiTheme || "vs-dark";
        const label = theme.label || theme.path;
        const settingsId = theme.id || label;
        const themeData = new ColorThemeData(baseTheme, label, settingsId);
        themeData.uiTheme = baseTheme;
        themeData.location = colorThemeLocation;
        themeData.isLoaded = false;
        return themeData;
    }
}
// the URI string of `relative`, resolved against the folder of `base`
function joinPath(base, relative) {
    return new URL(relative, base).toString();
}
function extname(location) {
    const path = new URL(location).pathname;
    const name = path.substring(path.lastIndexOf("/") + 1);
    const dot = name.lastIndexOf(".");
    return dot <= 0 ? "" : name.substring(dot);
}
async function _loadColorTheme(extensionResourceLoaderService, themeLocation, result) {
    if (extname(themeLocation) === ".json") {
        const content = await extensionResourceLoaderService.readExtensionResource(themeLocation);
        const errors = [];
        const contentValue = parseJSONC(content, errors, { allowTrailingComma: true });
        if (errors.length > 0) {
            return Promise.reject(new Error(
                "Problems parsing JSON theme file: " + errors.map(e => printParseErrorCode(e.error)).join(", ")
            ));
        } else if (!isObject(contentValue)) {
            return Promise.reject(new Error("Invalid format for JSON theme file: Object expected."));
        }
        if (contentValue.include) {
            await _loadColorTheme(
                extensionResourceLoaderService,
                joinPath(themeLocation, contentValue.include),
                result
            );
        }
        if (Array.isArray(contentValue.settings)) {
            convertSettings(contentValue.settings, result);
            return null;
        }
        result.semanticHighlighting = result.semanticHighlighting || contentValue.semanticHighlighting;
        const tokenColors = contentValue.tokenColors;
        if (tokenColors) {
            if (Array.isArray(tokenColors)) {
                result.textMateRules.push(...tokenColors);
            } else if (typeof tokenColors === "string") {
                // a path to a `.tmTheme` (plist) file, which is not read
            } else {
                return Promise.reject(new Error(
                    `Problem parsing color theme file: ${themeLocation}. Property 'tokenColors' should be either an array specifying colors or a path to a TextMate theme file`
                ));
            }
        }
        const semanticTokenColors = contentValue.semanticTokenColors;
        if (semanticTokenColors && typeof semanticTokenColors === "object") {
            for (const key in semanticTokenColors) {
                try {
                    const rule = readSemanticTokenRule(key, semanticTokenColors[key]);
                    if (rule) {
                        result.semanticTokenRules.push(rule);
                    }
                } catch (e) {
                    return Promise.reject(new Error(
                        `Problem parsing color theme file: ${themeLocation}. Property 'semanticTokenColors' contains a invalid selector`
                    ));
                }
            }
        }
    }
    // a `.tmTheme` (plist) theme file, which is not read
}
const defaultThemeColors = {
    "light": [{
        scope: "token.info-token",
        settings: {
            foreground: "#316bcd"
        }
    }, {
        scope: "token.warn-token",
        settings: {
            foreground: "#cd9731"
        }
    }, {
        scope: "token.error-token",
        settings: {
            foreground: "#cd3131"
        }
    }, {
        scope: "token.debug-token",
        settings: {
            foreground: "#800080"
        }
    }],
    "dark": [{
        scope: "token.info-token",
        settings: {
            foreground: "#6796e6"
        }
    }, {
        scope: "token.warn-token",
        settings: {
            foreground: "#cd9731"
        }
    }, {
        scope: "token.error-token",
        settings: {
            foreground: "#f44747"
        }
    }, {
        scope: "token.debug-token",
        settings: {
            foreground: "#b267e6"
        }
    }],
    "hcLight": [{
        scope: "token.info-token",
        settings: {
            foreground: "#316bcd"
        }
    }, {
        scope: "token.warn-token",
        settings: {
            foreground: "#cd9731"
        }
    }, {
        scope: "token.error-token",
        settings: {
            foreground: "#cd3131"
        }
    }, {
        scope: "token.debug-token",
        settings: {
            foreground: "#800080"
        }
    }],
    "hcDark": [{
        scope: "token.info-token",
        settings: {
            foreground: "#6796e6"
        }
    }, {
        scope: "token.warn-token",
        settings: {
            foreground: "#008000"
        }
    }, {
        scope: "token.error-token",
        settings: {
            foreground: "#FF0000"
        }
    }, {
        scope: "token.debug-token",
        settings: {
            foreground: "#b267e6"
        }
    }]
};
const noMatch = _scope => -1;
function nameMatcher(identifiers, scopes) {
    if (scopes.length < identifiers.length) {
        return -1;
    }
    let score = undefined;
    const every = identifiers.every(identifier => {
        for (let i = scopes.length - 1; i >= 0; i--) {
            if (scopesAreMatching(scopes[i], identifier)) {
                score = (i + 1) * 0x10000 + identifier.length;
                return true;
            }
        }
        return false;
    });
    return every && score !== undefined ? score : -1;
}
function scopesAreMatching(thisScopeName, scopeName) {
    if (!thisScopeName) {
        return false;
    }
    if (thisScopeName === scopeName) {
        return true;
    }
    const len = scopeName.length;
    return thisScopeName.length > len && thisScopeName.substr(0, len) === scopeName && thisScopeName[len] === ".";
}
function getScopeMatcher(rule) {
    const ruleScope = rule.scope;
    if (!ruleScope || !rule.settings) {
        return noMatch;
    }
    const matchers = [];
    if (Array.isArray(ruleScope)) {
        for (const rs of ruleScope) {
            createMatchers(rs, nameMatcher, matchers);
        }
    } else {
        createMatchers(ruleScope, nameMatcher, matchers);
    }
    if (matchers.length === 0) {
        return noMatch;
    }
    return scope => {
        let max = matchers[0].matcher(scope);
        for (let i = 1; i < matchers.length; i++) {
            max = Math.max(max, matchers[i].matcher(scope));
        }
        return max;
    };
}
function readSemanticTokenRule(selectorString, settings) {
    const selector = tokenClassificationRegistry.parseTokenSelector(selectorString);
    let style;
    if (typeof settings === "string") {
        style = TokenStyle.fromSettings(settings, undefined);
    } else if (isSemanticTokenColorizationSetting(settings)) {
        style = TokenStyle.fromSettings(
            settings.foreground,
            settings.fontStyle,
            settings.bold,
            settings.underline,
            settings.strikethrough,
            settings.italic
        );
    }
    if (style) {
        return {
            selector,
            style
        };
    }
    return undefined;
}
function isSemanticTokenColorizationSetting(style) {
    return style && (isString(style.foreground) || isString(style.fontStyle) || isBoolean(style.italic) || isBoolean(style.underline) || isBoolean(style.strikethrough) || isBoolean(style.bold));
}
class TokenColorIndex {
    constructor() {
        this._lastColorId = 0;
        this._id2color = [];
        this._color2id = Object.create(null);
    }
    add(color) {
        color = normalizeColor(color);
        if (color === undefined) {
            return 0;
        }
        let value = this._color2id[color];
        if (value) {
            return value;
        }
        value = ++this._lastColorId;
        this._color2id[color] = value;
        this._id2color[value] = color;
        return value;
    }
    get(color) {
        color = normalizeColor(color);
        if (color === undefined) {
            return 0;
        }
        const value = this._color2id[color];
        if (value) {
            return value;
        }
        console.log(`Color ${color} not in index.`);
        return 0;
    }
    asArray() {
        return this._id2color.slice(0);
    }
}
function normalizeColor(color) {
    if (!color) {
        return undefined;
    }
    if (typeof color !== "string") {
        color = Color.Format.CSS.formatHexA(color, true);
    }
    const len = color.length;
    if (color.charAt(0) !== "#" || (len !== 4 && len !== 5 && len !== 7 && len !== 9)) {
        return undefined;
    }
    const result = ["#"];
    for (let i = 1; i < len; i++) {
        const upper = hexUpper(color.charAt(i));
        if (!upper) {
            return undefined;
        }
        result.push(upper);
        if (len === 4 || len === 5) {
            result.push(upper);
        }
    }
    if (result.length === 9 && result[7] === "F" && result[8] === "F") {
        result.length = 7;
    }
    return result.join("");
}
// upstream works on char codes; this returns the upper-case hex digit, or ""
function hexUpper(char) {
    return /^[0-9a-fA-F]$/.test(char) ? char.toUpperCase() : "";
}

module.exports = { ColorThemeData, getTokenClassificationRegistry };

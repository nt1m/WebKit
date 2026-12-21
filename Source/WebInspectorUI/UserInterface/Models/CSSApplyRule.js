/*
 * Copyright (C) 2026 Apple Inc. All rights reserved.
 *
 * Redistribution and use in source and binary forms, with or without
 * modification, are permitted provided that the following conditions
 * are met:
 * 1. Redistributions of source code must retain the above copyright
 *    notice, this list of conditions and the following disclaimer.
 * 2. Redistributions in binary form must reproduce the above copyright
 *    notice, this list of conditions and the following disclaimer in the
 *    documentation and/or other materials provided with the distribution.
 *
 * THIS SOFTWARE IS PROVIDED BY APPLE INC. AND ITS CONTRIBUTORS ``AS IS''
 * AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO,
 * THE IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR
 * PURPOSE ARE DISCLAIMED. IN NO EVENT SHALL APPLE INC. OR ITS CONTRIBUTORS
 * BE LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR
 * CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF
 * SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS
 * INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN
 * CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)
 * ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF
 * THE POSSIBILITY OF SUCH DAMAGE.
 */

// An @apply rule of a style rule, which applies a mixin there. It stays the same object when the styles are refreshed.
WI.CSSApplyRule = class CSSApplyRule extends WI.Object
{
    constructor(properties = {})
    {
        super();

        this._ownerRule = null;
        this._addedRules = [];
        this._mixinBodyItems = null;
        this.update(properties);
    }

    // Public

    get nodeStyles() { return this._nodeStyles; }
    get ownerStyleSheet() { return this._ownerStyleSheet; }
    get id() { return this._id; }
    get text() { return this._text; }
    get sourceCodeLocation() { return this._sourceCodeLocation; }
    get disabled() { return this._disabled; }

    // The range of the whole @apply rule, or of the comment containing it if it is disabled, if it can be disabled.
    get ruleRange() { return this._ruleRange; }
    get groupings() { return this._groupings; }
    get mixin() { return this._mixin; }
    get status() { return this._status; }

    // The text of the declarations of the contents block, if the @apply rule has one.
    get contentsBlock() { return this._contentsBlock; }

    // The style rule of the @apply rule, unless it is in a mixin body.
    get ownerRule() { return this._ownerRule; }

    get stringId()
    {
        return WI.CSSStyleDeclaration.stringIdForStyleId(this._id);
    }

    update({nodeStyles, ownerStyleSheet, id, text, sourceCodeLocation, ruleRange, disabled, groupings, contentsBlock, mixin, status} = {})
    {
        console.assert(typeof text === "string" && text.length, text);
        console.assert(!sourceCodeLocation || sourceCodeLocation instanceof WI.SourceCodeLocation, sourceCodeLocation);
        console.assert(!ruleRange || ruleRange instanceof WI.TextRange, ruleRange);
        console.assert(!contentsBlock || Array.isArray(contentsBlock), contentsBlock);
        console.assert(!mixin || mixin.type === WI.CSSGrouping.Type.MixinRule, mixin);
        console.assert(!status || Object.values(WI.CSSApplyRule.Status).includes(status), status);

        this._nodeStyles = nodeStyles || null;
        this._ownerStyleSheet = ownerStyleSheet || null;
        this._id = id || null;
        this._text = text;
        this._sourceCodeLocation = sourceCodeLocation || null;
        this._ruleRange = ruleRange || null;
        this._disabled = disabled || false;
        this._groupings = groupings || [];
        this._contentsBlock = contentsBlock || null;
        this._mixin = mixin || null;
        this._status = status || null;
        this._mixinBodyItems = null;

        this.dispatchEventToListeners(WI.CSSApplyRule.Event.Changed);
    }

    // The rules that the mixin application adds, which match the node or its pseudo-elements, in cascade order.
    get addedRules() { return this._addedRules; }

    get hasMatchingRules()
    {
        return !!this._addedRules.length;
    }

    // Disabling an @apply rule comments it out in its style sheet, which the @apply rules of mixin bodies aren't in.
    get editable()
    {
        return !!this._ownerRule?.editable && !!this._ruleRange && !!this._target?.hasCommand("CSS.setApplyRuleDisabled");
    }

    // Like for a selector, the text is editable if it is the one of the style sheet.
    get textEditable()
    {
        if (!this._nodeStyles || !this._id || this._disabled || !this._sourceCodeLocation)
            return false;
        if (this._ownerRule)
            return this._ownerRule.editable;
        return !!this._ownerStyleSheet && this._ownerStyleSheet.origin !== WI.CSSStyleSheet.Type.UserAgent;
    }

    async setText(text)
    {
        console.assert(this.textEditable);

        let groupingPayload = null;
        await this._modifyStyleSheet(async (target) => {
            ({grouping: groupingPayload} = await target.CSSAgent.setGroupingHeaderText(this._id, text));
        });

        // An @apply rule of a mixin body is created again when the rules of the mixin body change, which an edit doesn't always do.
        console.assert(groupingPayload.type === WI.CSSGrouping.Type.ApplyRule, groupingPayload);
        this._text = groupingPayload.text;
        this.dispatchEventToListeners(WI.CSSApplyRule.Event.Changed);
    }

    async setDisabled(disabled)
    {
        console.assert(this.editable);
        if (this._disabled === disabled)
            return;

        let {startLine, startColumn, endLine, endColumn} = this._ruleRange;
        await this._modifyStyleSheet(async (target) => {
            await target.CSSAgent.setApplyRuleDisabled(this._ownerRule.id, {startLine, startColumn, endLine, endColumn}, disabled);
        });
    }

    // The mixin body as it applies to the node, in its order: each rule that the mixin application adds, with its groupings in
    // the mixin body, and the @apply and @contents rules of the mixin body whose mixin applications and contents blocks add the
    // other rules. The rules of the mixin body that don't match the node aren't in it.
    get mixinBodyItems()
    {
        this._mixinBodyItems ??= this._createMixinBodyItems();
        return this._mixinBodyItems;
    }

    generateFormattedText({multiline, indentLevel = 0} = {})
    {
        let indentString = WI.indentString();

        // The groupings are innermost first.
        let groupings = this._groupings.toReversed();
        let lines = groupings.map((grouping, depth) => indentString.repeat(depth) + grouping.headerText + " {");

        // Like a disabled declaration, a disabled @apply rule is commented out.
        let commentStart = this._disabled ? "/* " : "";
        let commentEnd = this._disabled ? " */" : "";

        let applyRuleIndent = indentString.repeat(groupings.length);
        if (this._contentsBlock) {
            lines.push(applyRuleIndent + commentStart + `@apply ${this._text} {`);
            for (let declaration of this._contentsBlock)
                lines.push(applyRuleIndent + indentString + declaration);
            lines.push(applyRuleIndent + "}" + commentEnd);
        } else
            lines.push(applyRuleIndent + commentStart + `@apply ${this._text};` + commentEnd);

        for (let depth = groupings.length - 1; depth >= 0; --depth)
            lines.push(indentString.repeat(depth) + "}");

        if (!multiline)
            return lines.map((line) => line.trim()).join(" ");
        return lines.map((line) => indentString.repeat(indentLevel) + line).join("\n");
    }

    // Protected

    set ownerRule(ownerRule)
    {
        console.assert(!ownerRule || ownerRule instanceof WI.CSSRule, ownerRule);
        this._ownerRule = ownerRule || null;
    }

    set addedRules(addedRules)
    {
        console.assert(Array.isArray(addedRules), addedRules);
        this._addedRules = addedRules;
        this._mixinBodyItems = null;

        this.dispatchEventToListeners(WI.CSSApplyRule.Event.Changed);
    }

    // Private

    get _target()
    {
        if (!this._nodeStyles)
            return null;
        return this._nodeStyles.node.owningTarget || WI.assumingMainTarget();
    }

    async _modifyStyleSheet(callback)
    {
        // The modifications are made one after the other, so that each one is an undoable state, and is checked against the
        // style sheet that the one before made.
        let previousModification = WI.CSSApplyRule._lastModification;
        let {promise: modification, resolve: modificationDone} = Promise.withResolvers();
        WI.CSSApplyRule._lastModification = modification;
        using signalModificationDone = new ScopeExit(modificationDone);
        await previousModification;

        let target = this._target;

        this._nodeStyles.ignoreNextContentDidChangeForStyleSheet = this._ownerStyleSheet;
        using clearIgnoredStyleSheet = new ScopeExit(() => {
            this._nodeStyles.ignoreNextContentDidChangeForStyleSheet = null;
        });

        await callback(target);

        WI.domUndoCoordinator.markUndoableState(target);
        await this._nodeStyles.refresh();
    }

    _createMixinBodyItems()
    {
        let items = [];
        let addedRulesForReplacedGrouping = new Map;

        for (let rule of this._addedRules) {
            // The applied groupings are innermost first. The ones before the @mixin rule of this mixin application are in the
            // mixin body, and an @apply rule is in them once at most, since a mixin doesn't apply itself.
            let appliedGroupings = rule.appliedGroupings;
            let index = appliedGroupings.findLastIndex((grouping) => grouping.type === WI.CSSGrouping.Type.ApplyRule && Object.shallowEqual(grouping.id, this._id));
            console.assert(index > 0 && appliedGroupings[index - 1].type === WI.CSSGrouping.Type.MixinRule, appliedGroupings);
            let groupingsInMixinBody = appliedGroupings.slice(0, index - 1);

            // The outermost @apply or @contents rule of the mixin body that something replaces has the rule.
            let replacedIndex = groupingsInMixinBody.findLastIndex((grouping) => grouping.isReplaced);
            if (replacedIndex === -1) {
                items.push({groupings: groupingsInMixinBody.toReversed(), rule});
                continue;
            }

            let replacedGrouping = groupingsInMixinBody[replacedIndex];
            let addedRules = addedRulesForReplacedGrouping.get(replacedGrouping);
            if (!addedRules) {
                addedRules = [];
                addedRulesForReplacedGrouping.set(replacedGrouping, addedRules);

                let item = {groupings: groupingsInMixinBody.slice(replacedIndex + 1).toReversed()};
                if (replacedGrouping.type === WI.CSSGrouping.Type.ApplyRule) {
                    item.applyRule = new WI.CSSApplyRule({
                        nodeStyles: this._nodeStyles,
                        ownerStyleSheet: replacedGrouping.ownerStyleSheet,
                        id: replacedGrouping.id,
                        text: replacedGrouping.text,
                        sourceCodeLocation: replacedGrouping.sourceCodeLocation,
                        mixin: groupingsInMixinBody[replacedIndex - 1],
                    });
                } else {
                    // A contents block only has declarations.
                    console.assert(replacedGrouping.type === WI.CSSGrouping.Type.ContentsRule, replacedGrouping);
                    item.contentsRule = replacedGrouping;
                }
                item.addedRules = addedRules;
                items.push(item);
            }
            addedRules.push(rule);
        }

        for (let item of items) {
            if (item.applyRule)
                item.applyRule.addedRules = item.addedRules;
        }

        // The rules of a style sheet are in the order of their ordinals, and the rules of a mixin body are in the style sheet of
        // the mixin. The rules of a contents block are in the style sheet of the @apply rule.
        let ordinal = (item) => (item.rule || item.applyRule || item.contentsRule).id?.ordinal ?? Infinity;
        items.sort((a, b) => ordinal(a) - ordinal(b));
        return items;
    }
};

WI.CSSApplyRule._lastModification = null;

WI.CSSApplyRule.Event = {
    Changed: "css-apply-rule-changed",
};

WI.CSSApplyRule.Status = {
    UnknownMixin: "unknown-mixin",
    TooManyArguments: "too-many-arguments",
};

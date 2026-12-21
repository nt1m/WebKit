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

        this._addedRules = [];
        this._mixinBodyItems = null;
        this.update(properties);
    }

    // Static

    static keyForPayload(payload)
    {
        return payload.ruleId ? WI.CSSStyleDeclaration.stringIdForStyleId(payload.ruleId) : null;
    }

    // Public

    get id() { return this._id; }
    get text() { return this._text; }
    get sourceCodeLocation() { return this._sourceCodeLocation; }
    get groupings() { return this._groupings; }
    get mixin() { return this._mixin; }
    get status() { return this._status; }

    // The text of the declarations of the contents block, if the @apply rule has one.
    get contentsBlock() { return this._contentsBlock; }

    get stringId()
    {
        return WI.CSSStyleDeclaration.stringIdForStyleId(this._id);
    }

    update({id, text, sourceCodeLocation, groupings, contentsBlock, mixin, status} = {})
    {
        console.assert(typeof text === "string" && text.length, text);
        console.assert(!sourceCodeLocation || sourceCodeLocation instanceof WI.SourceCodeLocation, sourceCodeLocation);
        console.assert(!contentsBlock || Array.isArray(contentsBlock), contentsBlock);
        console.assert(!mixin || mixin.type === WI.CSSGrouping.Type.MixinRule, mixin);
        console.assert(!status || Object.values(WI.CSSApplyRule.Status).includes(status), status);

        this._id = id || null;
        this._text = text;
        this._sourceCodeLocation = sourceCodeLocation || null;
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

        let applyRuleIndent = indentString.repeat(groupings.length);
        if (this._contentsBlock) {
            lines.push(applyRuleIndent + `@apply ${this._text} {`);
            for (let declaration of this._contentsBlock)
                lines.push(applyRuleIndent + indentString + declaration);
            lines.push(applyRuleIndent + "}");
        } else
            lines.push(applyRuleIndent + `@apply ${this._text};`);

        for (let depth = groupings.length - 1; depth >= 0; --depth)
            lines.push(indentString.repeat(depth) + "}");

        if (!multiline)
            return lines.map((line) => line.trim()).join(" ");
        return lines.map((line) => indentString.repeat(indentLevel) + line).join("\n");
    }

    // Protected

    set addedRules(addedRules)
    {
        console.assert(Array.isArray(addedRules), addedRules);
        this._addedRules = addedRules;
        this._mixinBodyItems = null;

        this.dispatchEventToListeners(WI.CSSApplyRule.Event.Changed);
    }

    // Private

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

WI.CSSApplyRule.Event = {
    Changed: "css-apply-rule-changed",
};

WI.CSSApplyRule.Status = {
    UnknownMixin: "unknown-mixin",
    TooManyArguments: "too-many-arguments",
};

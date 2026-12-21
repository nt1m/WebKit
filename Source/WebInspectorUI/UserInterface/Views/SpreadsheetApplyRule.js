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

WI.SpreadsheetApplyRule = class SpreadsheetApplyRule extends WI.View
{
    constructor(delegate, applyRule, {key, isInMixinBody, expandedKeys, propertyVisibilityMode} = {})
    {
        console.assert(applyRule instanceof WI.CSSApplyRule, applyRule);
        console.assert(typeof key === "string", key);

        super();

        this._delegate = delegate || null;
        this._applyRule = applyRule;
        this._selected = false;

        // The key of the expanded state, which stays the same when the styles are refreshed.
        this._key = key;
        this._isInMixinBody = isInMixinBody || false;
        this._expandedKeys = expandedKeys || new Set;
        this._propertyVisibilityMode = propertyVisibilityMode || null;

        this.element.classList.add("apply-rule");

        this._summaryElement = this.element.appendChild(document.createElement("div"));
        this._summaryElement.className = "summary";
        this._summaryElement.tabIndex = -1;
        this._summaryElement.addEventListener("mousedown", this._handleSummaryMouseDown.bind(this));
        this._summaryElement.addEventListener("keydown", this._handleSummaryKeyDown.bind(this));
        this._summaryElement.addEventListener("copy", this._handleSummaryCopy.bind(this));
        this._summaryElement.addEventListener("blur", (event) => {
            // Keep the selection after tabbing out of the Web Inspector window and back.
            if (document.activeElement === this._summaryElement)
                return;

            this.selected = false;
        });

        this._filterText = null;
        this._contentElement = null;
        this._keywordElement = null;
        this._preludeElement = null;
        this._preludeTextField = null;
        this._settingText = false;

        this._mixinBodyElement = null;
        this._mixinBodyHeaderElements = [];
        this._renderedAddedRules = null;
        this._renderedMixinHeaderText = null;
        this._editors = [];
        this._nestedApplyRuleViews = [];
        this._mixinBodyViews = [];
    }

    // Public

    get applyRule() { return this._applyRule; }
    get selected() { return this._selected; }

    set selected(selected)
    {
        if (this._selected === selected)
            return;

        this._selected = selected;
        this._summaryElement.classList.toggle("selected", this._selected);
        if (this._selected)
            this._summaryElement.focus();
    }

    get expandable()
    {
        return !!this._applyRule.mixin;
    }

    get expanded()
    {
        return this.expandable && this._expandedKeys.has(this._key);
    }

    set expanded(expanded)
    {
        if (!this.expandable || this.expanded === expanded)
            return;

        if (expanded)
            this._expandedKeys.add(this._key);
        else
            this._expandedKeys.delete(this._key);

        this._updateMixinBody();
        this._disclosureButton?.setAttribute("aria-expanded", this.expanded);
    }

    get editingPrelude()
    {
        return !!this._preludeTextField?.editing || this._nestedApplyRuleViews.some((applyRuleView) => applyRuleView.editingPrelude);
    }

    get hasLockedStyle()
    {
        return !!this._preludeTextField?.editing || this._editors.some((editor) => editor.style.locked) || this._nestedApplyRuleViews.some((applyRuleView) => applyRuleView.hasLockedStyle);
    }

    // The editors of the mixin body, including the ones of the @apply rules of the mixin body, in their order.
    get editors()
    {
        return this._mixinBodyViews.flatMap((view) => view instanceof WI.SpreadsheetApplyRule ? view.editors : [view]);
    }

    // The editable prelude, then the editors of the mixin body and the editable preludes of its @apply rules, in their order.
    get fields()
    {
        let fields = this._preludeTextField ? [this._preludeTextField] : [];
        for (let view of this._mixinBodyViews)
            fields.pushAll(view instanceof WI.SpreadsheetApplyRule ? view.fields : [view]);
        return fields;
    }

    set propertyVisibilityMode(propertyVisibilityMode)
    {
        this._propertyVisibilityMode = propertyVisibilityMode;

        for (let editor of this._editors)
            editor.propertyVisibilityMode = propertyVisibilityMode;
        for (let applyRuleView of this._nestedApplyRuleViews)
            applyRuleView.propertyVisibilityMode = propertyVisibilityMode;
    }

    // Expands the @apply rules adding the rule of the property, and selects it.
    highlightProperty(property)
    {
        let rule = property.ownerStyle.ownerRule;
        if (!this._applyRule.addedRules.includes(rule))
            return false;

        this.expanded = true;

        for (let editor of this._editors) {
            if (editor.style !== property.ownerStyle)
                continue;

            editor.updateLayout();
            if (editor.highlightProperty(property))
                return true;
        }

        for (let applyRuleView of this._nestedApplyRuleViews) {
            if (applyRuleView.highlightProperty(property))
                return true;
        }

        this.selected = true;
        return true;
    }

    deselectProperties()
    {
        this.selected = false;

        for (let editor of this._editors)
            editor.deselectProperties();
        for (let applyRuleView of this._nestedApplyRuleViews)
            applyRuleView.deselectProperties();
    }

    applyFilter(filterText)
    {
        this._filterText = filterText;
        if (!this.didInitialLayout)
            this.updateLayout();

        let lowerCaseFilterText = filterText.toLowerCase();
        let matchesElement = (element) => {
            let elementMatches = element.textContent.toLowerCase().includes(lowerCaseFilterText);
            element.classList.toggle(WI.GeneralStyleDetailsSidebarPanel.FilterMatchSectionClassName, elementMatches);
            return elementMatches;
        };

        let matchesSummary = false;
        for (let element of [this._keywordElement, this._preludeElement])
            matchesSummary = matchesElement(element) || matchesSummary;

        let matchesMixinBody = false;
        for (let element of this._mixinBodyHeaderElements)
            matchesMixinBody = matchesElement(element) || matchesMixinBody;
        for (let editor of this._editors)
            editor.applyFilter(filterText);
        for (let applyRuleView of this._nestedApplyRuleViews)
            matchesMixinBody = applyRuleView.applyFilter(filterText) || matchesMixinBody;

        // The declarations of the mixin are where the @apply rule is, even when they aren't shown.
        matchesMixinBody ||= this._applyRule.addedRules.some((rule) => rule.style.visibleProperties.some((property) => property.text.toLowerCase().includes(lowerCaseFilterText)));

        this._contentElement.classList.toggle(WI.GeneralStyleDetailsSidebarPanel.NoFilterMatchInPropertyClassName, !matchesSummary && !matchesMixinBody);
        return matchesSummary || matchesMixinBody;
    }

    // SpreadsheetRuleHeaderField delegate

    spreadsheetRuleHeaderFieldDidCommit(textField, changed)
    {
        let text = this._preludeElement.textContent.trim();
        if (!changed || !text) {
            this.spreadsheetRuleHeaderFieldDidDiscard(textField);
            return;
        }

        // The @apply rule is rendered again when the edit is done, even if it fails.
        this._settingText = true;
        this._applyRule.setText(text).catch(() => {}).finally(() => {
            this._settingText = false;
            this.needsLayout();
        });
    }

    spreadsheetRuleHeaderFieldWillNavigate(textField, direction)
    {
        this._delegate?.spreadsheetApplyRuleStartEditingAdjacentRule?.(this, textField, direction === "forward" ? 1 : -1);
    }

    spreadsheetRuleHeaderFieldDidDiscard(textField)
    {
        this._preludeElement.textContent = this._applyRule.text;
    }

    // SpreadsheetCSSStyleDeclarationEditor delegate

    spreadsheetCSSStyleDeclarationEditorStartEditingRuleSelector()
    {
        // The selectors of the rules of a mixin aren't editable where the mixin is applied, so this goes to the field before.
        let editor = this._editors.find((editor) => editor.element.contains(document.activeElement)) || this._editors[0];
        this._delegate?.spreadsheetApplyRuleStartEditingAdjacentRule?.(this, editor, -1);
    }

    spreadsheetCSSStyleDeclarationEditorStartEditingAdjacentRule(editor, delta)
    {
        this._delegate?.spreadsheetApplyRuleStartEditingAdjacentRule?.(this, editor, delta);
    }

    spreadsheetCSSStyleDeclarationEditorPropertyBlur(event, property)
    {
        this._delegate?.spreadsheetApplyRulePropertyBlur?.(this, event, property);
    }

    spreadsheetCSSStyleDeclarationEditorPropertyMouseEnter(event, property)
    {
        this._delegate?.spreadsheetApplyRulePropertyMouseEnter?.(this, event, property);
    }

    spreadsheetCSSStyleDeclarationEditorSelectProperty(property)
    {
        this._delegate?.spreadsheetApplyRuleSelectProperty?.(this, property);
    }

    spreadsheetCSSStyleDeclarationEditorSetAllPropertyVisibilityMode(editor, propertyVisibilityMode)
    {
        this._delegate?.spreadsheetApplyRuleSetAllPropertyVisibilityMode?.(this, propertyVisibilityMode);
    }

    spreadsheetCSSStyleDeclarationEditorShowFunction(editor, name)
    {
        this._delegate?.spreadsheetApplyRuleShowFunction?.(this, name);
    }

    spreadsheetCSSStyleDeclarationEditorStyleLockedChanged(editor, locked)
    {
        // The mixin body isn't rendered again while one of its declarations is edited.
        if (!locked)
            this.needsLayout();

        this._delegate?.spreadsheetApplyRuleStyleLockedChanged?.(this, locked);
    }

    // Protected

    attached()
    {
        super.attached();

        this._applyRule.addEventListener(WI.CSSApplyRule.Event.Changed, this._handleApplyRuleChanged, this);

        // The @apply rule can have changed while the view wasn't attached.
        this.needsLayout();
    }

    detached()
    {
        this._applyRule.removeEventListener(WI.CSSApplyRule.Event.Changed, this._handleApplyRuleChanged, this);

        super.detached();
    }

    layout()
    {
        super.layout();

        // The prelude is rendered again once its edit is done.
        if (this._preludeTextField?.editing)
            return;

        this._summaryElement.removeChildren();
        this._render();

        this._updateMixinBody();

        if (this._filterText)
            this.applyFilter(this._filterText);
    }

    // Private

    _render()
    {
        let title = "";
        switch (this._applyRule.status) {
        case WI.CSSApplyRule.Status.UnknownMixin:
            title = WI.UIString("Unknown mixin");
            break;
        case WI.CSSApplyRule.Status.TooManyArguments:
            title = WI.UIString("Too many arguments for the mixin");
            break;
        }
        this._summaryElement.classList.toggle("has-warning", !!title);
        this._summaryElement.title = title;

        // Like a disabled declaration, a disabled @apply rule is commented out in its style sheet.
        let disabled = this._applyRule.disabled;
        this._summaryElement.classList.toggle("disabled", disabled);

        if (this._applyRule.editable) {
            let checkboxElement = this._summaryElement.appendChild(document.createElement("input"));
            checkboxElement.classList.add("property-toggle");
            checkboxElement.type = "checkbox";
            checkboxElement.checked = !disabled;
            checkboxElement.tabIndex = -1;
            checkboxElement.addEventListener("mousedown", (event) => {
                event.stopPropagation();
            });
            checkboxElement.addEventListener("click", (event) => {
                event.stopPropagation();
                this._applyRule.setDisabled(!checkboxElement.checked).catch(() => {
                    this.needsLayout();
                });
            });
        }

        // An @apply rule in a condition that isn't true, or whose mixin adds no rule matching the node, doesn't apply.
        this._summaryElement.classList.toggle("no-matching-rules", !disabled && !this._applyRule.hasMatchingRules);

        this._contentElement = this._summaryElement.appendChild(document.createElement("span"));
        this._contentElement.className = "content";

        this._disclosureButton = this._contentElement.appendChild(document.createElement("button"));
        this._disclosureButton.className = "disclosure-button";
        this._disclosureButton.tabIndex = -1;
        this._disclosureButton.disabled = !this.expandable;
        this._disclosureButton.setAttribute("aria-expanded", this.expanded);
        this._disclosureButton.addEventListener("mousedown", (event) => {
            event.stopPropagation();
        });
        this._disclosureButton.addEventListener("click", (event) => {
            event.stop();
            this.expanded = !this.expanded;
        });

        // The blocks of the groupings of the @apply rule are around it, so only the @apply rule is commented out.
        let commentedOutElements = [];
        if (disabled)
            commentedOutElements.push(this._contentElement.appendChild(this._createPunctuationElement("/* ")));

        this._keywordElement = this._contentElement.appendChild(document.createElement("span"));
        this._keywordElement.className = "at-keyword";
        this._keywordElement.textContent = "@apply";
        commentedOutElements.push(this._keywordElement);

        this._contentElement.append(" ");

        this._preludeElement = this._contentElement.appendChild(document.createElement("span"));
        this._preludeElement.className = "prelude";
        this._preludeElement.textContent = this._applyRule.text;
        commentedOutElements.push(this._preludeElement);

        if (this._applyRule.sourceCodeLocation) {
            this._preludeElement.classList.add("has-source-code-location");

            // Like for the declarations, Command-click shows where the @apply rule is, instead of editing it.
            this._preludeElement.addEventListener("mousedown", (event) => {
                if (event.button !== 0 || !WI.modifierKeys.metaKey || this._preludeTextField?.editing)
                    return;

                event.preventDefault();
                event.stopImmediatePropagation();
                WI.showSourceCodeLocation(this._applyRule.sourceCodeLocation, {
                    ignoreNetworkTab: true,
                    ignoreSearchTab: true,
                    initiatorHint: WI.TabBrowser.TabNavigationInitiator.LinkClick,
                });
            });
        }

        // An @apply rule of a mixin body only has its prelude, and its contents block is in its expanded mixin body.
        if (this._applyRule.contentsBlock) {
            commentedOutElements.push(this._contentElement.appendChild(this._createPunctuationElement(" { ")));
            for (let declaration of this._applyRule.contentsBlock) {
                let declarationElement = this._contentElement.appendChild(document.createElement("span"));
                declarationElement.className = "contents-block-declaration";
                declarationElement.textContent = declaration;
                commentedOutElements.push(declarationElement);
                this._contentElement.append(" ");
            }
            commentedOutElements.push(this._contentElement.appendChild(this._createPunctuationElement("}")));
        } else if (!this._isInMixinBody)
            commentedOutElements.push(this._contentElement.appendChild(this._createPunctuationElement(";")));

        if (disabled) {
            commentedOutElements.push(this._contentElement.appendChild(this._createPunctuationElement(" */")));
            for (let element of commentedOutElements)
                element.classList.add("commented-out");
        }

        let warningElement = this._summaryElement.appendChild(document.createElement("span"));
        warningElement.className = "warning";

        this._preludeTextField = null;
        if (this._applyRule.textEditable) {
            this._preludeElement.tabIndex = 0;
            this._preludeTextField = new WI.SpreadsheetRuleHeaderField(this, this._preludeElement);
            this._preludeTextField.addEventListener(WI.SpreadsheetRuleHeaderField.Event.StartedEditing, (event) => {
                this._delegate?.spreadsheetApplyRuleStyleLockedChanged?.(this, true);
            });
            this._preludeTextField.addEventListener(WI.SpreadsheetRuleHeaderField.Event.StoppedEditing, (event) => {
                // The @apply rule can have changed while its prelude was edited.
                if (!this._settingText)
                    this.needsLayout();
                this._delegate?.spreadsheetApplyRuleStyleLockedChanged?.(this, false);
            });
        }
    }

    _updateMixinBody()
    {
        if (!this.expanded) {
            if (this._mixinBodyElement)
                this._removeMixinBody();
            return;
        }

        // The editors update their declarations themselves, so the mixin body is only rendered again when its rules change, and
        // not while one of its declarations is edited.
        if (this._mixinBodyElement) {
            if (Array.shallowEqual(this._renderedAddedRules, this._applyRule.addedRules) && this._renderedMixinHeaderText === this._applyRule.mixin.headerText)
                return;
            if (this.hasLockedStyle)
                return;
            this._removeMixinBody();
        }

        this._renderMixinBody();
    }

    _renderMixinBody()
    {
        console.assert(!this._mixinBodyElement);

        this.element.classList.add("expanded");

        this._mixinBodyElement = this.element.appendChild(document.createElement("div"));
        this._mixinBodyElement.className = "mixin-body";

        // The header of the mixin isn't editable where the mixin is applied, since changing it changes all its applications.
        let mixin = this._applyRule.mixin;
        let headerElement = this._mixinBodyElement.appendChild(document.createElement("div"));
        headerElement.className = "mixin-header";
        let headerTextElement = headerElement.appendChild(document.createElement("span"));
        headerTextElement.textContent = mixin.headerText;
        headerElement.appendChild(this._createPunctuationElement(" {"));
        this._mixinBodyHeaderElements.push(headerTextElement);

        if (mixin.sourceCodeLocation) {
            let goToMixinButton = headerElement.appendChild(WI.createGoToArrowButton());
            goToMixinButton.title = WI.UIString("Go to mixin");
            goToMixinButton.addEventListener("click", (event) => {
                event.stop();
                WI.showSourceCodeLocation(mixin.sourceCodeLocation, {
                    ignoreNetworkTab: true,
                    ignoreSearchTab: true,
                    initiatorHint: WI.TabBrowser.TabNavigationInitiator.LinkClick,
                });
            });
        }

        let contentsElement = this._mixinBodyElement.appendChild(document.createElement("div"));
        contentsElement.className = "block-contents";
        this._renderMixinBodyItems(contentsElement, this._applyRule.mixinBodyItems, 0);

        let footerElement = this._mixinBodyElement.appendChild(document.createElement("div"));
        footerElement.className = "mixin-footer";
        footerElement.appendChild(this._createPunctuationElement("}"));

        this._renderedAddedRules = this._applyRule.addedRules.slice();
        this._renderedMixinHeaderText = mixin.headerText;
    }

    _removeMixinBody()
    {
        console.assert(this._mixinBodyElement);

        for (let editor of this._editors) {
            this.removeSubview(editor);
            editor.style = null;
        }
        for (let applyRuleView of this._nestedApplyRuleViews)
            this.removeSubview(applyRuleView);

        this._editors = [];
        this._nestedApplyRuleViews = [];
        this._mixinBodyViews = [];
        this._mixinBodyHeaderElements = [];
        this._renderedAddedRules = null;
        this._renderedMixinHeaderText = null;

        this._mixinBodyElement.remove();
        this._mixinBodyElement = null;

        this.element.classList.remove("expanded");
    }

    // The items of a block are next to each other, since they are in the order of the mixin body.
    _renderMixinBodyItems(parentElement, items, depth)
    {
        for (let i = 0; i < items.length;) {
            let block = this._blockForMixinBodyItem(items[i], depth);
            if (!block) {
                this._renderMixinBodyItem(parentElement, items[i]);
                ++i;
                continue;
            }

            let end = i + 1;
            while (end < items.length && this._blockForMixinBodyItem(items[end], depth)?.key === block.key)
                ++end;

            this._renderMixinBodyItems(this._createBlock(parentElement, block.headerText), items.slice(i, end), depth + 1);
            i = end;
        }
    }

    // The blocks containing an item of a mixin body are its groupings, then its own block, for a style rule, whose nested rules
    // are in it too, or for a @contents rule.
    _blockForMixinBodyItem(item, depth)
    {
        let blockForRule = (rule, headerText) => ({key: rule.id ? WI.CSSStyleDeclaration.stringIdForStyleId(rule.id) : rule, headerText});

        if (depth < item.groupings.length)
            return blockForRule(item.groupings[depth], item.groupings[depth].headerText);

        if (depth === item.groupings.length) {
            if (item.rule && !item.rule.isImplicitlyNested)
                return blockForRule(item.rule, item.rule.selectorText);
            if (item.contentsRule)
                return blockForRule(item.contentsRule, item.contentsRule.headerText);
        }

        return null;
    }

    _renderMixinBodyItem(parentElement, item)
    {
        if (item.applyRule) {
            // An @apply rule of a mixin body is keyed by its position in the mixin, which disabling an @apply rule doesn't change.
            let mixinId = this._applyRule.mixin.id;
            let key = `${this._key}/${item.applyRule.id && mixinId ? item.applyRule.id.ordinal - mixinId.ordinal : item.applyRule.text}`;
            let applyRuleView = new WI.SpreadsheetApplyRule(this._delegate, item.applyRule, {key, isInMixinBody: true, expandedKeys: this._expandedKeys, propertyVisibilityMode: this._propertyVisibilityMode});
            parentElement.append(applyRuleView.element);
            this.addSubview(applyRuleView);
            this._nestedApplyRuleViews.push(applyRuleView);
            this._mixinBodyViews.push(applyRuleView);
            return;
        }

        for (let rule of item.contentsRule ? item.addedRules : [item.rule]) {
            let editor = new WI.SpreadsheetCSSStyleDeclarationEditor(this, rule.style);
            if (this._propertyVisibilityMode)
                editor.propertyVisibilityMode = this._propertyVisibilityMode;
            parentElement.append(editor.element);
            this.addSubview(editor);
            this._editors.push(editor);
            this._mixinBodyViews.push(editor);
        }
    }

    _createBlock(parentElement, headerText)
    {
        let blockElement = parentElement.appendChild(document.createElement("div"));
        blockElement.className = "block";

        let headerElement = blockElement.appendChild(document.createElement("div"));
        headerElement.className = "block-header";
        let headerTextElement = headerElement.appendChild(document.createElement("span"));
        headerTextElement.textContent = headerText;
        headerElement.appendChild(this._createPunctuationElement(" {"));
        this._mixinBodyHeaderElements.push(headerTextElement);

        let contentsElement = blockElement.appendChild(document.createElement("div"));
        contentsElement.className = "block-contents";

        let footerElement = blockElement.appendChild(document.createElement("div"));
        footerElement.className = "block-footer";
        footerElement.appendChild(this._createPunctuationElement("}"));

        return contentsElement;
    }

    _createPunctuationElement(text)
    {
        let punctuationElement = document.createElement("span");
        punctuationElement.className = "punctuation";
        punctuationElement.textContent = text;
        return punctuationElement;
    }

    _handleSummaryMouseDown(event)
    {
        // A click in the prelude while it is edited moves the caret.
        if (event.button !== 0 || WI.modifierKeys.metaKey || this._preludeTextField?.editing)
            return;

        this.selected = true;
    }

    _handleSummaryKeyDown(event)
    {
        if (!this._selected)
            return;

        switch (event.key) {
        case "Escape":
            this.selected = false;
            break;
        case "ArrowRight":
            if (!this.expandable || this.expanded)
                return;
            this.expanded = true;
            break;
        case "ArrowLeft":
            if (!this.expanded)
                return;
            this.expanded = false;
            break;
        default:
            return;
        }

        event.stop();
    }

    _handleApplyRuleChanged(event)
    {
        this.needsLayout();
    }

    _handleSummaryCopy(event)
    {
        if (!this._selected)
            return;

        event.clipboardData.setData("text/plain", this._applyRule.generateFormattedText({multiline: true}));
        event.stop();
    }
};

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
    constructor(applyRule)
    {
        console.assert(applyRule instanceof WI.CSSApplyRule, applyRule);

        super();

        this._applyRule = applyRule;
        this._selected = false;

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

    applyFilter(filterText)
    {
        this._filterText = filterText;
        if (!this.didInitialLayout)
            this.updateLayout();

        let lowerCaseFilterText = filterText.toLowerCase();
        let matches = false;
        for (let element of [this._keywordElement, this._preludeElement]) {
            let elementMatches = element.textContent.toLowerCase().includes(lowerCaseFilterText);
            element.classList.toggle(WI.GeneralStyleDetailsSidebarPanel.FilterMatchSectionClassName, elementMatches);
            matches ||= elementMatches;
        }
        this._contentElement.classList.toggle(WI.GeneralStyleDetailsSidebarPanel.NoFilterMatchInPropertyClassName, !matches);
        return matches;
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

        this._summaryElement.removeChildren();
        this._render();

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

        // An @apply rule in a condition that isn't true, or whose mixin adds no rule matching the node, doesn't apply.
        this._summaryElement.classList.toggle("no-matching-rules", !this._applyRule.hasMatchingRules);

        this._contentElement = this._summaryElement.appendChild(document.createElement("span"));
        this._contentElement.className = "content";

        // The groupings of the @apply rule are blocks around it.
        this._keywordElement = this._contentElement.appendChild(document.createElement("span"));
        this._keywordElement.className = "at-keyword";
        this._keywordElement.textContent = "@apply";

        this._contentElement.append(" ");

        this._preludeElement = this._contentElement.appendChild(document.createElement("span"));
        this._preludeElement.className = "prelude";
        this._preludeElement.textContent = this._applyRule.text;

        if (this._applyRule.sourceCodeLocation) {
            this._preludeElement.classList.add("has-source-code-location");

            // Like for the declarations, Command-click shows where the @apply rule is.
            this._preludeElement.addEventListener("mousedown", (event) => {
                if (event.button !== 0 || !WI.modifierKeys.metaKey)
                    return;

                event.stop();
                WI.showSourceCodeLocation(this._applyRule.sourceCodeLocation, {
                    ignoreNetworkTab: true,
                    ignoreSearchTab: true,
                    initiatorHint: WI.TabBrowser.TabNavigationInitiator.LinkClick,
                });
            });
        }

        if (this._applyRule.contentsBlock) {
            this._contentElement.appendChild(this._createPunctuationElement(" { "));
            for (let declaration of this._applyRule.contentsBlock) {
                let declarationElement = this._contentElement.appendChild(document.createElement("span"));
                declarationElement.className = "contents-block-declaration";
                declarationElement.textContent = declaration;
                this._contentElement.append(" ");
            }
            this._contentElement.appendChild(this._createPunctuationElement("}"));
        } else
            this._contentElement.appendChild(this._createPunctuationElement(";"));

        let warningElement = this._summaryElement.appendChild(document.createElement("span"));
        warningElement.className = "warning";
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
        if (event.button !== 0 || WI.modifierKeys.metaKey)
            return;

        this.selected = true;
    }

    _handleSummaryKeyDown(event)
    {
        if (event.key !== "Escape" || !this._selected)
            return;

        event.stop();
        this.selected = false;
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

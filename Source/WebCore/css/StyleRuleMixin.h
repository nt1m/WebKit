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

#pragma once

#include "StyleRuleFunction.h"

namespace WebCore {

// https://drafts.csswg.org/css-mixins/#mixin-rule
class StyleRuleMixin final : public StyleRuleGroup {
public:
    using Parameter = StyleRuleFunction::Parameter;

    NODELETE static Ref<StyleRuleMixin> create(const AtomString& name, Vector<Parameter>&&, Vector<Ref<StyleRuleBase>>&&);

    Ref<StyleRuleMixin> copy() const { return adoptRef(*new StyleRuleMixin(*this)); }

    AtomString name() const { return m_name; }
    const Vector<Parameter>& parameters() const LIFETIME_BOUND { return m_parameters; }

private:
    StyleRuleMixin(const AtomString& name, Vector<Parameter>&&, Vector<Ref<StyleRuleBase>>&&);
    StyleRuleMixin(const StyleRuleMixin&);

    const AtomString m_name;
    const Vector<Parameter> m_parameters;
};

// https://drafts.csswg.org/css-mixins/#apply-rule
class StyleRuleApply final : public StyleRuleGroup {
public:
    NODELETE static Ref<StyleRuleApply> createStatement(const AtomString& name, FixedVector<Ref<CSSVariableData>>&& arguments);
    NODELETE static Ref<StyleRuleApply> createBlock(const AtomString& name, FixedVector<Ref<CSSVariableData>>&& arguments, Vector<Ref<StyleRuleBase>>&& contentsBlock);

    Ref<StyleRuleApply> copy() const { return adoptRef(*new StyleRuleApply(*this)); }

    AtomString name() const { return m_name; }
    const FixedVector<Ref<CSSVariableData>>& arguments() const LIFETIME_BOUND { return m_arguments; }

    // The child rules are the contents block.
    bool hasContentsBlock() const { return type() == StyleRuleType::ApplyBlock; }
    bool hasTooManyArgumentsFor(const StyleRuleMixin& mixin) const { return m_arguments.size() > mixin.parameters().size(); }

    // Each application of a mixin has its own private properties.
    PrivateScopeIdentifier privateScopeIdentifier() const { return m_privateScopeIdentifier; }

private:
    StyleRuleApply(StyleRuleType, const AtomString& name, FixedVector<Ref<CSSVariableData>>&&, Vector<Ref<StyleRuleBase>>&&);
    StyleRuleApply(const StyleRuleApply&);

    const AtomString m_name;
    const FixedVector<Ref<CSSVariableData>> m_arguments;
    const PrivateScopeIdentifier m_privateScopeIdentifier { PrivateScopeIdentifier::generate() };
};

// https://drafts.csswg.org/css-mixins/#contents-rule
class StyleRuleContents final : public StyleRuleGroup {
public:
    NODELETE static Ref<StyleRuleContents> createStatement();
    NODELETE static Ref<StyleRuleContents> createBlock(Vector<Ref<StyleRuleBase>>&& fallbackBlock);

    Ref<StyleRuleContents> copy() const { return adoptRef(*new StyleRuleContents(*this)); }

    // The child rules are the fallback block.
    bool hasFallbackBlock() const { return type() == StyleRuleType::ContentsBlock; }

private:
    StyleRuleContents(StyleRuleType, Vector<Ref<StyleRuleBase>>&&);
    StyleRuleContents(const StyleRuleContents&);
};

// The CSSOM of @apply, shared by CSSApplyStatementRule and CSSApplyBlockRule.
String applyRuleNameForBindings(const StyleRuleApply&);
Vector<String> applyRuleArgumentsForBindings(const StyleRuleApply&);
void serializeApplyRulePrelude(StringBuilder&, const StyleRuleApply&);

void serializeMixinPrelude(StringBuilder&, const StyleRuleMixin&);

}

SPECIALIZE_TYPE_TRAITS_BEGIN(WebCore::StyleRuleMixin)
    static bool isType(const WebCore::StyleRuleBase& rule) { return rule.type() == WebCore::StyleRuleType::Mixin; }
SPECIALIZE_TYPE_TRAITS_END()

SPECIALIZE_TYPE_TRAITS_BEGIN(WebCore::StyleRuleApply)
    static bool isType(const WebCore::StyleRuleBase& rule) { return rule.isApplyRule(); }
SPECIALIZE_TYPE_TRAITS_END()

SPECIALIZE_TYPE_TRAITS_BEGIN(WebCore::StyleRuleContents)
    static bool isType(const WebCore::StyleRuleBase& rule) { return rule.isContentsRule(); }
SPECIALIZE_TYPE_TRAITS_END()

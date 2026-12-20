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

}

SPECIALIZE_TYPE_TRAITS_BEGIN(WebCore::StyleRuleMixin)
    static bool isType(const WebCore::StyleRuleBase& rule) { return rule.type() == WebCore::StyleRuleType::Mixin; }
SPECIALIZE_TYPE_TRAITS_END()

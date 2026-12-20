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

#include "config.h"
#include "CSSApplyStatementRule.h"

#include "StyleRuleMixin.h"

namespace WebCore {

Ref<CSSApplyStatementRule> CSSApplyStatementRule::create(StyleRuleApply& rule, CSSStyleSheet* parent)
{
    return adoptRef(*new CSSApplyStatementRule(rule, parent));
}

CSSApplyStatementRule::CSSApplyStatementRule(StyleRuleApply& rule, CSSStyleSheet* parent)
    : CSSRule(parent)
    , m_applyRule(rule)
{
    ASSERT(!rule.hasContentsBlock());
}

CSSApplyStatementRule::~CSSApplyStatementRule() = default;

String CSSApplyStatementRule::name() const
{
    return applyRuleNameForBindings(m_applyRule);
}

Vector<String> CSSApplyStatementRule::getArguments() const
{
    return applyRuleArgumentsForBindings(m_applyRule);
}

// https://drafts.csswg.org/css-mixins/#serialize-a-cssapplystatementrule
String CSSApplyStatementRule::cssText() const
{
    StringBuilder builder;
    builder.append("@apply "_s);
    serializeApplyRulePrelude(builder, m_applyRule);
    builder.append(';');
    return builder.toString();
}

void CSSApplyStatementRule::reattach(StyleRuleBase& rule)
{
    m_applyRule = downcast<StyleRuleApply>(rule);
}

} // namespace WebCore

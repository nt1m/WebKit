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
#include "CSSApplyBlockRule.h"

#include "StyleRuleMixin.h"

namespace WebCore {

Ref<CSSApplyBlockRule> CSSApplyBlockRule::create(StyleRuleApply& rule, CSSStyleSheet* parent)
{
    return adoptRef(*new CSSApplyBlockRule(rule, parent));
}

CSSApplyBlockRule::CSSApplyBlockRule(StyleRuleApply& rule, CSSStyleSheet* parent)
    : CSSGroupingRule(rule, parent)
{
    ASSERT(rule.hasContentsBlock());
}

String CSSApplyBlockRule::name() const
{
    return applyRuleNameForBindings(styleRuleApply());
}

Vector<String> CSSApplyBlockRule::getArguments() const
{
    return applyRuleArgumentsForBindings(styleRuleApply());
}

// https://drafts.csswg.org/css-mixins/#serialize-a-cssapplyblockrule
String CSSApplyBlockRule::cssText() const
{
    StringBuilder builder;
    builder.append("@apply "_s);
    serializeApplyRulePrelude(builder, styleRuleApply());
    builder.append(' ');
    appendSingleLineCSSTextForItems(builder);
    return builder.toString();
}

const StyleRuleApply& CSSApplyBlockRule::styleRuleApply() const
{
    return downcast<StyleRuleApply>(groupRule());
}

} // namespace WebCore

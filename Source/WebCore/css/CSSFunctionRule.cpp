/*
 * Copyright (C) 2025 Apple Inc. All rights reserved.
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
#include "CSSFunctionRule.h"

#include "CSSMarkup.h"
#include "FunctionParameter.h"
#include "StyleRuleFunction.h"

namespace WebCore {

Ref<CSSFunctionRule> CSSFunctionRule::create(StyleRuleFunction& rule, CSSStyleSheet* parent)
{
    return adoptRef(*new CSSFunctionRule(rule, parent));
}

CSSFunctionRule::CSSFunctionRule(StyleRuleFunction& rule, CSSStyleSheet* parent)
    : CSSGroupingRule(rule, parent)
{
}

String CSSFunctionRule::name() const
{
    return styleRuleFunction().name();
}

Vector<FunctionParameter> CSSFunctionRule::getParameters() const
{
    return functionParametersForBindings(styleRuleFunction().parameters());
}

String CSSFunctionRule::returnType() const
{
    StringBuilder builder;
    serializeCustomPropertySyntax(builder, styleRuleFunction().returnType());
    return builder.toString();
}

String CSSFunctionRule::cssText() const
{
    StringBuilder builder;
    builder.append("@function "_s);
    serializeIdentifier(builder, name());
    builder.append('(');
    serializeFunctionParameters(builder, styleRuleFunction().parameters());
    builder.append(')');

    if (auto& returnType = styleRuleFunction().returnType(); !returnType.isUniversal()) {
        builder.append(" returns "_s);
        serializeCustomPropertySyntaxAsCSSType(builder, returnType);
    }

    builder.append(" { "_s);

    for (unsigned index = 0; index < length(); ++index) {
        Ref rule = *item(index);
        auto ruleText = rule->cssText();
        builder.append(ruleText, ' ');
    }
    builder.append('}');

    return builder.toString();

}

const StyleRuleFunction& CSSFunctionRule::styleRuleFunction() const
{
    return downcast<StyleRuleFunction>(groupRule());
}

}

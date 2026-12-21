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
#include "StyleRuleFunction.h"

#include "CSSMarkup.h"
#include "FunctionParameter.h"
#include "MutableStyleProperties.h"
#include "StylePropertiesInlines.h"

namespace WebCore {

Ref<StyleRuleFunction> StyleRuleFunction::create(const AtomString& name, Vector<Parameter>&& parameters, CSSCustomPropertySyntax&& returnType, Vector<Ref<StyleRuleBase>>&& rules)
{
    return adoptRef(*new StyleRuleFunction(name, WTF::move(parameters), WTF::move(returnType), WTF::move(rules)));
}

StyleRuleFunction::StyleRuleFunction(const AtomString& name, Vector<Parameter>&& parameters, CSSCustomPropertySyntax&& returnType, Vector<Ref<StyleRuleBase>>&& rules)
    : StyleRuleGroup(StyleRuleType::Function, WTF::move(rules))
    , m_name(name)
    , m_parameters(WTF::move(parameters))
    , m_returnType(WTF::move(returnType))
{
}

StyleRuleFunction::StyleRuleFunction(const StyleRuleFunction&) = default;

StyleRuleFunctionDeclarations::StyleRuleFunctionDeclarations(Ref<StyleProperties>&& properties)
    : StyleRuleBase(StyleRuleType::FunctionDeclarations)
    , m_properties(WTF::move(properties))
{
}

StyleRuleFunctionDeclarations::StyleRuleFunctionDeclarations(const StyleRuleFunctionDeclarations& other)
    : StyleRuleBase(other)
    , m_properties(protect(other.m_properties)->mutableCopy())
{
}

MutableStyleProperties& StyleRuleFunctionDeclarations::mutableProperties()
{
    Ref properties = m_properties;

    if (!is<MutableStyleProperties>(properties))
        m_properties = properties->mutableCopy();

    return downcast<MutableStyleProperties>(m_properties.get());
}

Vector<FunctionParameter> functionParametersForBindings(const Vector<StyleRuleFunction::Parameter>& parameters)
{
    return WTF::map(parameters, [](const auto& parameter) {
        RefPtr defaultValue = parameter.defaultValue;
        StringBuilder type;
        serializeCustomPropertySyntax(type, parameter.type);
        return FunctionParameter {
            .name = parameter.name,
            .type = type.toString(),
            // FIXME: The spec says:
            //   "The default value of the function parameter, or `null` if the argument does not have a default".
            // But WPT tests currently expect the value to missing/undefined, not `null`, so we are using
            // `std::nullopt` instead of `nullString()`. See https://github.com/w3c/csswg-drafts/issues/13394.
            .defaultValue = defaultValue ? std::make_optional(defaultValue->serialize()) : std::nullopt
        };
    });
}

// https://drafts.csswg.org/css-mixins/#serialize-a-function-parameter
void serializeFunctionParameters(StringBuilder& builder, const Vector<StyleRuleFunction::Parameter>& parameters)
{
    auto separator = ""_s;
    for (auto& parameter : parameters) {
        builder.append(separator);
        serializeIdentifier(builder, parameter.name);

        if (!parameter.type.isUniversal()) {
            builder.append(' ');
            serializeCustomPropertySyntaxAsCSSType(builder, parameter.type);
        }

        if (RefPtr defaultValue = parameter.defaultValue)
            builder.append(": "_s, defaultValue->serialize());
        separator = ", "_s;
    }
}

void serializeFunctionPrelude(StringBuilder& builder, const StyleRuleFunction& function)
{
    serializeIdentifier(builder, function.name());
    builder.append('(');
    serializeFunctionParameters(builder, function.parameters());
    builder.append(')');

    if (auto& returnType = function.returnType(); !returnType.isUniversal()) {
        builder.append(" returns "_s);
        serializeCustomPropertySyntaxAsCSSType(builder, returnType);
    }
}

}

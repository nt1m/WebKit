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
#include "StyleRuleMixin.h"

#include "CSSMarkup.h"
#include "CSSSubstitutionParser.h"
#include <wtf/text/StringBuilder.h>

namespace WebCore {

Ref<StyleRuleMixin> StyleRuleMixin::create(const AtomString& name, Vector<Parameter>&& parameters, Vector<Ref<StyleRuleBase>>&& rules)
{
    return adoptRef(*new StyleRuleMixin(name, WTF::move(parameters), WTF::move(rules)));
}

StyleRuleMixin::StyleRuleMixin(const AtomString& name, Vector<Parameter>&& parameters, Vector<Ref<StyleRuleBase>>&& rules)
    : StyleRuleGroup(StyleRuleType::Mixin, WTF::move(rules))
    , m_name(name)
    , m_parameters(WTF::move(parameters))
{
}

StyleRuleMixin::StyleRuleMixin(const StyleRuleMixin&) = default;

Ref<StyleRuleApply> StyleRuleApply::createStatement(const AtomString& name, FixedVector<Ref<CSSVariableData>>&& arguments)
{
    return adoptRef(*new StyleRuleApply(StyleRuleType::ApplyStatement, name, WTF::move(arguments), { }));
}

Ref<StyleRuleApply> StyleRuleApply::createBlock(const AtomString& name, FixedVector<Ref<CSSVariableData>>&& arguments, Vector<Ref<StyleRuleBase>>&& contentsBlock)
{
    return adoptRef(*new StyleRuleApply(StyleRuleType::ApplyBlock, name, WTF::move(arguments), WTF::move(contentsBlock)));
}

StyleRuleApply::StyleRuleApply(StyleRuleType type, const AtomString& name, FixedVector<Ref<CSSVariableData>>&& arguments, Vector<Ref<StyleRuleBase>>&& contentsBlock)
    : StyleRuleGroup(type, WTF::move(contentsBlock))
    , m_name(name)
    , m_arguments(WTF::move(arguments))
{
}

StyleRuleApply::StyleRuleApply(const StyleRuleApply& other)
    : StyleRuleGroup(other)
    , m_name(other.m_name)
    , m_arguments(other.m_arguments)
{
}

Ref<StyleRuleContents> StyleRuleContents::createStatement()
{
    return adoptRef(*new StyleRuleContents(StyleRuleType::ContentsStatement, { }));
}

Ref<StyleRuleContents> StyleRuleContents::createBlock(Vector<Ref<StyleRuleBase>>&& fallbackBlock)
{
    return adoptRef(*new StyleRuleContents(StyleRuleType::ContentsBlock, WTF::move(fallbackBlock)));
}

StyleRuleContents::StyleRuleContents(StyleRuleType type, Vector<Ref<StyleRuleBase>>&& fallbackBlock)
    : StyleRuleGroup(type, WTF::move(fallbackBlock))
{
}

StyleRuleContents::StyleRuleContents(const StyleRuleContents&) = default;

String applyRuleNameForBindings(const StyleRuleApply& rule)
{
    StringBuilder builder;
    serializeIdentifier(builder, rule.name());
    return builder.toString();
}

Vector<String> applyRuleArgumentsForBindings(const StyleRuleApply& rule)
{
    return WTF::map(rule.arguments().span(), [](auto& argument) {
        return argument->serialize();
    });
}

// https://drafts.csswg.org/css-mixins/#serialize-a-function-argument
static void serializeFunctionArgument(StringBuilder& builder, const CSSVariableData& argument)
{
    auto serializedArgument = argument.serialize();

    // An argument starting with <dashed-ident> <colon> is reserved for named arguments, so it is only valid in braces.
    // https://github.com/w3c/csswg-drafts/issues/11749
    auto needsBraces = [&] {
        auto range = argument.tokenRange();
        if (CSSSubstitutionParser::startsWithReservedNamedArgument(range))
            return true;
        for (; !range.atEnd(); range.consumeComponentValue()) {
            if (range.peek().type() == CommaToken || range.peek().type() == LeftBraceToken)
                return true;
        }
        return false;
    };

    if (!needsBraces()) {
        builder.append(serializedArgument);
        return;
    }
    builder.append("{ "_s, serializedArgument, " }"_s);
}

// https://drafts.csswg.org/css-mixins/#serialize-an-apply-prelude
void serializeMixinPrelude(StringBuilder& builder, const StyleRuleMixin& rule)
{
    serializeIdentifier(builder, rule.name());

    if (auto& parameters = rule.parameters(); !parameters.isEmpty()) {
        builder.append('(');
        serializeFunctionParameters(builder, parameters);
        builder.append(')');
    }
}

void serializeApplyRulePrelude(StringBuilder& builder, const StyleRuleApply& rule)
{
    serializeIdentifier(builder, rule.name());

    auto& arguments = rule.arguments();
    if (arguments.isEmpty())
        return;

    builder.append('(');
    auto separator = ""_s;
    for (auto& argument : arguments) {
        builder.append(separator);
        serializeFunctionArgument(builder, argument);
        separator = ", "_s;
    }
    // A final empty argument is dropped when parsing, so keep it with an extra comma.
    if (arguments.last()->tokens().isEmpty())
        builder.append(',');
    builder.append(')');
}

}

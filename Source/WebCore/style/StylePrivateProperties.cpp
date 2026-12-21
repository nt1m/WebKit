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
#include "StylePrivateProperties.h"

#include "CSSCustomPropertyValue.h"
#include "CSSParserContext.h"
#include "CSSParserToken.h"
#include "CSSParserTokenRange.h"
#include "CSSPropertyParser.h"
#include "CSSShorthandSubstitutionValue.h"
#include "CSSSubstitutionParser.h"
#include "CSSSubstitutionValue.h"
#include "CSSVariableData.h"
#include "ContainerQueryFeatures.h"
#include "GenericMediaQueryParser.h"
#include "ImmutableStyleProperties.h"
#include "StylePropertiesInlines.h"
#include <wtf/text/MakeString.h>

namespace WebCore::Style {

static void addCustomPropertyNames(const StyleProperties& properties, HashSet<AtomString>& names)
{
    for (auto property : properties) {
        if (property.id() == CSSPropertyID::Custom)
            names.add(downcast<CSSCustomPropertyValue>(*property.value()).name());
    }
}

static void collectPrivatePropertyNames(const Vector<Ref<StyleRuleBase>>& rules, bool isInPrivateRule, PrivatePropertyNames& privateNames)
{
    for (auto& rule : rules) {
        if (RefPtr privateRule = dynamicDowncast<StyleRulePrivate>(rule)) {
            if (!privateNames.firstPrivateRuleIdentifier)
                privateNames.firstPrivateRuleIdentifier = privateRule->privateScopeIdentifier();
            addCustomPropertyNames(privateRule->properties(), privateNames.names);
            collectPrivatePropertyNames(privateRule->nestedRules(), true, privateNames);
            continue;
        }
        if (isInPrivateRule) {
            if (RefPtr nestedDeclarations = dynamicDowncast<StyleRuleNestedDeclarations>(rule)) {
                addCustomPropertyNames(nestedDeclarations->properties(), privateNames.names);
                continue;
            }
            // "A @property rule inside of a @private rule defines a private property name for the parent style rule."
            if (RefPtr propertyRule = dynamicDowncast<StyleRuleProperty>(rule)) {
                privateNames.names.add(propertyRule->descriptor().name);
                continue;
            }
        }
        if (rule->isNestedGroupRule())
            collectPrivatePropertyNames(uncheckedDowncast<StyleRuleGroup>(rule).childRules(), isInPrivateRule, privateNames);
    }
}

PrivatePropertyNames privatePropertyNames(const Vector<Ref<StyleRuleBase>>& rules)
{
    PrivatePropertyNames privateNames;
    collectPrivatePropertyNames(rules, false, privateNames);
    return privateNames;
}

// The CSSOM doesn't take the custom property names starting with U+0000, which the CSS tokenizer replaces.
AtomString makeHiddenPrivatePropertyName(StringView privateScopeKey, const AtomString& name)
{
    ASSERT(!privateScopeKey.contains('-'));
    return makeAtomString("--"_s, char16_t { 0 }, privateScopeKey, name);
}

// The keys are numbers separated by dots, and the names start with "--".
std::optional<HiddenPrivatePropertyName> parseHiddenPrivatePropertyName(StringView hiddenName)
{
    if (!hiddenName.startsWith("--"_s) || hiddenName.length() < 3 || hiddenName[2])
        return std::nullopt;
    auto nameStart = hiddenName.find("--"_s, 3);
    if (nameStart == notFound)
        return std::nullopt;
    return HiddenPrivatePropertyName { hiddenName.substring(3, nameStart - 3), hiddenName.substring(nameStart) };
}

HashMap<AtomString, WTF::String> privateScopeKeys(const StyleProperties& propertiesWithHiddenNames)
{
    HashMap<AtomString, WTF::String> keys;
    for (auto property : propertiesWithHiddenNames) {
        RefPtr value = dynamicDowncast<CSSCustomPropertyValue>(property.value());
        if (!value)
            continue;
        if (auto hiddenName = parseHiddenPrivatePropertyName(value->name()))
            keys.add(hiddenName->name.toAtomString(), hiddenName->privateScopeKey.toString());
    }
    return keys;
}

// Renames the custom properties that the arbitrary substitution functions refer to: the first argument of var() and inherit(),
// and the style() queries in the conditions of if(). Other tokens, like a style() query that is a value, aren't references and
// keep their names.
// FIXME: The names that ident() makes at substitution time refer to the custom properties, not to the private properties.
class PrivatePropertyReferenceRenamer {
public:
    PrivatePropertyReferenceRenamer(const CSSVariableData& data, const HiddenPrivatePropertyNames& hiddenNames)
        : m_tokens(data.tokens().span())
        , m_context(data.context())
        , m_hiddenNames(hiddenNames)
    {
    }

    std::optional<Vector<CSSParserToken>> rename()
    {
        renameReferences(CSSParserTokenRange { m_tokens }, IsInIfCondition::No);
        if (m_renamedTokens.isEmpty())
            return std::nullopt;
        return WTF::move(m_renamedTokens);
    }

private:
    enum class IsInIfCondition : bool { No, Yes };

    void renameReferences(CSSParserTokenRange range, IsInIfCondition isInIfCondition)
    {
        while (!range.atEnd()) {
            if (range.peek().getBlockType() != CSSParserToken::BlockStart) {
                range.consume();
                continue;
            }
            auto& blockStart = range.peek();
            renameReferencesInBlock(blockStart, range.consumeBlock(), isInIfCondition);
        }
    }

    void renameReferencesInBlock(const CSSParserToken& blockStart, CSSParserTokenRange block, IsInIfCondition isInIfCondition)
    {
        switch (CSSSubstitutionParser::substitutionFunction(blockStart, m_context).value_or(CSSValueID::Invalid)) {
        case CSSValueID::Var:
        case CSSValueID::Inherit:
            renameNameArgument(block, isInIfCondition);
            return;
        case CSSValueID::If:
            renameIfArguments(block, isInIfCondition);
            return;
        default:
            break;
        }
        if (isInIfCondition == IsInIfCondition::Yes && blockStart.type() == FunctionToken && blockStart.functionId() == CSSValueID::Style) {
            renameStyleQuery(block);
            return;
        }
        renameReferences(block, isInIfCondition);
    }

    // var( <custom-property-name> , <declaration-value>? ) and inherit( <custom-property-name> , <declaration-value>? )
    void renameNameArgument(CSSParserTokenRange arguments, IsInIfCondition isInIfCondition)
    {
        arguments.consumeWhitespace();
        if (!arguments.atEnd() && arguments.peek().type() == IdentToken)
            renameIfPrivate(arguments.consume());
        renameReferences(arguments, isInIfCondition);
    }

    void renameIfArguments(CSSParserTokenRange arguments, IsInIfCondition isInIfCondition)
    {
        while (!arguments.atEnd()) {
            auto branch = CSSSubstitutionParser::consumeIfArgumentsBranch(arguments);
            renameReferences(branch.condition, IsInIfCondition::Yes);
            if (branch.value)
                renameReferences(*branch.value, isInIfCondition);
        }
    }

    // In a <style-query>, the names of the features and the <custom-property-name> operands of <style-range> refer to custom
    // properties, but a <style-feature-value> after the colon of a <style-feature-plain> doesn't.
    void renameStyleQuery(CSSParserTokenRange range)
    {
        while (!range.atEnd()) {
            auto& token = range.peek();
            if (token.type() == ColonToken) {
                range.consume();
                renameReferences(range, IsInIfCondition::No);
                return;
            }
            if (token.getBlockType() == CSSParserToken::BlockStart) {
                auto block = range.consumeBlock();
                if (token.type() == LeftParenthesisToken)
                    renameStyleQuery(block);
                else
                    renameReferencesInBlock(token, block, IsInIfCondition::Yes);
                continue;
            }
            renameIfPrivate(range.consume());
        }
    }

    void renameIfPrivate(const CSSParserToken& token)
    {
        if (token.type() != IdentToken || !isCustomPropertyName(token.value()))
            return;
        auto hiddenName = m_hiddenNames.get(token.value().toAtomString());
        if (hiddenName.isNull())
            return;
        if (m_renamedTokens.isEmpty())
            m_renamedTokens = Vector<CSSParserToken>(m_tokens);
        // The renamed token refers to the hidden name until the tokens are copied into a CSSVariableData.
        m_renamedTokens[&token - m_tokens.data()] = CSSParserToken(IdentToken, hiddenName);
    }

    std::span<const CSSParserToken> m_tokens;
    const CSSParserContext& m_context;
    const HiddenPrivatePropertyNames& m_hiddenNames;
    Vector<CSSParserToken> m_renamedTokens;
};

RefPtr<CSSVariableData> renamePrivatePropertyReferences(const CSSVariableData& data, const HiddenPrivatePropertyNames& hiddenNames)
{
    auto renamedTokens = PrivatePropertyReferenceRenamer { data, hiddenNames }.rename();
    if (!renamedTokens)
        return nullptr;
    return CSSVariableData::create(CSSParserTokenRange { *renamedTokens }, data.isAttrTainted(), data.context());
}

static RefPtr<CSSSubstitutionValue> renamePrivatePropertyReferences(const CSSSubstitutionValue& value, const HiddenPrivatePropertyNames& hiddenNames)
{
    RefPtr data = renamePrivatePropertyReferences(value.data(), hiddenNames);
    if (!data)
        return nullptr;
    return value.copyWithData(data.releaseNonNull());
}

static RefPtr<CSSCustomPropertyValue> renamePrivateProperty(const CSSCustomPropertyValue& value, const HiddenPrivatePropertyNames& hiddenNames)
{
    auto name = hiddenNames.get(value.name());
    bool isRenamed = !name.isNull();
    if (!isRenamed)
        name = value.name();

    return WTF::switchOn(value.value(),
        [&](const Ref<CSSSubstitutionValue>& substitutionValue) -> RefPtr<CSSCustomPropertyValue> {
            RefPtr renamedValue = renamePrivatePropertyReferences(substitutionValue, hiddenNames);
            if (!renamedValue && !isRenamed)
                return nullptr;
            return CSSCustomPropertyValue::createUnresolved(name, renamedValue ? renamedValue.releaseNonNull() : substitutionValue.copyRef());
        },
        [&](const Ref<CSSVariableData>& data) -> RefPtr<CSSCustomPropertyValue> {
            if (!isRenamed)
                return nullptr;
            return CSSCustomPropertyValue::createSyntaxAll(name, data.copyRef());
        },
        [&](CSSWideKeyword keyword) -> RefPtr<CSSCustomPropertyValue> {
            if (!isRenamed)
                return nullptr;
            return CSSCustomPropertyValue::createWithCSSWideKeyword(name, keyword);
        });
}

static RefPtr<CSSValue> renamePrivateProperty(CSSValue& value, const HiddenPrivatePropertyNames& hiddenNames, HashMap<Ref<CSSShorthandSubstitutionValue>, RefPtr<CSSShorthandSubstitutionValue>>& renamedShorthandValues)
{
    if (RefPtr customPropertyValue = dynamicDowncast<CSSCustomPropertyValue>(value))
        return renamePrivateProperty(*customPropertyValue, hiddenNames);
    if (RefPtr substitutionValue = dynamicDowncast<CSSSubstitutionValue>(value))
        return renamePrivatePropertyReferences(*substitutionValue, hiddenNames);
    if (RefPtr shorthandSubstitutionValue = dynamicDowncast<CSSShorthandSubstitutionValue>(value)) {
        // The longhands of a shorthand with substitution functions share its value, which caches the parsed shorthand.
        return renamedShorthandValues.ensure(*shorthandSubstitutionValue, [&] -> RefPtr<CSSShorthandSubstitutionValue> {
            RefPtr shorthandValue = renamePrivatePropertyReferences(shorthandSubstitutionValue->shorthandValue(), hiddenNames);
            if (!shorthandValue)
                return nullptr;
            return CSSShorthandSubstitutionValue::create(shorthandSubstitutionValue->shorthandPropertyId(), shorthandValue.releaseNonNull());
        }).iterator->value;
    }
    return nullptr;
}

RefPtr<StyleProperties> renamePrivateProperties(const StyleProperties& properties, const HiddenPrivatePropertyNames& hiddenNames)
{
    Vector<CSSProperty> renamedProperties;
    HashMap<Ref<CSSShorthandSubstitutionValue>, RefPtr<CSSShorthandSubstitutionValue>> renamedShorthandValues;
    for (unsigned index = 0; index < properties.propertyCount(); ++index) {
        auto property = properties.propertyAt(index);
        RefPtr renamedValue = renamePrivateProperty(*property.value(), hiddenNames, renamedShorthandValues);
        if (!renamedValue && renamedProperties.isEmpty())
            continue;
        if (renamedProperties.isEmpty()) {
            renamedProperties.reserveInitialCapacity(properties.propertyCount());
            for (unsigned previousIndex = 0; previousIndex < index; ++previousIndex)
                renamedProperties.append(properties.propertyAt(previousIndex).toCSSProperty());
        }
        if (renamedValue)
            renamedProperties.append(CSSProperty(property.toCSSProperty().metadata(), renamedValue.releaseNonNull()));
        else
            renamedProperties.append(property.toCSSProperty());
    }
    if (renamedProperties.isEmpty())
        return nullptr;
    return ImmutableStyleProperties::create(renamedProperties.span(), properties.cssParserMode());
}

static RefPtr<CSSCustomPropertyValue> renamePrivatePropertyReferences(const CSSCustomPropertyValue& value, MQ::Syntax syntax, const HiddenPrivatePropertyNames& hiddenNames)
{
    // A bare <custom-property-name> operand of a <style-range> is evaluated as var(), unlike the value of a <style-feature-plain>.
    if (syntax == MQ::Syntax::Range) {
        if (auto name = MQ::bareCustomPropertyName(value.tokens().span()); !name.isNull()) {
            auto hiddenName = hiddenNames.get(name);
            if (hiddenName.isNull())
                return nullptr;
            CSSParserToken token { IdentToken, hiddenName };
            return CSSCustomPropertyValue::createSyntaxAll(hiddenName, CSSVariableData::create(CSSParserTokenRange { std::span { &token, 1 } }));
        }
    }
    return renamePrivateProperty(value, hiddenNames);
}

static bool renamePrivatePropertyReferences(MQ::Value& value, MQ::Syntax syntax, const HiddenPrivatePropertyNames& hiddenNames)
{
    auto* customPropertyValue = std::get_if<Ref<CSSCustomPropertyValue>>(&value);
    if (!customPropertyValue)
        return false;
    RefPtr renamedValue = renamePrivatePropertyReferences(customPropertyValue->get(), syntax, hiddenNames);
    if (!renamedValue)
        return false;
    value = renamedValue.releaseNonNull();
    return true;
}

static bool renamePrivatePropertyReferences(MQ::Feature& feature, const HiddenPrivatePropertyNames& hiddenNames)
{
    if (feature.schema != &CQ::Features::style())
        return false;

    bool isRenamed = false;
    if (!feature.name.isNull()) {
        if (auto hiddenName = hiddenNames.get(feature.name); !hiddenName.isNull()) {
            feature.name = hiddenName;
            isRenamed = true;
        }
    }
    if (feature.subject) {
        // The subject is shared with the original feature.
        auto subject = *feature.subject;
        if (renamePrivatePropertyReferences(subject, feature.syntax, hiddenNames)) {
            feature.subject = Box<MQ::Value>::create(WTF::move(subject));
            isRenamed = true;
        }
    }
    if (renamePrivatePropertyReferences(feature.leftComparison.value, feature.syntax, hiddenNames))
        isRenamed = true;
    if (renamePrivatePropertyReferences(feature.rightComparison.value, feature.syntax, hiddenNames))
        isRenamed = true;
    return isRenamed;
}

static bool renamePrivatePropertyReferences(MQ::Condition& condition, const HiddenPrivatePropertyNames& hiddenNames)
{
    bool isRenamed = false;
    for (auto& queryInParens : condition.queries) {
        bool isQueryRenamed = WTF::switchOn(queryInParens,
            [&](MQ::Condition& nestedCondition) {
                return renamePrivatePropertyReferences(nestedCondition, hiddenNames);
            },
            [&](MQ::Feature& feature) {
                return renamePrivatePropertyReferences(feature, hiddenNames);
            },
            [](MQ::GeneralEnclosed&) {
                return false;
            });
        if (isQueryRenamed)
            isRenamed = true;
    }
    return isRenamed;
}

std::optional<CQ::ContainerQuery> renamePrivatePropertyReferences(const CQ::ContainerQuery& query, const HiddenPrivatePropertyNames& hiddenNames)
{
    // Like for invalidation, the names of the custom properties that the style() queries read.
    HashSet<AtomString> names;
    for (auto& condition : query) {
        MQ::traverseFeatures(condition.condition, [&](auto& feature) {
            CQ::collectCustomPropertyNames(feature, names);
        });
    }
    if (!std::ranges::any_of(names, [&](auto& name) { return hiddenNames.contains(name); }))
        return std::nullopt;

    auto renamedQuery = query;
    bool isRenamed = false;
    for (auto& condition : renamedQuery) {
        if (renamePrivatePropertyReferences(condition.condition, hiddenNames))
            isRenamed = true;
    }
    if (!isRenamed)
        return std::nullopt;
    return renamedQuery;
}

} // namespace WebCore::Style

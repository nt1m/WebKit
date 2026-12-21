/*
 * Copyright (C) 1999 Lars Knoll (knoll@kde.org)
 *           (C) 2004-2005 Allan Sandfeld Jensen (kde@carewolf.com)
 * Copyright (C) 2006, 2007 Nicholas Shanks (webkit@nickshanks.com)
 * Copyright (C) 2005-2025 Apple Inc. All rights reserved.
 * Copyright (C) 2007 Alexey Proskuryakov <ap@webkit.org>
 * Copyright (C) 2007, 2008 Eric Seidel <eric@webkit.org>
 * Copyright (C) 2008, 2009 Torch Mobile Inc. All rights reserved. (http://www.torchmobile.com/)
 * Copyright (c) 2011, Code Aurora Forum. All rights reserved.
 * Copyright (C) Research In Motion Limited 2011. All rights reserved.
 * Copyright (C) 2012 Google Inc. All rights reserved.
 *
 * This library is free software; you can redistribute it and/or
 * modify it under the terms of the GNU Library General Public
 * License as published by the Free Software Foundation; either
 * version 2 of the License, or (at your option) any later version.
 *
 * This library is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the GNU
 * Library General Public License for more details.
 *
 * You should have received a copy of the GNU Library General Public License
 * along with this library; see the file COPYING.LIB.  If not, write to
 * the Free Software Foundation, Inc., 51 Franklin Street, Fifth Floor,
 * Boston, MA 02110-1301, USA.
 */

#include "config.h"
#include "RuleSetBuilder.h"

#include "CSSCounterStyleRegistry.h"
#include "CSSCounterStyleRule.h"
#include "CSSCustomPropertyValue.h"
#include "CSSEnvironmentMapRule.h"
#include "CSSFontSelector.h"
#include "CSSKeyframesRule.h"
#include "CSSParser.h"
#include "CSSPositionTryRule.h"
#include "CSSPropertyParser.h"
#include "CSSPropertyParserConsumer+Ident.h"
#include "CSSSelectorParser.h"
#include "CSSStyleSheet.h"
#include "CSSSubstitutionParser.h"
#include "CSSSubstitutionValue.h"
#include "CSSViewTransitionRule.h"
#include "CustomFunctionRegistry.h"
#include "Document.h"
#include "DocumentInlines.h"
#include "ImmutableStyleProperties.h"
#include "MediaQueryEvaluator.h"
#include "MutableCSSSelector.h"
#include "StyleCustomPropertyRegistry.h"
#include "StyleDocumentScope.h"
#include "StylePrivateProperties.h"
#include "StyleResolver.h"
#include "StyleRuleFunction.h"
#include "StyleRuleImport.h"
#include "StyleRuleMixin.h"
#include "StyleRuleTypeSwitch.h"
#include "StyleSheetContents.h"
#include <ranges>
#include <wtf/CryptographicallyRandomNumber.h>
#include <wtf/SetForScope.h>

namespace WebCore::Style {

RuleSetBuilder::RuleSetBuilder(RuleSet& ruleSet, const MQ::MediaQueryEvaluator& evaluator, Resolver* resolver, ShrinkToFit shrinkToFit)
    : m_ruleSet(&ruleSet)
    , m_mediaQueryCollector({ evaluator })
    , m_resolver(resolver)
    , m_shrinkToFit(shrinkToFit)
{
    RELEASE_ASSERT(!m_ruleSet->m_isBuilding);
    m_ruleSet->m_isBuilding = true;
}

RuleSetBuilder::RuleSetBuilder(const MQ::MediaQueryEvaluator& evaluator)
    : m_mediaQueryCollector({ evaluator, true })
{
}

RuleSetBuilder::~RuleSetBuilder()
{
    if (!m_ruleSet)
        return;

    updateCascadeLayerPriorities();
    updateDynamicMediaQueries();
    addMutatingRulesToResolver();

    if (m_shrinkToFit == ShrinkToFit::Enable)
        m_ruleSet->shrinkToFit();

    m_ruleSet->m_isBuilding = false;
}

void RuleSetBuilder::addRulesFromSheet(const StyleSheetContents& sheet, const Box<const MQ::MediaQueryList>& sheetQuery)
{
    auto canUseDynamicMediaQueryEvaluation = [&] {
        if (!m_resolver)
            return false;

        RuleSetBuilder dynamicEvaluationScanner(m_mediaQueryCollector.evaluator);
        if (dynamicEvaluationScanner.m_mediaQueryCollector.pushAndEvaluate(sheetQuery))
            dynamicEvaluationScanner.addRulesFromSheetContents(sheet);
        dynamicEvaluationScanner.m_mediaQueryCollector.pop(sheetQuery);

        return !dynamicEvaluationScanner.requiresStaticMediaQueryEvaluation;
    };

    m_mediaQueryCollector.collectDynamic = canUseDynamicMediaQueryEvaluation();

    if (m_mediaQueryCollector.pushAndEvaluate(sheetQuery))
        addRulesFromSheetContents(sheet);
    m_mediaQueryCollector.pop(sheetQuery);
}

void RuleSetBuilder::addChildRules(const Vector<Ref<StyleRuleBase>>& rules)
{
    for (auto& rule : rules) {
        if (requiresStaticMediaQueryEvaluation)
            return;
        addChildRule(rule);
    }
}

void RuleSetBuilder::addChildRule(Ref<StyleRuleBase> rule)
{
    if (m_isCollectingMixins) {
        collectMixins(rule);
        return;
    }

    if (!m_mixinApplicationStack.isEmpty() && !canAddForMixinApplication())
        return;

    switch (rule->type()) {
    case StyleRuleType::StyleWithNesting:
        if (!m_ruleSet)
            return;
        if (!m_mixinApplicationStack.isEmpty()) {
            addAppliedMixinRule(uncheckedDowncast<StyleRuleWithNesting>(rule));
            return;
        }
        addStyleRule(uncheckedDowncast<StyleRuleWithNesting>(rule));
        return;

    case StyleRuleType::Style:
        if (m_ruleSet)
            addStyleRule(uncheckedDowncast<StyleRule>(rule));
        return;

    case StyleRuleType::NestedDeclarations:
        if (!m_ruleSet)
            return;
        if (!m_mixinApplicationStack.isEmpty()) {
            addAppliedMixinRule(uncheckedDowncast<StyleRuleNestedDeclarations>(rule));
            return;
        }
        addStyleRule(uncheckedDowncast<StyleRuleNestedDeclarations>(rule));
        return;

    case StyleRuleType::Scope: {
        auto scopeRule = uncheckedDowncast<StyleRuleScope>(WTF::move(rule));
        if (!m_mixinApplicationStack.isEmpty()) {
            if (m_selectorListStack.size() >= CSSParser::maximumRuleListNestingLevel)
                return;
            // Each application of a mixin resolves the scopes against the rule applying it.
            scopeRule = scopeRule->shallowCopy();
        }
        auto previousScopeIdentifier = m_currentScopeIdentifier;
        if (m_ruleSet) {
            m_ruleSet->m_scopeRules.append({ scopeRule.copyRef(), previousScopeIdentifier });
            m_currentScopeIdentifier = m_ruleSet->m_scopeRules.size();
        }

        // https://drafts.csswg.org/css-nesting/#nesting-at-scope
        // For the purposes of the style rules in its body and its own <scope-end> selector,
        // the @scope rule is treated as an ancestor style rule, matching the elements matched by its <scope-start> selector.
        if (!scopeRule->originalScopeStart().isEmpty() && scopeRule->scopeStart().isEmpty()) {
            const CSSSelectorList* parentResolvedSelectorList = nullptr;
            if (m_selectorListStack.size())
                parentResolvedSelectorList = m_selectorListStack.last();
            scopeRule->setScopeStart(CSSSelectorParser::resolveNestingParent(scopeRule->originalScopeStart(), parentResolvedSelectorList));
        }
        if (!scopeRule->originalScopeEnd().isEmpty() && scopeRule->scopeEnd().isEmpty())
            scopeRule->setScopeEnd(CSSSelectorParser::resolveNestingParent(scopeRule->originalScopeEnd(), &scopeRule->scopeStart()));

        const auto& scopeStart = scopeRule->scopeStart();
        // If <scope-start> is empty, it doesn't create a nesting context (the nesting selector might eventually be replaced by :scope)
        if (!scopeStart.isEmpty())
            m_selectorListStack.append(&scopeStart);
        m_ancestorStack.append(CSSParserEnum::NestedContextType::Scope);
        addChildRules(scopeRule->childRules());
        m_ancestorStack.removeLast();
        if (!scopeStart.isEmpty())
            m_selectorListStack.removeLast();

        if (m_ruleSet)
            m_currentScopeIdentifier = previousScopeIdentifier;
        return;
    }

    case StyleRuleType::Page:
        if (m_ruleSet)
            m_ruleSet->addPageRule(uncheckedDowncast<StyleRulePage>(rule));
        return;

    case StyleRuleType::Media: {
        auto mediaRule = uncheckedDowncast<StyleRuleMedia>(WTF::move(rule));
        if (m_mediaQueryCollector.pushAndEvaluate(mediaRule->sharedMediaQueries()))
            addChildRules(mediaRule->childRules());
        m_mediaQueryCollector.pop(mediaRule->sharedMediaQueries());
        return;
    }

    case StyleRuleType::Container: {
        auto containerRule = uncheckedDowncast<StyleRuleContainer>(WTF::move(rule));
        auto previousContainerQueryIdentifier = m_currentContainerQueryIdentifier;
        if (m_ruleSet) {
            m_ruleSet->m_containerQueries.append({ containerRuleWithHiddenNames(containerRule), previousContainerQueryIdentifier });
            m_currentContainerQueryIdentifier = m_ruleSet->m_containerQueries.size();
        }
        addChildRules(containerRule->childRules());
        if (m_ruleSet)
            m_currentContainerQueryIdentifier = previousContainerQueryIdentifier;
        return;
    }

    case StyleRuleType::LayerBlock:
    case StyleRuleType::LayerStatement: {
        disallowDynamicMediaQueryEvaluationIfNeeded();

        auto layerRule = uncheckedDowncast<StyleRuleLayer>(WTF::move(rule));
        if (layerRule->isStatement()) {
            // Statement syntax just registers the layers.
            registerLayers(layerRule->nameList());
            return;
        }
        // Block syntax.
        pushCascadeLayer(layerRule->name());
        addChildRules(layerRule->childRules());
        popCascadeLayer(layerRule->name());
        return;
    }

    case StyleRuleType::StartingStyle: {
        SetForScope startingStyleScope { m_isStartingStyle, IsStartingStyle::Yes };
        auto startingStyleRule = uncheckedDowncast<StyleRuleStartingStyle>(WTF::move(rule));
        addChildRules(startingStyleRule->childRules());
        return;
    }

    case StyleRuleType::Property:
        // "A @property rule inside of a @private rule [...] only applies to that private property."
        if (m_isInPrivateRule && m_resolver) {
            auto descriptor = uncheckedDowncast<StyleRuleProperty>(rule).descriptor();
            descriptor.name = hiddenPrivatePropertyName(descriptor.name);
            ASSERT(!descriptor.name.isNull());
            rule = StyleRuleProperty::create(WTF::move(descriptor));
        }
        [[fallthrough]];
    case StyleRuleType::CounterStyle:
    case StyleRuleType::FontFace:
    case StyleRuleType::FontPaletteValues:
    case StyleRuleType::FontFeatureValues:
    case StyleRuleType::Keyframes:
    case StyleRuleType::ViewTransition:
    case StyleRuleType::PositionTry:
    case StyleRuleType::EnvironmentMap:
        disallowDynamicMediaQueryEvaluationIfNeeded();
        if (m_resolver && m_mediaQueryCollector.addResolverMutatingRule())
            m_collectedResolverMutatingRules.append({ rule, m_currentCascadeLayerIdentifier });
        return;

    case StyleRuleType::Supports: {
        auto supportsRule = uncheckedDowncast<StyleRuleSupports>(WTF::move(rule));
        if (supportsRule->conditionIsSupported())
            addChildRules(supportsRule->childRules());
        return;
    }

    case StyleRuleType::Function: {
        disallowDynamicMediaQueryEvaluationIfNeeded();

        auto functionRule = uncheckedDowncast<StyleRuleFunction>(WTF::move(rule));
        m_currentFunctionDeclarationsList.clear();
        addChildRules(functionRule->childRules());

        if (m_resolver) {
            m_functionDeclarationsMap.ensure(functionRule, [&] {
                return std::exchange(m_currentFunctionDeclarationsList, { });
            });
            m_collectedResolverMutatingRules.append({ functionRule, m_currentCascadeLayerIdentifier });
        }
        return;
    }
    case StyleRuleType::FunctionDeclarations: {
        disallowDynamicMediaQueryEvaluationIfNeeded();

        auto functionDeclarations = uncheckedDowncast<StyleRuleFunctionDeclarations>(WTF::move(rule));
        m_currentFunctionDeclarationsList.append({ WTF::move(functionDeclarations), m_currentContainerQueryIdentifier });
        return;
    }

    case StyleRuleType::Mixin:
        // Like resolver mutating rules, a @mixin in a dynamic media query requires a reset when the query changes.
        disallowDynamicMediaQueryEvaluationIfNeeded();
        return;

    case StyleRuleType::ApplyStatement:
    case StyleRuleType::ApplyBlock:
        if (m_ruleSet)
            applyMixin(uncheckedDowncast<StyleRuleApply>(rule));
        return;

    case StyleRuleType::ContentsStatement:
    case StyleRuleType::ContentsBlock:
        if (m_ruleSet)
            addMixinContents(uncheckedDowncast<StyleRuleContents>(rule));
        return;

    case StyleRuleType::Private:
        if (m_ruleSet)
            addPrivateRule(uncheckedDowncast<StyleRulePrivate>(rule));
        return;

    case StyleRuleType::Import:
    case StyleRuleType::Margin:
    case StyleRuleType::Namespace:
    case StyleRuleType::FontFeatureValuesBlock:
        return;

    case StyleRuleType::Charset:
    case StyleRuleType::Keyframe:
        ASSERT_NOT_REACHED();
        return;
    }
}

void RuleSetBuilder::addRulesFromSheetContents(const StyleSheetContents& sheet)
{
    for (Ref rule : sheet.layerRulesBeforeImportRules())
        registerLayers(rule->nameList());

    for (auto& rule : sheet.importRules()) {
        if (!rule->styleSheet())
            continue;

        if (m_mediaQueryCollector.pushAndEvaluate(rule->sharedMediaQueries())) {
            auto& cascadeLayerName = rule->cascadeLayerName();
            if (cascadeLayerName) {
                disallowDynamicMediaQueryEvaluationIfNeeded();
                pushCascadeLayer(*cascadeLayerName);
            }

            addRulesFromSheetContents(protect(*rule->styleSheet()));

            if (cascadeLayerName)
                popCascadeLayer(*cascadeLayerName);
        }
        m_mediaQueryCollector.pop(rule->sharedMediaQueries());
    }

    addChildRules(sheet.childRules());
}

CSSSelectorList RuleSetBuilder::resolvedSelectorListWithNesting(const StyleRuleWithNesting& rule) const
{
    const CSSSelectorList* parentResolvedSelectorList = nullptr;
    bool parentIsScopeRule = false;
    if (m_selectorListStack.size()) {
        parentResolvedSelectorList = m_selectorListStack.last();
        parentIsScopeRule = m_ancestorStack.last() == CSSParserEnum::NestedContextType::Scope;
    }

    return CSSSelectorParser::resolveNestingParent(rule.originalSelectorList(), parentResolvedSelectorList, parentIsScopeRule);
}

void RuleSetBuilder::addStyleRuleWithSelectorList(const CSSSelectorList& selectorList, const StyleRule& rule, const StyleProperties* propertiesWithHiddenNames)
{
    // Empty selector list are only valid in forgiving selector list inside some functional pseudo-class.
    // It should not happen here.
    ASSERT(!selectorList.isEmpty());
    unsigned selectorListIndex = 0;
    for (auto& selector : selectorList) {
        RuleData ruleData(rule, selectorList.indexOfSelector(selector), selectorListIndex++, m_ruleSet->ruleCount(), m_isStartingStyle);
        if (propertiesWithHiddenNames) {
            ruleData.setHasPropertiesWithHiddenNames();
            m_ruleSet->m_propertiesWithHiddenNamesForRulePosition.add(ruleData.position(), *propertiesWithHiddenNames);
        }
        m_mediaQueryCollector.addRuleIfNeeded(ruleData);
        m_ruleSet->addRule(WTF::move(ruleData), m_currentCascadeLayerIdentifier, m_currentContainerQueryIdentifier, m_currentScopeIdentifier, &m_featureCollectionContext);
    }
}

void RuleSetBuilder::addStyleRule(StyleRuleWithNesting& rule)
{
    ASSERT(!rule.originalSelectorList().isEmpty());
    if (rule.selectorList().isEmpty())
        rule.wrapperAdoptSelectorList(resolvedSelectorListWithNesting(rule));

    PrivateScopeForRules privateScope { *this, rule.nestedRules() };
    addStyleRuleWithHiddenNames(rule);
    addNestedRules(rule.selectorList(), rule.nestedRules());
}

void RuleSetBuilder::addNestedRules(const CSSSelectorList& parentSelectorList, const Vector<Ref<StyleRuleBase>>& nestedRules)
{
    m_selectorListStack.append(&parentSelectorList);
    m_ancestorStack.append(CSSParserEnum::NestedContextType::Style);
    for (auto& nestedRule : nestedRules)
        addChildRule(nestedRule);
    m_ancestorStack.removeLast();
    m_selectorListStack.removeLast();
}

void RuleSetBuilder::addStyleRule(const StyleRule& rule)
{
    addStyleRuleWithSelectorList(rule.selectorList(), rule);
}

void RuleSetBuilder::addStyleRule(StyleRuleNestedDeclarations& rule)
{
    if (rule.selectorList().isEmpty())
        rule.wrapperAdoptSelectorList(selectorListForNestedDeclarations());
    addStyleRuleWithHiddenNames(rule);
}

// The declarations of the rules where private properties are visible refer to them by their hidden names. The RuleSet has these
// declarations, and the rules keep their own.
void RuleSetBuilder::addStyleRuleWithHiddenNames(const StyleRule& rule)
{
    RefPtr propertiesWithHiddenNames = renamePrivateProperties(rule.properties());
    addStyleRuleWithSelectorList(rule.selectorList(), rule, propertiesWithHiddenNames.get());
}

// https://drafts.csswg.org/css-mixins/#private
// The custom properties of a @private rule are the private properties of the elements matching its parent style rule.
void RuleSetBuilder::addPrivateRule(StyleRulePrivate& rule)
{
    bool isInMixinApplication = !m_mixinApplicationStack.isEmpty();
    if (!rule.properties().isEmpty()) {
        if (isInMixinApplication) {
            // Each application of a mixin resolves the selectors against the rule applying it.
            addCopyForMixinApplication(rule, selectorListForNestedDeclarations());
        } else {
            // Like a nested declarations rule.
            if (rule.selectorList().isEmpty())
                rule.wrapperAdoptSelectorList(selectorListForNestedDeclarations());
            addStyleRuleWithHiddenNames(rule);
        }
    }

    SetForScope isInPrivateRule { m_isInPrivateRule, true };
    addChildRules(rule.nestedRules());
}

RuleSetBuilder::PrivateScopeForRules::PrivateScopeForRules(RuleSetBuilder& builder, const Vector<Ref<StyleRuleBase>>& rules, const StyleRuleMixin* appliedMixin)
    : m_builder(builder)
    , m_previousPrivateScope(builder.m_currentPrivateScope)
    , m_privateScopeCount(builder.m_privateScopes.size())
{
    builder.enterPrivateScope(rules, appliedMixin);
}

RuleSetBuilder::PrivateScopeForRules::~PrivateScopeForRules()
{
    m_builder.m_privateScopes.shrink(m_privateScopeCount);
    m_builder.m_currentPrivateScope = m_previousPrivateScope;
}

// Enters the private scope of the rules of a style rule or of the body of an applied mixin, if they have private property names.
// The rules see the private properties of the scopes containing them too.
void RuleSetBuilder::enterPrivateScope(const Vector<Ref<StyleRuleBase>>& rules, const StyleRuleMixin* appliedMixin)
{
    // Only the cascade uses the hidden names. The RuleSets without a resolver are for invalidation, or for the user agent sheets,
    // which have no private properties.
    // FIXME: The private properties of the WebVTT sheets, whose RuleSets don't have a resolver either, aren't hidden.
    if (!m_resolver)
        return;

    auto privateNames = privatePropertyNames(rules);
    // "A mixin's parameters define private properties in the mixin body."
    // https://drafts.csswg.org/css-mixins/#mixin-args
    if (appliedMixin) {
        for (auto& parameter : appliedMixin->parameters())
            privateNames.names.add(parameter.name);
    }
    if (privateNames.names.isEmpty())
        return;

    // Private properties with the same name in different scopes are different properties. The key identifies the scope by its
    // rules, so adding the same sheets again gives the same hidden names. Several sheets only share their rules when they are
    // the same sheet, adopted in several tree scopes, since the StyleSheetContents with nested rules aren't cached.
    StringBuilder key;
    auto appendToKey = [&](PrivateScopeIdentifier identifier) {
        if (!key.isEmpty())
            key.append('.');
        key.append(identifier);
    };
    // Each application of a mixin has its own private properties.
    for (auto& application : m_mixinApplicationStack)
        appendToKey(application.applyRule->privateScopeIdentifier());
    if (!appliedMixin)
        appendToKey(*privateNames.firstPrivateRuleIdentifier);
    auto privateScopeKey = key.toString();

    auto hiddenNames = m_currentPrivateScope ? m_privateScopes[*m_currentPrivateScope] : HiddenPrivatePropertyNames { };
    for (auto& name : privateNames.names)
        hiddenNames.set(name, makeHiddenPrivatePropertyName(privateScopeKey, name));
    m_privateScopes.append(WTF::move(hiddenNames));
    m_currentPrivateScope = m_privateScopes.size() - 1;
}

AtomString RuleSetBuilder::hiddenPrivatePropertyName(const AtomString& name) const
{
    if (!m_currentPrivateScope)
        return nullAtom();
    return m_privateScopes[*m_currentPrivateScope].get(name);
}

RefPtr<StyleProperties> RuleSetBuilder::renamePrivateProperties(const StyleProperties& properties) const
{
    if (!m_currentPrivateScope)
        return nullptr;
    return Style::renamePrivateProperties(properties, m_privateScopes[*m_currentPrivateScope]);
}

// The style() queries of a @container rule where private properties are visible refer to them by their hidden names.
Ref<const StyleRuleContainer> RuleSetBuilder::containerRuleWithHiddenNames(const StyleRuleContainer& rule) const
{
    if (m_currentPrivateScope) {
        // The RuleSet only uses the query of the rule.
        if (auto query = renamePrivatePropertyReferences(rule.containerQuery(), m_privateScopes[*m_currentPrivateScope]))
            return StyleRuleContainer::create(WTF::move(*query), { });
    }
    return rule;
}

CSSSelectorList RuleSetBuilder::selectorListForNestedDeclarations() const
{
    auto whereScopeSelector = [] {
        auto scopeSelector = makeUnique<MutableCSSSelector>();
        scopeSelector->setMatch(CSSSelector::Match::PseudoClass);
        scopeSelector->setPseudoClass(CSSSelector::PseudoClass::Scope);
        auto whereSelector = makeUnique<MutableCSSSelector>();
        whereSelector->setMatch(CSSSelector::Match::PseudoClass);
        whereSelector->setPseudoClass(CSSSelector::PseudoClass::Where);
        whereSelector->setSelectorList(makeUnique<CSSSelectorList>(MutableCSSSelectorList::from(WTF::move(scopeSelector))));
        return whereSelector;
    };

    ASSERT(m_ancestorStack.size());
    auto parentIsStyleRule = [&] {
        return m_ancestorStack.last() == CSSParserEnum::NestedContextType::Style;
    };
    auto parentIsScopeRule = [&] {
        return m_ancestorStack.last() == CSSParserEnum::NestedContextType::Scope;
    };

    if (parentIsStyleRule()) {
        ASSERT(m_selectorListStack.size());
        return *m_selectorListStack.last();
    }

    if (parentIsScopeRule())
        return CSSSelectorList { MutableCSSSelectorList::from(whereScopeSelector()) };

    ASSERT_NOT_REACHED();
    return CSSSelectorList { };
}

void RuleSetBuilder::registerMixins(std::span<const Ref<CSSStyleSheet>> styleSheets)
{
    if (!std::ranges::any_of(styleSheets, [](auto& sheet) { return sheet->contents().definesMixins(); }))
        return;

    // The cascade layer order, which decides between mixins with the same name, is only known once all the sheets have been seen.
    auto layerRuleSet = RuleSet::create();
    Vector<CollectedMixin> collectedMixins;
    {
        // The collector computes the cascade layer priorities when it is destroyed.
        RuleSetBuilder collector(layerRuleSet, m_mediaQueryCollector.evaluator, nullptr, ShrinkToFit::Disable);
        collector.m_isCollectingMixins = true;
        for (auto& sheet : styleSheets)
            collector.addRulesFromSheet(protect(sheet->contents()), sheet->sharedMediaQueries());
        collectedMixins = WTF::move(collector.m_collectedMixins);
    }

    // "If more than one @mixin exists for a given name, then the rule in the stronger cascade layer wins,
    // and rules defined later win within the same layer."
    // https://drafts.csswg.org/css-mixins/#mixin-prelude
    std::ranges::stable_sort(collectedMixins, { }, [&](auto& collectedMixin) {
        return layerRuleSet->cascadeLayerPriorityForIdentifier(collectedMixin.layerIdentifier);
    });
    for (auto& collectedMixin : collectedMixins)
        m_ruleSet->m_mixins.set(collectedMixin.mixin->name(), collectedMixin.mixin);
}

// Phase I of https://github.com/w3c/csswg-drafts/issues/13041#issuecomment-3616092126: finding the mixins, and the cascade
// layers that decide between mixins with the same name.
void RuleSetBuilder::collectMixins(const StyleRuleBase& rule)
{
    switch (rule.type()) {
    case StyleRuleType::Mixin:
        m_collectedMixins.append({ uncheckedDowncast<StyleRuleMixin>(rule), m_currentCascadeLayerIdentifier });
        return;

    case StyleRuleType::LayerBlock:
    case StyleRuleType::LayerStatement: {
        auto& layerRule = uncheckedDowncast<StyleRuleLayer>(rule);
        if (layerRule.isStatement()) {
            registerLayers(layerRule.nameList());
            return;
        }
        pushCascadeLayer(layerRule.name());
        addChildRules(layerRule.childRules());
        popCascadeLayer(layerRule.name());
        return;
    }

    case StyleRuleType::Media: {
        auto& mediaRule = uncheckedDowncast<StyleRuleMedia>(rule);
        if (m_mediaQueryCollector.pushAndEvaluate(mediaRule.sharedMediaQueries()))
            addChildRules(mediaRule.childRules());
        m_mediaQueryCollector.pop(mediaRule.sharedMediaQueries());
        return;
    }

    case StyleRuleType::Supports: {
        auto& supportsRule = uncheckedDowncast<StyleRuleSupports>(rule);
        if (supportsRule.conditionIsSupported())
            addChildRules(supportsRule.childRules());
        return;
    }

    // The cascade layers in these rules are registered in the same order as when the rules are added.
    case StyleRuleType::StyleWithNesting:
    case StyleRuleType::Private:
        addChildRules(uncheckedDowncast<StyleRuleWithNesting>(rule).nestedRules());
        return;

    // "Treat contextual conditionals as always true for global rules, i.e. the condition doesn't affect the rule."
    // https://github.com/w3c/csswg-drafts/issues/12627
    case StyleRuleType::Container:
    case StyleRuleType::Scope:
    case StyleRuleType::StartingStyle:
        addChildRules(uncheckedDowncast<StyleRuleGroup>(rule).childRules());
        return;

    default:
        return;
    }
}

// https://drafts.csswg.org/css-mixins/#apply-rule
void RuleSetBuilder::applyMixin(const StyleRuleApply& applyRule)
{
    // Limits for recursion and for the exponential number of applications of mixins applying other mixins several times.
    static constexpr unsigned maximumMixinApplicationDepth = 128;
    static constexpr unsigned maximumMixinApplicationCount = 100000;

    // "If no such mixin exists, the @apply does nothing."
    // FIXME: The @apply rules in the body of a mixin of an outer tree scope look up the mixins of this tree first, and then the
    // ones of the trees containing it, not the ones of the tree of the mixin.
    RefPtr mixin = m_ruleSet->mixinForName(applyRule.name());
    if (!mixin && m_scopeForOuterScopeMixins)
        mixin = outerScopeMixin(applyRule.name());
    if (!mixin)
        return;

    // "If more arguments are passed than the length of the mixin's argument list, the @apply application does nothing."
    if (applyRule.arguments().size() > mixin->parameters().size())
        return;

    // A mixin that applies itself, directly or not, ignores that @apply.
    // https://github.com/w3c/csswg-drafts/issues/12595
    bool isCycle = m_mixinApplicationStack.containsIf([&](auto& application) {
        return application.mixin.ptr() == mixin.get();
    });
    if (isCycle || m_mixinApplicationStack.size() >= maximumMixinApplicationDepth || m_mixinApplicationCount >= maximumMixinApplicationCount)
        return;
    ++m_mixinApplicationCount;

    // "The @apply rule applies the mixin [...], causing it to substitute into the rule in place of the @apply rule itself."
    auto privateScopeOfApplyRule = m_currentPrivateScope;
    m_mixinApplicationStack.append({ *mixin, applyRule, privateScopeOfApplyRule });
    {
        SetForScope currentMixinSubstitution { m_currentMixinSubstitutionIdentifier, addMixinSubstitution(applyRule) };
        // The mixin body has its own private properties, and sees the ones of the rule applying it.
        PrivateScopeForRules privateScope { *this, mixin->childRules(), mixin.get() };
        addMixinParameters(*mixin, applyRule, privateScopeOfApplyRule);
        addChildRules(mixin->childRules());
    }
    m_mixinApplicationStack.removeLast();
}

// Records the @apply or @contents rule that the rules added next replace, for Web Inspector.
RuleSet::MixinSubstitutionIdentifier RuleSetBuilder::addMixinSubstitution(const StyleRuleBase& replacedRule)
{
    m_ruleSet->m_mixinSubstitutions.append({ replacedRule, m_currentMixinSubstitutionIdentifier });
    return m_ruleSet->m_mixinSubstitutions.size();
}

// "For every mixin parameter, a custom property is added to the top level of the mixin result, with a hygienic name and a
// value of the corresponding @apply() argument."
// https://drafts.csswg.org/css-mixins/#evaluating-mixins
void RuleSetBuilder::addMixinParameters(const StyleRuleMixin& mixin, const StyleRuleApply& applyRule, std::optional<size_t> privateScopeOfApplyRule)
{
    auto& parameters = mixin.parameters();
    if (parameters.isEmpty() || !m_resolver)
        return;

    auto selectorList = selectorListForNestedDeclarations();
    if (!canAddForMixinApplication(selectorList.size()))
        return;

    // The arguments are in the private scope of the rule applying the mixin. So are the default values, which also see the
    // parameters, but not the private properties of the mixin body.
    auto* argumentHiddenNames = privateScopeOfApplyRule ? &m_privateScopes[*privateScopeOfApplyRule] : nullptr;
    std::optional<HiddenPrivatePropertyNames> defaultValueHiddenNames;

    auto renameArgument = [&](const CSSVariableData& value) -> Ref<const CSSVariableData> {
        if (argumentHiddenNames) {
            if (RefPtr renamedValue = renamePrivatePropertyReferences(value, *argumentHiddenNames))
                return renamedValue.releaseNonNull();
        }
        return value;
    };
    auto renameDefaultValue = [&](const CSSVariableData& value) -> Ref<const CSSVariableData> {
        if (!defaultValueHiddenNames) {
            defaultValueHiddenNames = argumentHiddenNames ? *argumentHiddenNames : HiddenPrivatePropertyNames { };
            for (auto& parameter : parameters)
                defaultValueHiddenNames->set(parameter.name, hiddenPrivatePropertyName(parameter.name));
        }
        if (RefPtr renamedValue = renamePrivatePropertyReferences(value, *defaultValueHiddenNames))
            return renamedValue.releaseNonNull();
        return value;
    };
    auto cssWideKeyword = [](const CSSVariableData& value) -> std::optional<CSSWideKeyword> {
        auto range = value.tokenRange();
        range.consumeWhitespace();
        auto keyword = CSSPropertyParserHelpers::consumeCSSWideKeyword(range);
        if (!range.atEnd())
            return std::nullopt;
        return keyword;
    };
    // An inherit argument or default value is the value of the property with that name where the mixin is applied.
    auto renameValue = [&](const AtomString& name, const CSSVariableData& value, const auto& rename) -> Ref<const CSSVariableData> {
        if (cssWideKeyword(value) != CSSWideKeyword::Inherit)
            return rename(value);
        auto inheritedName = argumentHiddenNames ? argumentHiddenNames->get(name) : nullAtom();
        if (inheritedName.isNull())
            inheritedName = name;
        Vector<CSSParserToken> tokens { CSSParserToken(FunctionToken, "var"_s, CSSParserToken::BlockStart), CSSParserToken(IdentToken, inheritedName), CSSParserToken(RightParenthesisToken, CSSParserToken::BlockEnd) };
        return CSSVariableData::create(CSSParserTokenRange { tokens }, value.context());
    };
    auto parseDeclaration = [](const AtomString& name, const CSSVariableData* value) -> Ref<CSSCustomPropertyValue> {
        if (value) {
            if (RefPtr declaration = CSSSubstitutionParser::parseDeclarationValue(name, value->tokenRange(), value->context()))
                return declaration.releaseNonNull();
        }
        return CSSCustomPropertyValue::createWithCSSWideKeyword(name, CSSWideKeyword::Initial);
    };

    Vector<CSSProperty> declarations;
    Vector<CSSProperty> declarationsWithHiddenNames;
    for (size_t index = 0; index < parameters.size(); ++index) {
        auto& parameter = parameters[index];
        auto hiddenName = hiddenPrivatePropertyName(parameter.name);
        ASSERT(!hiddenName.isNull());

        RefPtr<const CSSVariableData> writtenArgument;
        if (index < applyRule.arguments().size())
            writtenArgument = applyRule.arguments()[index].ptr();

        // The rule keeps the parameters as written, with their own names, like the other rules keep their declarations.
        declarations.append(CSSProperty(CSSPropertyID::Custom, parseDeclaration(parameter.name, writtenArgument ? writtenArgument.get() : parameter.defaultValue.get())));

        RefPtr<const CSSVariableData> argument;
        if (writtenArgument)
            argument = renameValue(parameter.name, *writtenArgument, renameArgument);
        RefPtr<const CSSVariableData> defaultValue;
        if (RefPtr value = parameter.defaultValue)
            defaultValue = renameValue(parameter.name, *value, renameDefaultValue);

        // "If no such argument exists, the missing arguments take their default values instead."
        // An argument without substitution functions either matches the type of the parameter or not, so first-valid() only
        // chooses between the others and the default value when they are computed.
        if (argument && defaultValue && !cssWideKeyword(*argument) && !CSSSubstitutionParser::containsSubstitutionFunctions(argument->tokenRange(), argument->context())) {
            auto range = argument->tokenRange();
            range.consumeWhitespace();
            bool isValid = !range.atEnd() && (parameter.type.isUniversal() || CSSPropertyParser::isValidCustomPropertyValueForSyntax(parameter.type, range, argument->context()));
            if (isValid)
                defaultValue = nullptr;
            else
                argument = nullptr;
        }

        auto declarationWithHiddenName = [&] -> Ref<CSSCustomPropertyValue> {
            if (argument && defaultValue) {
                Vector<CSSParserToken> tokens { CSSParserToken(FunctionToken, "-internal-first-valid"_s, CSSParserToken::BlockStart), CSSParserToken(LeftBraceToken, CSSParserToken::BlockStart) };
                tokens.appendVector(argument->tokens());
                tokens.appendList({ CSSParserToken(RightBraceToken, CSSParserToken::BlockEnd), CSSParserToken(CommaToken), CSSParserToken(LeftBraceToken, CSSParserToken::BlockStart) });
                tokens.appendVector(defaultValue->tokens());
                tokens.appendList({ CSSParserToken(RightBraceToken, CSSParserToken::BlockEnd), CSSParserToken(RightParenthesisToken, CSSParserToken::BlockEnd) });
                // FIXME: The URLs of the default value resolve against the stylesheet applying the mixin.
                return CSSCustomPropertyValue::createUnresolved(hiddenName, CSSSubstitutionValue::create(CSSParserTokenRange { tokens }, { }, argument->context()));
            }
            return parseDeclaration(hiddenName, argument ? argument.get() : defaultValue.get());
        }();
        declarationsWithHiddenNames.append(CSSProperty(CSSPropertyID::Custom, WTF::move(declarationWithHiddenName)));

        // "Also, a custom property registration with that name, a syntax of the parameter type, an inherit flag of "true",
        // and no initial value, is added to the tree of that element."
        // The registration doesn't depend on media queries: only the rules in the same conditions as the parameters refer to
        // their hidden names, so it has no effect where they don't apply.
        // FIXME: The resolvers of shadow trees ignore @property rules, so the parameters are untyped there.
        if (!parameter.type.isUniversal()) {
            StringBuilder syntax;
            serializeCustomPropertySyntax(syntax, parameter.type);
            m_collectedResolverMutatingRules.append({ StyleRuleProperty::create({ hiddenName, syntax.toString(), true, nullptr }), m_currentCascadeLayerIdentifier });
        }
    }

    // Only the RuleSet has the declarations with the hidden names. The rule isn't from a sheet, so getMatchedCSSRules()
    // doesn't expose it.
    Ref rule = StyleRule::create(ImmutableStyleProperties::create(declarations.span(), HTMLStandardMode), false, WTF::move(selectorList));
    Ref propertiesWithHiddenNames = ImmutableStyleProperties::create(declarationsWithHiddenNames.span(), HTMLStandardMode);
    addStyleRuleWithSelectorList(rule->selectorList(), rule, propertiesWithHiddenNames.ptr());
}

// "The name of a @mixin rule is a tree-scoped name." The RuleSet records the mixins of the outer tree scopes that it applies.
// https://drafts.csswg.org/css-mixins/#mixin-prelude
RefPtr<const StyleRuleMixin> RuleSetBuilder::outerScopeMixin(const AtomString& name)
{
    auto& outerScopeMixins = m_ruleSet->m_outerScopeMixins;
    auto index = outerScopeMixins.findIf([&](auto& entry) {
        return entry.first == name;
    });
    if (index != notFound)
        return outerScopeMixins[index].second;

    RefPtr mixin = m_scopeForOuterScopeMixins->lookUpMixinInOuterScopes(name);
    outerScopeMixins.append({ name, mixin });
    return mixin;
}

// https://drafts.csswg.org/css-mixins/#contents-rule
void RuleSetBuilder::addMixinContents(const StyleRuleContents& contentsRule)
{
    // @contents is only valid in a mixin body, which is only added when the mixin is applied.
    ASSERT(!m_mixinApplicationStack.isEmpty());

    // "If the @apply rule invoking the mixin passed a contents block, the @contents is replaced with the contents block [...]
    // Otherwise, the @contents rule is replaced with its fallback block."
    auto& application = m_mixinApplicationStack.last();
    Ref applyRule = application.applyRule;
    if (!applyRule->hasContentsBlock()) {
        addChildRules(contentsRule.childRules());
        return;
    }
    // Unlike the fallback block, the contents block is in the private scope of the rule applying the mixin.
    // https://github.com/w3c/csswg-drafts/issues/12631
    SetForScope privateScope { m_currentPrivateScope, application.privateScopeOfApplyRule };
    if (applyRule->childRules().isEmpty())
        return;
    SetForScope currentMixinSubstitution { m_currentMixinSubstitutionIdentifier, addMixinSubstitution(contentsRule) };
    addChildRules(applyRule->childRules());
}

// Each application of a mixin resolves the selectors of the mixin body against the rule applying the mixin, so it adds rules
// with their own selectors, which share the declarations of the mixin body.
void RuleSetBuilder::addAppliedMixinRule(const StyleRule& rule)
{
    if (rule.isNestedDeclarationsRule()) {
        addCopyForMixinApplication(rule, selectorListForNestedDeclarations());
        return;
    }

    // Mixins applying other mixins can nest rules deeper than the parser allows.
    if (m_selectorListStack.size() >= CSSParser::maximumRuleListNestingLevel)
        return;

    auto& styleRule = uncheckedDowncast<StyleRuleWithNesting>(rule);
    PrivateScopeForRules privateScope { *this, styleRule.nestedRules() };
    if (RefPtr appliedRule = addCopyForMixinApplication(styleRule, resolvedSelectorListWithNesting(styleRule)))
        addNestedRules(appliedRule->selectorList(), styleRule.nestedRules());
}

// Web Inspector shows the copy as the rule it copies.
RefPtr<const StyleRule> RuleSetBuilder::addCopyForMixinApplication(const StyleRule& rule, CSSSelectorList&& selectorList)
{
    ASSERT(m_currentMixinSubstitutionIdentifier);
    if (!canAddCopyForMixinApplication(selectorList))
        return nullptr;
    Ref copy = rule.copyWithSelectorList(WTF::move(selectorList));
    auto firstRulePosition = m_ruleSet->ruleCount();
    addStyleRuleWithHiddenNames(copy);
    if (m_ruleSet->ruleCount() > firstRulePosition)
        m_ruleSet->m_appliedMixinRules.append({ firstRulePosition, m_currentMixinSubstitutionIdentifier, copy, rule });
    return copy;
}

// What mixin applications add is limited, since a few mixins applying each other several times can add an exponential number of
// rules. Each rule of a mixin body or a contents block costs one, and so does each rule data of its copy after the first.
bool RuleSetBuilder::canAddForMixinApplication(unsigned cost)
{
    static constexpr unsigned maximumCost = 100000;
    if (cost > maximumCost - m_mixinApplicationCost)
        return false;
    m_mixinApplicationCost += cost;
    return true;
}

bool RuleSetBuilder::canAddCopyForMixinApplication(const CSSSelectorList& selectorList)
{
    return canAddForMixinApplication(selectorList.size() - 1);
}

void RuleSetBuilder::disallowDynamicMediaQueryEvaluationIfNeeded()
{
    bool isScanningForDynamicEvaluation = !m_ruleSet;
    if (isScanningForDynamicEvaluation && !m_mediaQueryCollector.dynamicContextStack.isEmpty())
        requiresStaticMediaQueryEvaluation = true;
}

void RuleSetBuilder::registerLayers(const Vector<CascadeLayerName>& names)
{
    for (auto& name : names) {
        pushCascadeLayer(name);
        popCascadeLayer(name);
    }
}

void RuleSetBuilder::pushCascadeLayer(const CascadeLayerName& name)
{
    if (!m_ruleSet)
        return;

    if (m_cascadeLayerIdentifierMap.isEmpty() && !m_ruleSet->m_cascadeLayers.isEmpty()) {
        // For incremental build, reconstruct the name->identifier map.
        RuleSet::CascadeLayerIdentifier identifier = 0;
        for (auto& layer : m_ruleSet->m_cascadeLayers)
            m_cascadeLayerIdentifierMap.add(layer.resolvedName, ++identifier);
    }

    auto nameResolvingAnonymous = [&] {
        if (name.isEmpty()) {
            // Make unique name for an anonymous layer.
            return CascadeLayerName { makeAtomString("anon_"_s, cryptographicallyRandomNumber<uint64_t>()) };
        }
        return name;
    };

    // For hierarchical names we register the containing layers individually first.
    for (auto& nameSegment : nameResolvingAnonymous()) {
        m_resolvedCascadeLayerName.append(nameSegment);
        m_currentCascadeLayerIdentifier = m_cascadeLayerIdentifierMap.ensure(m_resolvedCascadeLayerName, [&] {
            // Previously unseen layer.
            m_ruleSet->m_cascadeLayers.append({ m_resolvedCascadeLayerName, m_currentCascadeLayerIdentifier });
            return m_ruleSet->m_cascadeLayers.size();
        }).iterator->value;
    }
}

void RuleSetBuilder::popCascadeLayer(const CascadeLayerName& name)
{
    if (!m_ruleSet)
        return;

    for (auto size = name.isEmpty() ? 1 : name.size(); size--;) {
        m_resolvedCascadeLayerName.removeLast();
        m_currentCascadeLayerIdentifier = m_ruleSet->cascadeLayerForIdentifier(m_currentCascadeLayerIdentifier).parentIdentifier;
    }
}

void RuleSetBuilder::updateCascadeLayerPriorities()
{
    if (m_cascadeLayerIdentifierMap.isEmpty())
        return;

    auto compare = [&](auto a, auto b) {
        while (true) {
            // Identifiers are in parse order.
            auto aParent = m_ruleSet->cascadeLayerForIdentifier(a).parentIdentifier;
            auto bParent = m_ruleSet->cascadeLayerForIdentifier(b).parentIdentifier;

            // For sibling layers, the later layer in parse order has a higher priority.
            if (aParent == bParent)
                return a < b;

            // For nested layers, the parent layer has a higher priority.
            if (aParent == b)
                return true;
            if (a == bParent)
                return false;

            // Traverse to parent. Parent layer identifiers are always lower.
            if (aParent > bParent)
                a = aParent;
            else
                b = bParent;
        }
    };

    auto layerCount = m_ruleSet->m_cascadeLayers.size();

    Vector<RuleSet::CascadeLayerIdentifier> layersInPriorityOrder(layerCount, [](size_t i) {
        return i + 1;
    });

    std::ranges::sort(layersInPriorityOrder, compare);

    // Priorities matter only relative to each other, so assign them enforcing these constraints:
    // - Layers must get a priority greater than RuleSet::cascadeLayerPriorityForPresentationalHints.
    // - Layers must get a priority smaller than RuleSet::cascadeLayerPriorityForUnlayered.
    // - A layer must get at least the same priority as the previous one.
    // - A layer should get more priority than the previous one, but this may be impossible if there are too many layers.
    //   In that case, the last layers will get the maximum priority for layers, RuleSet::cascadeLayerPriorityForUnlayered - 1.
    for (unsigned i = 0; i < layerCount; ++i) {
        auto priority = std::min<unsigned>(i + RuleSet::cascadeLayerPriorityForPresentationalHints + 1, RuleSet::cascadeLayerPriorityForUnlayered - 1);
        m_ruleSet->cascadeLayerForIdentifier(layersInPriorityOrder[i]).priority = priority;
    }
}

void RuleSetBuilder::addMutatingRulesToResolver()
{
    if (!m_resolver)
        return;

    auto compareLayers = [&](const auto& a, const auto& b) {
        auto aPriority = m_ruleSet->cascadeLayerPriorityForIdentifier(a.layerIdentifier);
        auto bPriority = m_ruleSet->cascadeLayerPriorityForIdentifier(b.layerIdentifier);
        return aPriority < bPriority;
    };

    // The order may change so we need to reprocess resolver mutating rules from earlier stylesheets.
    auto rulesToAdd = std::exchange(m_ruleSet->m_resolverMutatingRulesInLayers, { });
    rulesToAdd.appendVector(WTF::move(m_collectedResolverMutatingRules));

    if (!m_cascadeLayerIdentifierMap.isEmpty())
        std::ranges::stable_sort(rulesToAdd, compareLayers);

    Ref resolver = *m_resolver;
    Ref document = resolver->document();
    for (auto& collectedRule : rulesToAdd) {
        if (collectedRule.layerIdentifier)
            m_ruleSet->m_resolverMutatingRulesInLayers.append(collectedRule);

        switchOnType(collectedRule.rule.get(),
            [&](StyleRuleFontFace& styleRuleFontFace) {
                protect(document->fontSelector())->addFontFaceRule(styleRuleFontFace, false);
                resolver->invalidateMatchedDeclarationsCache();
            },
            [&](StyleRuleFontPaletteValues& styleRuleFontPaletteValues) {
                protect(document->fontSelector())->addFontPaletteValuesRule(styleRuleFontPaletteValues);
                resolver->invalidateMatchedDeclarationsCache();
            },
            [&](StyleRuleFontFeatureValues& styleRuleFontFeatureValues) {
                protect(document->fontSelector())->addFontFeatureValuesRule(styleRuleFontFeatureValues);
                resolver->invalidateMatchedDeclarationsCache();
            },
            [&](StyleRuleKeyframes& styleRuleKeyframes) {
                resolver->addKeyframeStyle(styleRuleKeyframes);
            },
            [&](StyleRuleCounterStyle& styleRuleCounterStyle) {
                if (resolver->scopeType() == Resolver::ScopeType::ShadowTree)
                    return;
                auto& registry = document->styleScope().counterStyleRegistry();
                registry.addCounterStyle(styleRuleCounterStyle.descriptors());
            },
            [&](StyleRuleProperty& styleRuleProperty) {
                // "A @property is invalid if it occurs in a stylesheet inside of a shadow tree, and must be ignored."
                // https://drafts.css-houdini.org/css-properties-values-api/#at-property-rule
                // FIXME: The spec now allows @property in shadow trees, which would register the private properties there too.
                // https://github.com/w3c/css-houdini-drafts/pull/1085
                if (resolver->scopeType() == Resolver::ScopeType::ShadowTree)
                    return;
                auto& registry = document->styleScope().customPropertyRegistry();
                registry.registerFromStylesheet(styleRuleProperty.descriptor());
            },
            [&](StyleRuleViewTransition& styleRuleViewTransition) {
                m_ruleSet->setViewTransitionRule(styleRuleViewTransition);
            },
            [&](StyleRulePositionTry& positionTryRule) {
                // "If multiple @position-try rules are declared with the same name, the last one in document order wins."
                // https://drafts.csswg.org/css-anchor-position-1/#fallback-rule
                m_ruleSet->m_positionTryRules.set(positionTryRule.name(), positionTryRule);
            },
#if ENABLE(SPATIAL_PORTAL)
            [&](StyleRuleEnvironmentMap& environmentMapRule) {
                if (environmentMapRule.isUsable())
                    m_ruleSet->m_environmentMapRules.set(environmentMapRule.name(), environmentMapRule);
            },
#endif
            [&](StyleRuleFunction& functionRule) {
                auto declarationsList = m_functionDeclarationsMap.get(functionRule);

                // Keep each block's wrapping @container chain rather than merging it away. @container in a
                // function body depends on the calling element, so it is evaluated when the function is called.
                auto declarationBlocks = WTF::map<1>(declarationsList, [&](auto& block) {
                    return CustomFunction::DeclarationsBlock {
                        block.declarations->properties(),
                        m_ruleSet->containerQueryChainFor(block.containerQueryIdentifier)
                    };
                });

                CheckedRef registry = resolver->ensureCustomFunctionRegistry();
                registry->registerFunction(functionRule, WTF::move(declarationBlocks));
                // The cache keys on matched properties, not on the function registry. Mirrors @property.
                resolver->invalidateMatchedDeclarationsCache();
            },
            [](StyleRuleBase&) { }
        );
    }
}

void RuleSetBuilder::updateDynamicMediaQueries()
{
    if (m_mediaQueryCollector.allDynamicDependencies.contains(MQ::MediaQueryDynamicDependency::Viewport))
        m_ruleSet->m_hasViewportDependentMediaQueries = true;

    if (!m_mediaQueryCollector.dynamicMediaQueryRules.isEmpty()) {
        auto firstNewIndex = m_ruleSet->m_dynamicMediaQueryRules.size();
        m_ruleSet->m_dynamicMediaQueryRules.appendVector(WTF::move(m_mediaQueryCollector.dynamicMediaQueryRules));

        // Set the initial values.
        m_ruleSet->evaluateDynamicMediaQueryRules(m_mediaQueryCollector.evaluator, firstNewIndex);
    }
}

RuleSetBuilder::MediaQueryCollector::~MediaQueryCollector() = default;

bool RuleSetBuilder::MediaQueryCollector::pushAndEvaluate(const Box<const MQ::MediaQueryList>& mediaQueries)
{
    if (!mediaQueries)
        return true;

    auto dynamicDependencies = evaluator.collectDynamicDependencies(*mediaQueries);

    allDynamicDependencies.add(dynamicDependencies);

    if (!dynamicDependencies.isEmpty()) {
        dynamicContextStack.append({ mediaQueries });
        if (collectDynamic)
            return true;
    }

    return evaluator.evaluate(*mediaQueries);
}

void RuleSetBuilder::MediaQueryCollector::pop(const Box<const MQ::MediaQueryList>& mediaQueries)
{
    if (dynamicContextStack.isEmpty() || dynamicContextStack.last().queries.get() != mediaQueries.get())
        return;

    auto contextQueries = [&] {
        return WTF::map(dynamicContextStack, [](auto& context) {
            return context.queries;
        });
    };

    auto& context = dynamicContextStack.last();
    if (!context.affectedRulePositions.isEmpty() || !collectDynamic) {
        RuleSet::DynamicMediaQueryRules rules;
        rules.mediaQueries = contextQueries();

        if (collectDynamic) {
            rules.affectedRulePositions.appendVector(context.affectedRulePositions);
            rules.affectedRules = copyToVector(context.affectedRules);
        } else
            rules.requiresFullReset = true;

        dynamicMediaQueryRules.append(WTF::move(rules));
    }

    // The other rules in the queries are still enabled and disabled without a reset.
    if (context.hasResolverMutatingRules)
        dynamicMediaQueryRules.append({ .mediaQueries = contextQueries(), .requiresFullReset = true });

    dynamicContextStack.removeLast();
}

// The dynamic evaluation scanner doesn't see the resolver mutating rules in style rules, like @property in @private, or the ones that
// mixins add. They are only collected if their dynamic media queries match, and a change of the queries resets the resolver.
bool RuleSetBuilder::MediaQueryCollector::addResolverMutatingRule()
{
    if (!collectDynamic || dynamicContextStack.isEmpty())
        return true;

    dynamicContextStack.last().hasResolverMutatingRules = true;
    return std::ranges::all_of(dynamicContextStack, [&](auto& context) {
        return evaluator.evaluate(*context.queries);
    });
}

void RuleSetBuilder::MediaQueryCollector::addRuleIfNeeded(const RuleData& ruleData)
{
    if (dynamicContextStack.isEmpty())
        return;

    auto& context = dynamicContextStack.last();
    context.affectedRulePositions.append(ruleData.position());
    context.affectedRules.add(ruleData.styleRule());
}

}

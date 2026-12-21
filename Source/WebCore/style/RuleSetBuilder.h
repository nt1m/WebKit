/*
 * Copyright (C) 1999 Lars Knoll (knoll@kde.org)
 * Copyright (C) 2003-2021 Apple Inc. All rights reserved.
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
 *
 */

#pragma once

#include "CSSParserEnum.h"
#include "MediaQuery.h"
#include "RuleSet.h"
#include <wtf/WeakPtr.h>

namespace WebCore {

class CSSStyleSheet;
class StyleRuleApply;
class StyleRuleContainer;
class StyleRuleContents;
class StyleRuleFunction;
class StyleRuleFunctionDeclarations;
class StyleRuleMixin;
class StyleRulePrivate;

namespace Style {

class Scope;

class RuleSetBuilder {
public:
    enum class ShrinkToFit : bool { Enable, Disable };
    RuleSetBuilder(RuleSet&, const MQ::MediaQueryEvaluator&, Resolver* = nullptr, ShrinkToFit = ShrinkToFit::Enable);
    ~RuleSetBuilder();

    void addRulesFromSheet(const StyleSheetContents&, const Box<const MQ::MediaQueryList>& sheetQuery = { });
    void addStyleRule(const StyleRule&);

    // An @apply can come before the @mixin it uses, so the mixins of all sheets are registered first.
    void registerMixins(std::span<const Ref<CSSStyleSheet>>);
    // The shadow tree scope whose rules apply the mixins of the outer tree scopes that the tree doesn't define.
    void setScopeForOuterScopeMixins(Scope* scope) { m_scopeForOuterScopeMixins = scope; }

private:
    RuleSetBuilder(const MQ::MediaQueryEvaluator&);

    void addStyleRule(StyleRuleWithNesting&);
    void addStyleRule(StyleRuleNestedDeclarations&);
    void addRulesFromSheetContents(const StyleSheetContents&);
    void addChildRules(const Vector<Ref<StyleRuleBase>>&);
    void addChildRule(Ref<StyleRuleBase>);
    NODELETE void disallowDynamicMediaQueryEvaluationIfNeeded();
    void addStyleRuleWithSelectorList(const CSSSelectorList&, const StyleRule&, const StyleProperties* propertiesWithHiddenNames = nullptr);

    void registerLayers(const Vector<CascadeLayerName>&);
    void pushCascadeLayer(const CascadeLayerName&);
    void popCascadeLayer(const CascadeLayerName&);
    void updateCascadeLayerPriorities();

    void addMutatingRulesToResolver();
    void updateDynamicMediaQueries();
    CSSSelectorList resolvedSelectorListWithNesting(const StyleRuleWithNesting&) const;
    CSSSelectorList selectorListForNestedDeclarations() const;
    void addNestedRules(const CSSSelectorList& parentSelectorList, const Vector<Ref<StyleRuleBase>>&);

    void addStyleRuleWithHiddenNames(const StyleRule&);
    void addPrivateRule(StyleRulePrivate&);
    class PrivateScopeForRules {
    public:
        PrivateScopeForRules(RuleSetBuilder&, const Vector<Ref<StyleRuleBase>>&, const StyleRuleMixin* appliedMixin = nullptr);
        ~PrivateScopeForRules();

    private:
        RuleSetBuilder& m_builder;
        std::optional<size_t> m_previousPrivateScope;
        size_t m_privateScopeCount;
    };
    void enterPrivateScope(const Vector<Ref<StyleRuleBase>>&, const StyleRuleMixin* appliedMixin);
    AtomString hiddenPrivatePropertyName(const AtomString&) const;
    RefPtr<StyleProperties> renamePrivateProperties(const StyleProperties&) const;
    Ref<const StyleRuleContainer> containerRuleWithHiddenNames(const StyleRuleContainer&) const;

    void collectMixins(const StyleRuleBase&);
    void applyMixin(const StyleRuleApply&);
    RefPtr<const StyleRuleMixin> outerScopeMixin(const AtomString&);
    void addMixinParameters(const StyleRuleMixin&, const StyleRuleApply&, std::optional<size_t> privateScopeOfApplyRule);
    void addMixinContents(const StyleRuleContents&);
    void addAppliedMixinRule(const StyleRule&);
    bool canAddForMixinApplication(unsigned cost = 1);
    bool canAddCopyForMixinApplication(const CSSSelectorList&);
    RefPtr<const StyleRule> addCopyForMixinApplication(const StyleRule&, CSSSelectorList&&);
    RuleSet::MixinSubstitutionIdentifier addMixinSubstitution(const StyleRuleBase& replacedRule);

    struct MediaQueryCollector {
        ~MediaQueryCollector();

        const MQ::MediaQueryEvaluator& evaluator;
        bool collectDynamic { false };

        struct DynamicContext {
            Box<const MQ::MediaQueryList> queries;
            Vector<size_t> affectedRulePositions { };
            HashSet<Ref<const StyleRule>> affectedRules { };
            bool hasResolverMutatingRules { false };
        };
        Vector<DynamicContext> dynamicContextStack { };

        Vector<RuleSet::DynamicMediaQueryRules> dynamicMediaQueryRules { };
        OptionSet<MQ::MediaQueryDynamicDependency> allDynamicDependencies { };

        bool pushAndEvaluate(const Box<const MQ::MediaQueryList>&);
        void pop(const Box<const MQ::MediaQueryList>&);
        void addRuleIfNeeded(const RuleData&);
        // Returns whether the dynamic media queries of the rule match.
        bool addResolverMutatingRule();
    };

    const RefPtr<RuleSet> m_ruleSet;
    MediaQueryCollector m_mediaQueryCollector;
    const SingleThreadWeakPtr<Resolver> m_resolver;
    const ShrinkToFit m_shrinkToFit { ShrinkToFit::Enable };

    CascadeLayerName m_resolvedCascadeLayerName;
    HashMap<CascadeLayerName, RuleSet::CascadeLayerIdentifier> m_cascadeLayerIdentifierMap;
    RuleSet::CascadeLayerIdentifier m_currentCascadeLayerIdentifier { 0 };
    Vector<const CSSSelectorList*> m_selectorListStack;
    Vector<CSSParserEnum::NestedContextType> m_ancestorStack;

    RuleSet::ContainerQueryIdentifier m_currentContainerQueryIdentifier { 0 };
    RuleSet::ScopeRuleIdentifier m_currentScopeIdentifier { 0 };

    IsStartingStyle m_isStartingStyle { IsStartingStyle::No };

    struct FunctionDeclarationsBlock {
        Ref<const StyleRuleFunctionDeclarations> declarations;
        RuleSet::ContainerQueryIdentifier containerQueryIdentifier { 0 };
    };
    using FunctionDeclarationsList = Vector<FunctionDeclarationsBlock>;
    FunctionDeclarationsList m_currentFunctionDeclarationsList;
    HashMap<Ref<StyleRuleFunction>, FunctionDeclarationsList> m_functionDeclarationsMap;

    Vector<RuleSet::ResolverMutatingRule> m_collectedResolverMutatingRules;
    bool requiresStaticMediaQueryEvaluation { false };

    // The mixins being applied, innermost last.
    struct MixinApplication {
        Ref<const StyleRuleMixin> mixin;
        Ref<const StyleRuleApply> applyRule;
        std::optional<size_t> privateScopeOfApplyRule;
    };
    Vector<MixinApplication> m_mixinApplicationStack;
    RuleSet::MixinSubstitutionIdentifier m_currentMixinSubstitutionIdentifier { 0 };
    CheckedPtr<Scope> m_scopeForOuterScopeMixins;
    unsigned m_mixinApplicationCount { 0 };
    unsigned m_mixinApplicationCost { 0 };

    // https://drafts.csswg.org/css-mixins/#private
    // The private property names visible in the rules of each private scope, including the ones of the scopes containing it,
    // mapped to their hidden names. The innermost scope is the last one.
    Vector<HashMap<AtomString, AtomString>> m_privateScopes;
    std::optional<size_t> m_currentPrivateScope;
    bool m_isInPrivateRule { false };

    // Set when this builder only collects the mixins and the cascade layers for registerMixins().
    bool m_isCollectingMixins { false };
    struct CollectedMixin {
        Ref<const StyleRuleMixin> mixin;
        RuleSet::CascadeLayerIdentifier layerIdentifier { 0 };
    };
    Vector<CollectedMixin> m_collectedMixins;

    RuleFeatureSet::CollectionContext m_featureCollectionContext;
};

}
}

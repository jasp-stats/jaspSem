//
// Copyright (C) 2013-2018 University of Amsterdam
//
// This program is free software: you can redistribute it and/or modify
// it under the terms of the GNU Affero General Public License as
// published by the Free Software Foundation, either version 3 of the
// License, or (at your option) any later version.
//
// This program is distributed in the hope that it will be useful,
// but WITHOUT ANY WARRANTY; without even the implied warranty of
// MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
// GNU Affero General Public License for more details.
//
// You should have received a copy of the GNU Affero General Public
// License along with this program.  If not, see
// <http://www.gnu.org/licenses/>.
//
import QtQuick
import QtQuick.Layouts
import JASP
import JASP.Controls

Form
{
	// Anchor-aware defaults for generated moderation rows.
	property var defaultAnchorIndicators:
	{
		// factorsItems can notify before its child lists exist. countVariables also
		// notifies on their termsChanged, so initial assignments recompute anchors.
		if (factors.countVariables === 0)
			return [];
		return getDefaultAnchors(factors.factorsItems);
	}

	// JASP 0.98.1 keeps the values a generated row had when its list was bound and pushes them back onto the row
	// whenever the list's source is reset (a factor renamed, an indicator removed or added); a re-added indicator's new
	// row starts from them as well (observed in JASP Desktop). The form therefore remembers each row's selection and
	// its preset default at that moment, and restores the selection after such a push (checked in JASP
	// Desktop 0.98.1). Memory of this form only, not saved: a saved file keeps the values themselves.
	property var	rowMemory:		({})
	// The number of factors as an int: a rename does not change it, so the parameter lists are not rebuilt on a rename.
	property int	factorCount:	factors.factorsTitles.length
	// Residual variances exist only for continuous (scale) indicators: without one, the "Residual variances" tabs are left
	// out (an empty tab made JASP's TabView lose the content of the other tabs until they were clicked twice). The types
	// are read from the per-factor lists, as for the link below.
	property bool	hasScaleIndicators:	factors.countVariables > 0 && factors.factorsItems.some(function(item) {
		return item && item.columnsTypes && item.columnsTypes.indexOf("scale") !== -1;
	})
	property bool	hasOrdinalIndicators:	factors.countVariables > 0 && factors.factorsItems.some(function(item) {
		return item && item.columnsTypes && item.columnsTypes.indexOf("ordinal") !== -1;
	})
	readonly property string interceptsLabel: !hasOrdinalIndicators ? qsTr("Intercepts")
		: hasScaleIndicators ? qsTr("Intercepts/Thresholds") : qsTr("Thresholds")
	// The gaps between thresholds get their own "Threshold spacing" tabs only with Linear or Log-linear spacing and an ordinal
	// indicator. The tabs then move the gaps; the Intercepts/Thresholds tabs move each indicator's average threshold.
	readonly property bool showSpacingTab: hasOrdinalIndicators && thresholdSpacingDropDown.currentValue !== "constant"

	function rememberRow(key, value, preset, exclusions = [])
	{
		rowMemory[key] = {value: value, preset: preset, exclusions: exclusions};
	}

	// The stored exclusions of a row are a JSON array of moderator names.
	function parseExcluded(text)
	{
		try { var x = JSON.parse(text); return Array.isArray(x) && x.every(y => typeof y === "string") ? x : []; } catch (e) { return []; }
	}

	function forgetModel(model)
	{
		for (var key in rowMemory)
			if (key.indexOf(model + "|") === 0)
				delete rowMemory[key];
	}

	// An interaction row is remembered by its unordered pair, so that "Male:Age" finds the choice made for "Age:Male".
	// The pair is found among the assigned moderators (whole names, in their order, as
	// combinePairs builds the term and R resolves it) and kept as a sorted JSON array, so names containing ":" cannot
	// collide. A term that does not resolve to exactly one pair gets no key ("") and no memory.
	function interactionMemoryKey(term, moderatorNames)
	{
		var found = [];
		for (var i = 0; i < moderatorNames.length; i++)
			for (var j = i + 1; j < moderatorNames.length; j++)
				if (moderatorNames[i] + ":" + moderatorNames[j] === term)
				{
					var key = JSON.stringify([moderatorNames[i], moderatorNames[j]].sort());
					if (found.indexOf(key) === -1)
						found.push(key);
				}
		return found.length === 1 ? "interaction|" + found[0] : "";
	}

	// JASP keeps an interaction row, and pushes its cached value, by the label; after a reorder
	// of moderators whose names contain ":", the same label can mean another pair. interactionLabels holds the key each label
	// last resolved to ("" = no pair or more than one).
	property var	interactionLabels:	({})

	// The value an interaction row should have: when it is built, after JASP pushes a value onto it, and when its label comes
	// to mean another pair. The pair's remembered choice if there is one; otherwise the row's value if its label has not meant
	// anything else before (a new or loaded row), else unticked (the value belonged to something else). A label without
	// exactly one pair keeps its value and is not remembered.
	function interactionRowValue(term, key, checked)
	{
		var previous = interactionLabels[term];
		interactionLabels[term] = key;
		if (key === "")
			return checked;
		if (rowMemory[key] === undefined)
			rememberRow(key, previous === undefined || previous === key ? checked : false, false);
		return rowMemory[key].value;
	}

	function getDefaultAnchors(factorItems)
	{
		var indicators = [];
		for (var i = 0; i < factorItems.length; i++)
			indicators.push(factorItems[i] ? factorItems[i].columnsNames : []);

		var anchors = [];
		for (var f = 0; f < indicators.length; f++)
		{
			var anchor = "";
			for (var j = 0; j < indicators[f].length; j++)
			{
				var item = indicators[f][j];
				var pure = true;
				for (var other = 0; other < indicators.length; other++)
					if (other !== f && indicators[other].indexOf(item) !== -1)
						pure = false;
				if (pure)
				{
					anchor = item;
					break;
				}
			}
			if (anchor === "")
				for (var candidate = 0; candidate < indicators[f].length; candidate++)
					if (anchors.indexOf(indicators[f][candidate]) === -1)
					{
						anchor = indicators[f][candidate];
						break;
					}
			// No third fallback when earlier factors have used all candidates; R's distinct-anchor check decides.
			anchors.push(anchor);
		}
		return anchors;
	}

	function defaultModeration(model, parameter, item)
	{
		if (model === "invarianceTestCustom")
			return false;
		if (parameter === "loadings")
			return model === "invarianceTestConfigural" && defaultAnchorIndicators.indexOf(item) === -1;
		if (parameter === "intercepts")
			return (model === "invarianceTestConfigural" || model === "invarianceTestMetric") &&
				defaultAnchorIndicators.indexOf(item) === -1;
		if (parameter === "residualVariances")
			return model !== "invarianceTestStrict";
		// Gaps are not needed to identify the model: Configural and Metric let every ordinal indicator's gaps vary,
		// anchors included (an anchor keeps its loading and average threshold invariant).
		if (parameter === "thresholdSpacing")
			return model === "invarianceTestConfigural" || model === "invarianceTestMetric";
		return true;
	}

	// `spacing`: add the Threshold spacing tab (moderation settings only, not the plots).
	function getValuesModOptions(type, factorCount, hasScale, bindingRevision, spacing = false) {
		if (type === "indicators") {
			const indicatorValues = [{value: "loadings", label: qsTr("Loadings")}, {value: "intercepts", label: interceptsLabel}];
			if (hasScale)
				indicatorValues.push({value: "residualVariances", label: qsTr("Residual variances")});
			if (spacing)
				indicatorValues.push({value: "thresholdSpacing", label: qsTr("Threshold spacing")});
			return sourceRows(indicatorValues, bindingRevision);
		}
		const values = [{value: "variances", label: qsTr("Variances")}, {value: "means", label: qsTr("Means")}];
		if (factorCount === 2)
			values.push({value: "covariances", label: qsTr("Correlations")});
		return sourceRows(values, bindingRevision);
	}

	// The correlation row is keyed by the factor names ("Factor1:Factor2"), which a
	// rename never changes (as the variance and mean rows are); it shows the titles. JASP does not rebuild a title key
	// after a rename, so a title key went stale.
	function factorPairRow(factorTitles, useTitles = false)
	{
		if (factorTitles.length !== 2)
			return [];

		var names	= [];
		var titles	= [];
		for (var i = 0; i < factorTitles.length; i++)
		{
			names.push(factorTitles[i].value);
			titles.push(factorTitles[i].label);
		}
		const label = titles.join(":");
		return [{value: useTitles ? label : names.join(":"), label: label}];
	}

	// JASP reads only value and label, but a change to the revision refreshes the list from its source.
	function sourceRows(rows, revision)
	{
		return rows.map(function(row) { return {value: row.value, label: row.label, revision: revision}; });
	}

	function combinePairs(values) {
		var pairs = [];
		for (var i = 0; i < values.length; i++) {
				for (var j = i + 1; j < values.length; j++) {
								pairs.push(values[i] + ":" + values[j]);
				}
		}
		return pairs;
	}

	FactorsForm
	{
		id:					factors
		name:				"factors"
		initNumberFactors:	1
		// Scale indicators are continuous, ordinal indicators categorical.
		allowedColumns:		["scale", "ordinal"]
		keepAvailableVariables: true
		info: qsTr("Define latent factors and assign observed indicator variables to each factor. Scale variables are continuous indicators; ordinal variables are categorical (binary or ordinal) indicators.")
	}

	CheckBox
	{
		id: syncAnalysisBox
		name: "syncAnalysisBox"
		label: qsTr("<b>Start/Sync Analysis</b>")
		Layout.columnSpan: parent.columns
		checked: false
		info: qsTr("Fit the models. While unchecked, they are not fitted (the fit per group still runs).")
		Component.onCompleted:
		{
			background.color = "#ffcb98"
		}
	}

	Section
	{
		title: qsTr("Moderation")
		expanded: true
		id: mod
		info: qsTr("Assign moderators, choose interaction terms, and select the models to fit.")

		VariablesForm
		{
			preferredHeight: jaspTheme.smallDefaultVariablesFormHeight * 0.4
			AvailableVariablesList
			{
				name: "availableModerators"
				source: [{ isDataSetVariables: true, discard: factors.name }]
			}
			AssignedVariablesList
			{
				id: moderators
				allowedColumns:		["scale", "nominal"]
				title: qsTr("Moderators")
				name: "moderators"
				info: qsTr("Variables that can moderate the measurement model. Scale moderators with more than two distinct values are standardized on the analysed cases (effects per standard deviation); with two values they are coded 0 for the lower value (the reference group) and 1 for the higher value. Nominal moderators are dummy coded against their first level. Cases with a missing moderator value are excluded.")
				rowComponentTitle: qsTr("Square   Cubic")
				rowComponent: RowLayout
				{
					CheckBox
					{
						name: "moderatorSquaredEffect"
						id: squared
						visible: moderators.getVariableType(rowValue) === columnTypeScale
						info: qsTr("Add a squared term for this moderator (used only with more than two distinct values).")
					}
					CheckBox
					{
						name: "moderatorCubicEffect"
						id: cubic
						visible: moderators.getVariableType(rowValue) === columnTypeScale
						info: qsTr("Add a cubed term for this moderator (used only with more than two distinct values).")
					}
				}
			}
		}

		RowLayout
		{
			Layout.columnSpan: mod.columns
			Layout.alignment: Qt.AlignLeft
			spacing: 0

			Group
			{
				Layout.alignment: Qt.AlignTop
				// Use the assigned list's offset inside the VariablesForm for the second column.
				Layout.preferredWidth: moderators.x
				title: qsTr("Assumption Check")
				info: qsTr("Check the model in groups formed from the moderators before testing moderation.")
				CheckBox
				{
					name: "checkModelFitPerGroup";
					checked: false ;
					label: qsTr("Check model fit per group");
					id: fitPerGroup;
					enabled: moderators.columnsNames != ""
					info: qsTr("Fit the measurement model separately in each group. Within each group, the indicators are first regressed on the continuous moderators (linear trends), so that changes of the item and factor means within a group, which the MNLFA models itself, do not show as misfit. The fit per group is descriptive: in large groups, p < .05 is expected already for small misfit. A second table lists the three largest residual correlations of each group. The model absorbs part of a local dependence between two indicators into their loadings, so a listed pair need not be its source. If you specify a residual correlation, each group's model includes it and the table omits that pair.")
				}
				IntegerField
				{
					name: "splitContinuousVariablesIntoGroups";
					label: qsTr("Split continuous variables into groups:");
					defaultValue: 2;
					enabled: fitPerGroup.checked;
					min: 2
					info: qsTr("Number of groups into which continuous moderator variables are split for the assumption check, at quantiles (groups of equal size; 2 is a median split). A continuous moderator with at most this many distinct values forms one group per value.")
				}
			}

			ColumnLayout
			{
				Layout.alignment: Qt.AlignTop
				spacing: mod.spacing

				ComponentsList
				{
					visible: moderators.columnsNames.length > 1
					Layout.alignment: Qt.AlignLeft
					preferredWidth: moderators.width
					title: qsTr("Interaction Terms")
					name: "moderatorInteractionTerms"
					id: interactions
					depends: moderators
					addItemManually: false
					values: combinePairs(moderators.columnsNames)
					headerLabels: [qsTr("Include")]
					info: qsTr("Choose which moderator pairs can interact across the selected models.")
					rowComponent: RowLayout
					{
						Text { text: rowValue; Layout.preferredWidth: 150 * jaspTheme.uiScale }
						CheckBox
						{
							name:	"moderatorInteractionTermsInclude"
							id:		includeInteraction
							// A reorder of the moderators renames the term ("Age:Male" -> "Male:Age") and
							// JASP builds a new row; the choice is remembered by the unordered pair and survives JASP's pushes. A kept row
							// whose label comes to mean another pair takes that pair's choice once JASP has updated it.
							property string	memoryKey:	interactionMemoryKey(rowValue, moderators.columnsNames)
							property bool	settled:	false
							function reconcile()
							{
								var wanted = interactionRowValue(rowValue, memoryKey, checked);
								if (checked !== wanted)
									checked = wanted;
							}
							function settle()
							{
								settled = true;
								reconcile();
							}
							Component.onCompleted:	Qt.callLater(settle)
							onMemoryKeyChanged:		if (settled) Qt.callLater(reconcile)
							onClicked:				if (memoryKey !== "") rememberRow(memoryKey, checked, false)
							onCheckedChanged:		if (settled && memoryKey !== "") { if (control.activeFocus) rememberRow(memoryKey, checked, false); else Qt.callLater(reconcile) }
						}
					}
				}

				Group
				{
					Layout.alignment: Qt.AlignLeft
					columns: 1
					title: qsTr("Invariance Tests")
					info: qsTr("Choose which models to fit. Use Moderation Options to customize the selected models. The nested presets keep each anchor's loading and its intercept or average threshold constant across moderator values. With Linear or Log-linear spacing, Configural and Metric allow the gaps between an anchor's thresholds to vary.")
					CheckBox { name: "invarianceTestConfigural" ; checked: true ; label: qsTr("Configural"); id: invarianceTestConfigural; info: qsTr("Allows moderation of non-anchor loadings and intercepts or thresholds, continuous indicators' residual variances, and factor means and variances. The factor correlation can be moderated with two factors.") }
					CheckBox { name: "invarianceTestMetric" ; checked: false ; label: qsTr("Metric"); id: invarianceTestMetric; info: qsTr("Preset: as Configural, but no loading depends on the moderators.") }
					CheckBox { name: "invarianceTestScalar" ; checked: false ; label: qsTr("Scalar"); id: invarianceTestScalar; info: qsTr("Preset: as Metric, but no intercept or threshold depends on the moderators.") }
					CheckBox { name: "invarianceTestStrict" ; checked: false ; label: qsTr("Strict"); id: invarianceTestStrict; info: qsTr("Preset: as Scalar, but no residual variance depends on the moderators. With only ordinal indicators, Scalar and Strict are the same model.") }
					CheckBox { name: "invarianceTestCustom" ; checked: false;  label: qsTr("Custom"); id: invarianceTestCustom; info: qsTr("The Custom preset starts with no moderation. In Moderation Options, open the Custom tab under Include Individual Moderations. Choose Indicators or Factors, then tick the moderator names for each parameter you want to moderate.") }
				}
			}
		}
	}

	Section
	{
		id: invOpts
		title: qsTr("Moderation Options")
		columns: 1
		info: qsTr("Customize which parameters depend on the moderators for each model selected under Moderation.")

		property var firstLayerValues: [invarianceTestConfigural, invarianceTestMetric, invarianceTestScalar, invarianceTestStrict, invarianceTestCustom].filter(x => x.checked).map(x => ({value: x.name, label: x.label}))
		// A model switched off forgets its remembered boxes, so switching it on again builds its list as before.
		onFirstLayerValuesChanged:
		{
			var enabled = firstLayerValues.map(x => x.value);
			for (const model of ["invarianceTestConfigural", "invarianceTestMetric", "invarianceTestScalar", "invarianceTestStrict", "invarianceTestCustom"])
				if (enabled.indexOf(model) === -1)
					forgetModel(model);
		}

		TabView
		{
			preferredWidth: 100
			Layout.fillWidth: true
			values: invOpts.firstLayerValues
			title: qsTr("Include Individual Moderations")
			name: "includeIndividualModerationsList"
			optionKey: "keyValue"
			optionKeyLabel: "keyLabel"
			id: modFirstLayer
			// Bind the factor titles and spacing mode before reconciling the saved tabs. The mode determines
			// whether the Threshold spacing tabs exist.
			depends: [factors, thresholdSpacingDropDown]
			addItemManually: false
			info: qsTr("For each model, tick the moderator names next to the parameters you want to moderate. The choices apply to loadings, intercepts or thresholds, residual variances of continuous (scale) indicators, factor means and variances, and the factor correlation when there are exactly two factors. With Linear or Log-linear spacing, use the Threshold spacing tab to choose which moderators change the gaps between each ordinal indicator's thresholds. To remove moderation from a parameter, clear all its boxes. Squares and cubes follow their moderator. An interaction applies to a parameter only when both of its moderators are selected. Each factor's default anchor is its first indicator that loads on that factor only. Its loading and intercept or thresholds are unticked by default.")
			rowComponent: TabView
			{
				id: modSecondLayer
				property string moderationInvValue: rowValue
				property string moderationInvLabel: rowLabel
				name: "moderationTypeList"
				addItemManually: false
				values: [{value: "indicators", label: qsTr("Indicators")}, {value: "factors", label: qsTr("Factors")}]
				optionKey: "keyValue"
				optionKeyLabel: "keyLabel"
				rowComponent: TabView
				{
					id: modThirdLayer
					property string moderationTypeValue: rowValue
					property string moderationTypeLabel: rowLabel
					name: "moderationParameterList"
					addItemManually: false
					optionKey: "keyValue"
					optionKeyLabel: "keyLabel"
					property int bindingRevision: 0
					// Refresh saved tab labels and keep the options for matching keys.
					onInitializedChanged: if (initialized) bindingRevision++;
					tabButtonWidth: (moderationTypeValue === "indicators" && (hasScaleIndicators || showSpacingTab) ? 165 : 100) * jaspTheme.uiScale
					values: getValuesModOptions(moderationTypeValue, factorCount, hasScaleIndicators, bindingRevision, showSpacingTab)
					rowComponent: ComponentsList
					{
						id: modFourthLayer
						property string moderationParamValue: rowValue
						property string moderationParamLabel: rowLabel
						name: "moderationItemList"
						implicitWidth: modThirdLayer.width - 2
						addItemManually: false
						info: moderationParamValue === "covariances" ? qsTr("Selected moderators affect the factor correlation on the Fisher z scale. With no moderators selected, the correlation is constant, but the covariance can still vary with the factor variances.") : ""
						// Indicator rows come from the factors form (a live source; categorical indicators have no residual-variance
						// rows). Factor rows come from the factor titles through `values`, which is re-evaluated when a factor is
						// added or removed; a `source: {values: ...}` object was read only when the tab was created, so a factor added
						// later had no variance and mean rows and the models were refused. The rows are rebuilt once after loading
						// (sourceRows), so that files saved with such missing rows get them back.
						source: modThirdLayer.moderationTypeValue == "indicators" ?
							[{name: factors.name, use: rowValue == "residualVariances" ? "type=scale" :
															rowValue == "thresholdSpacing" ? "type=ordinal" : ""}] : []
						values: modThirdLayer.moderationTypeValue == "indicators" ? [] :
							// `initialized` only once the factor titles exist: jaspSyntax 1.4.8 (JASP's CI) binds the options
							// repeatedly before the titles arrive, and each re-evaluation then set an empty row list, which
							// JASP took as a changed source and so dropped the rows the options had given.
							sourceRows(rowValue === "covariances" ? factorPairRow(factors.factorsTitles) : factors.factorsTitles,
									   factors.factorsTitles.length > 0 && modFourthLayer.initialized)
						rowComponent: RowLayout
						{
							id: moderationRow

							property var moderatorNames: moderators.columnsNames
							property string memoryKey: modSecondLayer.moderationInvValue + "|" + modFourthLayer.moderationParamValue + "|" + rowValue
							property bool presetDefaultChecked: defaultModeration(modSecondLayer.moderationInvValue,
								modFourthLayer.moderationParamValue, rowValue)
							readonly property bool controlsInitialized: boundControlsReady()
							property bool settled: false

							function boundControlsReady()
							{
								return !!includeIndividualModeration && includeIndividualModeration.initialized &&
									!!excludedModerators && excludedModerators.initialized;
							}

							function applySelection(include, exclusions, keepAbsentSelection = false)
							{
								if (!boundControlsReady())
									return;

								const activeExclusions = moderatorNames.filter(name => exclusions.indexOf(name) !== -1);
								const hasSelection = include && (moderatorNames.length === 0 ||
									activeExclusions.length < moderatorNames.length);

								// Temporarily removing a selected moderator can leave the row off. Preserve its
								// remembered selection in that case so re-adding the moderator restores it.
								const rememberInclude = keepAbsentSelection ? include : hasSelection;
								rememberRow(memoryKey, rememberInclude, presetDefaultChecked, rememberInclude ? exclusions : []);
								const value = JSON.stringify(hasSelection ? activeExclusions : []);
								// Install exclusions before turning a row on, and clear them after turning it off.
								if (!hasSelection && includeIndividualModeration.checked)
									includeIndividualModeration.checked = false;
								if (excludedModerators.value !== value)
									excludedModerators.value = value;
								if (hasSelection && !includeIndividualModeration.checked)
									includeIndividualModeration.checked = true;
							}

							function restore()
							{
								// JASP can uninitialize and delete the bound controls before the layout.
								if (!boundControlsReady())
									return;

								const remembered = rowMemory[memoryKey];
								if (remembered === undefined)
									applySelection(includeIndividualModeration.checked, excludedModerators.names, true);
								else if (remembered.preset !== presetDefaultChecked)
									applySelection(presetDefaultChecked, []);
								else
									applySelection(remembered.value, remembered.exclusions, true);
								settled = true;
							}

							function selectModerator(moderator, checked)
							{
								const remembered = rowMemory[memoryKey];
								const exclusions = remembered.value ? remembered.exclusions : moderatorNames;
								applySelection(true, checked ? exclusions.filter(name => name !== moderator) : exclusions.concat([moderator]));
							}

							// Read both bound options after the row is built. Later option pushes restore the
							// remembered choice. Only user activation or a changed preset edits that choice.
							onControlsInitializedChanged: if (controlsInitialized) Qt.callLater(restore)
							onPresetDefaultCheckedChanged: if (settled) Qt.callLater(restore)
							onModeratorNamesChanged: if (settled) Qt.callLater(restore)

							Text { text: rowLabel ; Layout.preferredWidth: 200*jaspTheme.uiScale }
							CheckBox
							{
								id: includeIndividualModeration
								name: "includeIndividualModeration"
								visible: false
								checked: moderationRow.presetDefaultChecked
								onCheckedChanged: if (moderationRow.settled) Qt.callLater(moderationRow.restore)
							}
							// Named boxes edit the same saved include flag and JSON exclusion list.
							TextField
							{
								id: excludedModerators
								name: "excludedModerators"
								visible: false
								defaultValue: "[]"
								property var names: parseExcluded(value)
								onValueChanged: if (moderationRow.settled) Qt.callLater(moderationRow.restore)
							}
							Repeater
							{
								model: moderationRow.moderatorNames
								CheckBox
								{
									isBound: false
									label: modelData
									enabled: moderationRow.settled && moderationRow.controlsInitialized
									checked: !!includeIndividualModeration && includeIndividualModeration.checked &&
										!!excludedModerators && excludedModerators.names.indexOf(modelData) === -1
									// JASP forwards Return and Enter so programmatic checked changes stay display-only.
									forwardKeys: true
									onClicked: moderationRow.selectModerator(modelData, checked)
									Keys.onReturnPressed: moderationRow.selectModerator(modelData, !checked)
									Keys.onEnterPressed: moderationRow.selectModerator(modelData, !checked)
								}
							}
						}
					}
				}
			}
		}
	}

	Section
	{
		title: qsTr("Model Options")

		DropDown
		{
			name: "categoricalIndicatorLink"
			label: qsTr("Categorical indicator link")
			values: [
				{value: "logit", label: qsTr("Logit"), info: qsTr("Models the log-odds of responding in a category or above.")},
				{value: "probit", label: qsTr("Probit"), info: qsTr("Uses a normal latent-response scale. Category probabilities come from the normal curve and the category thresholds.")}
			]
			startValue: "logit"
			// Read the types from the per-factor lists. The FactorsForm's own columnsTypes is not set while
			// a saved analysis is initialized (FactorsFormBase::termsChangedHandler returns early), which left
			// the control disabled after reopening a file with ordinal indicators.
			enabled: hasOrdinalIndicators
			info: qsTr("Choose how the model turns the factors, moderators, and thresholds into response probabilities for binary or ordinal indicators. Logit is the default.")
		}

		DropDown
		{
			id: thresholdSpacingDropDown
			name: "thresholdSpacing"
			label: qsTr("Threshold spacing")
			values: [
				{value: "constant",  label: qsTr("Constant"), info: qsTr("When a moderator shifts an item's thresholds, they all move by the same amount and the gaps stay fixed.")},
				{value: "linear",    label: qsTr("Linear"), info: qsTr("Moderators add to each gap. Fitting can fail if a gap reaches zero.")},
				{value: "loglinear", label: qsTr("Log-linear"), info: qsTr("Moderators multiply each gap by a positive factor, keeping the thresholds ordered.")}
			]
			startValue: "constant"
			enabled: hasOrdinalIndicators
			info: qsTr("Thresholds are the cutoffs between response categories. With Constant spacing (the default), a moderator selected for an ordinal indicator under Thresholds or Intercepts/Thresholds (Moderation Options, Indicators) shifts all its thresholds together. With Linear or Log-linear spacing, moderators selected on the Threshold spacing tab change the gaps between thresholds. Those selected under Thresholds or Intercepts/Thresholds shift the average threshold. Configural and Metric let the gaps of every ordinal indicator vary, anchors included, because an anchor only needs an invariant loading and average threshold. Binary items have only one threshold, so the Threshold spacing tab has no effect on them.")
		}

		// One residual correlation, part of every model's definition: two indicators (continuous, ordinal, or one of each)
		// and a sign. The indicators are kept as two canonical names; the same-factor and pure-indicator rules are checked
		// in R (MoFIA).
		Group
		{
			title: qsTr("Residual Correlation")
				info: qsTr("Add a residual correlation to all fitted models when two indicators may share an influence beyond their factor, for example when they use similar wording. JASP reports the correlation after accounting for the factors and moderators, on the latent-response scale for ordinal indicators. The results show the estimate without a standard error, confidence interval, or test. Adding a pair can slow fitting, especially with ordinal indicators.")

			DropDown
			{
				id:				residualCorrelationIndicator1
				name:			"residualCorrelationIndicator1"
				enabled:		factors.countVariables > 0
				label:			qsTr("Indicator 1")
				source:			[{ name: factors.name }]
				addEmptyValue:	true
					info:			qsTr("Select a continuous or ordinal indicator that loads on just one factor. Leave both selectors empty to omit the residual correlation.")
			}

			DropDown
			{
				id:				residualCorrelationIndicator2
				name:			"residualCorrelationIndicator2"
				enabled:		factors.countVariables > 0
				label:			qsTr("Indicator 2")
				source:			[{ name: factors.name }]
				addEmptyValue:	true
					info:			qsTr("Select a different continuous or ordinal indicator that loads only on the same factor as the first. At least one case must have observed responses for the pair and two other indicators that load only on that factor.")
			}

			RadioButtonGroup
			{
				name:					"residualCorrelationSign"
				title:					qsTr("Direction constraint")
				// only with a pair: otherwise the sign has no effect, and changing it would only refit the models
				enabled:				factors.countVariables > 0 && residualCorrelationIndicator1.currentValue !== "" && residualCorrelationIndicator2.currentValue !== "" && residualCorrelationIndicator1.currentValue !== residualCorrelationIndicator2.currentValue
				radioButtonsOnSameRow:	true
					info:					qsTr("Choose the allowed direction using the expected dependence and the coding of the indicators. The estimate can be zero in either direction. With the logit link and an ordinal indicator, a small nonzero estimate can reflect the shape of the latent responses even when the data show little dependence in the chosen direction. Reversing the coding of one indicator reverses the direction to select.")

					RadioButton { value: "positive"; label: qsTr("Nonnegative (≥ 0)"); checked: true; info: qsTr("Allow correlations of zero or greater.") }
					RadioButton { value: "negative"; label: qsTr("Nonpositive (≤ 0)"); info: qsTr("Allow correlations of zero or less.") }
			}
		}
	}

	Section
	{
		title: qsTr("Estimation Options")

		// Three choices from the same fit; never the word "robust" in a label.
		DropDown
		{
			name: "errorCalculationMethod"
			label: qsTr("Standard errors")
			startValue: "robustHuberWhite"
			values: [
				{value: "robustHuberWhite", label: qsTr("Huber-White sandwich"), info: qsTr("Uses the full observed information for robust standard errors and scaled likelihood-ratio tests.")},
				{value: "robustHuberWhiteReducedInformation", label: qsTr("Huber-White sandwich (reduced)"), info: qsTr("For comparison with software that omits curvature terms from the information matrix. Standard errors and test scaling rely on correct model specification.")},
				{value: "standard", label: qsTr("Standard"), info: qsTr("Uses model-based standard errors and unscaled likelihood-ratio tests.")}
			]
			info: qsTr("All three choices use the same fitted estimates. This setting changes the standard errors, confidence intervals, plot bands, and likelihood-ratio tests comparing nested models. Huber-White sandwich is the default.")
		}

		RadioButtonGroup
		{
			name:  "indicatorPreprocessing"
			title: qsTr("Indicator preprocessing")
			info:  qsTr("Choose the units for continuous indicators before fitting. Centering shifts zero to the sample mean. Z-standardizing also expresses values in sample standard deviation units. JASP uses the observed values in the analysed sample and keeps ordinal response categories as entered.")

			RadioButton { value: "none";        label: qsTr("None");           checked: true;	info: qsTr("Use the continuous indicators as they are.")							}
			RadioButton { value: "center";      label: qsTr("Center");							info: qsTr("Subtract the mean from each continuous indicator.")						}
			RadioButton { value: "standardize"; label: qsTr("Z-standardize");					info: qsTr("Subtract the mean and divide by the standard deviation of each continuous indicator.")	}
		}
	}

	Section
	{
		title: qsTr("Output Options")
		info: qsTr("Select additional output tables and parameter estimates to display.")
		columns: 2

		Group
		{
			Layout.row: 0
			Layout.column: 0
			title: qsTr("Parameter Estimates")
			info: qsTr("Select which measurement model parameter estimates to display in the output.")
			// The confidence level is 1 - alpha, so alpha must lie strictly between 0 and 1.
			DoubleField
			{
				name: "parameterEstimatesAlphaLevel"
				label: qsTr("Significance level")
				negativeValues: false
				min: 0
				max: 1
				inclusive: JASP.None
				decimals: 4
				defaultValue: 0.05
				info: qsTr("Significance level alpha of the tests; confidence intervals and plot bands have level 1 - alpha.")
			}
			CheckBox { name: "parameterEstimatesLoadings"; label: qsTr("Loadings"); info: qsTr("Display the loadings: baseline and moderation effects.") }
			CheckBox { name: "parameterEstimatesIntercepts"; label: interceptsLabel; info: qsTr("Display the intercepts of continuous indicators and the thresholds of ordinal indicators, with their moderation effects.") }
			CheckBox { name: "parameterEstimatesResidualVariances"; label: qsTr("Residual variances"); info: qsTr("Display the residual variances of continuous indicators; moderation effects are shown as variance ratios.") }
			CheckBox { name: "parameterEstimatesFactorVariance"; label: qsTr("Factor variances"); info: qsTr("Display the moderation effects on the factor variances as variance ratios; the baseline variance is fixed at 1.") }
			CheckBox
			{
				name:	"parameterEstimatesFactorMeans"
				label:	qsTr("Factor means")
				info:	qsTr("Display the moderation effects on the factor means; the baseline mean is fixed at 0.")

				CheckBox
				{
					name:	"parameterEstimatesAnchorSensitivity"
					label:	qsTr("Anchor sensitivity")
					info:	qsTr("For metric and partial metric models: display the factor-mean effects that the fitted model implies if another indicator is taken as the anchor. A row of a power or an interaction shows the coefficient of that term. Choose the anchor before looking at this table; the data cannot show which anchor is correct.")
				}
			}
			CheckBox { name: "parameterEstimatesFactorCovariances"; label: qsTr("Factor correlations"); info: qsTr("Display the factor correlations: the baseline on the Fisher z and the correlation scale, moderation effects on the Fisher z scale.") }

		}

		Group
		{
			Layout.row: 1
			Layout.column: 0
			title: qsTr("Advanced")
			CheckBox { label: qsTr("Transpose Global Invariance Fit table"); name: "transposeGlobalInvarianceFitTable"; info: qsTr("Show the models as rows of the Global Invariance Fit table. By default, the models are columns and the fit measures are rows, which keeps the table narrow when models are compared.") }
			CheckBox { label: qsTr("Show syntax")   ; name: "showSyntax"; info: qsTr("Show R code that fits each model with the MoFIA package outside JASP.") }
			CheckBox { label: qsTr("Show warnings") ; name: "warnings"  ; info: qsTr("List the warnings of each model fit. Identification, convergence and quadrature notes are always shown.") }
		}

		// EAP or WLE scores of the selected model are saved as columns owned by the analysis.
		CheckBox
		{
			Layout.row: 0
			Layout.column: 1
			Layout.rowSpan: 2
			Layout.alignment: Qt.AlignTop
			name: "factorScoreSavedToData"
			label: qsTr("Save factor scores to data")
			checked: false
			info: qsTr("Save factor scores (EAP or WLE) of the selected model, one column per factor.")

			DropDown
			{
				name: "factorScoreModel"
				label: qsTr("Model")
				// Register the source dependency before restoring a saved model choice.
				source: modFirstLayer
				info: qsTr("Model whose factor scores are saved (only if it converged).")
			}

			DropDown
			{
				name: "factorScoreMethod"
				label: qsTr("Method")
				values: [{value: "eap", label: qsTr("EAP")}, {value: "wle", label: qsTr("WLE")}]
				startValue: "eap"
				info: qsTr("EAP: expected a posteriori scores, which use the moderated factor means and variances as a prior and are shrunk towards them. WLE: Warm's weighted likelihood estimates, which use only the responses and the moderated indicator parameters and are not shrunk; with only continuous indicators they are maximum-likelihood (Bartlett) scores. WLE needs each indicator to load on one factor.")
			}

			TextField
			{
				name: "factorScoreColumnPrefix"
				label: qsTr("Prefix")
				// Column name = prefix + factor title, default prefix "FS_".
				defaultValue: "FS_"
				fieldWidth: 80
				info: qsTr("Text placed before each factor title in the saved score column names.")
			}

			CheckBox
			{
				name: "factorScoreStandardErrorSavedToData"
				label: qsTr("Also save standard errors")
				checked: false
				info: qsTr("Save one standard error column per factor. EAP uses the posterior standard deviation. WLE uses 1/√I, where I is the test information at the score. Neither includes the uncertainty of the parameter estimates.")

				TextField
				{
					name: "factorScoreStandardErrorColumnPostfix"
					label: qsTr("Postfix")
					defaultValue: "_SE"
					fieldWidth: 80
					info: qsTr("Text added after the score column name to name its standard error column.")
				}
			}
		}

	}


	Section
	{
		title: qsTr("Plots")
		id: plots
		info: qsTr("Plot how a parameter changes with the moderators, with pointwise confidence bands. For each model and parameter, the rows list all indicators or factors; a parameter that the model does not moderate is drawn as a constant curve.")

		TabView
		{

			values: invOpts.firstLayerValues
			name: "plotModelList"
			id: plotFirstLayer
			// The plot rows bind saved selections as they are created, so their sources must be ready first.
			depends: [factors, moderators, interactions]
			optionKey: "keyValue"
			optionKeyLabel: "keyLabel"
			addItemManually: false
			rowComponent: TabView
			{
				id: plotSecondLayer
				property string plotInvValue: rowValue
				name: "plotTypeList"
				optionKey: "keyValue"
				optionKeyLabel: "keyLabel"
				addItemManually: false
				values: [{value: "indicators", label: qsTr("Indicators")}, {value: "factors", label: qsTr("Factors")}]

				rowComponent: TabView
				{
					id: plotThirdLayer
					property string plotTypeValue: rowValue
					optionKey: "keyValue"
					optionKeyLabel: "keyLabel"
					name: "plotParameterList"
					addItemManually: false
					property int bindingRevision: 0
					onInitializedChanged: if (initialized) bindingRevision++;
					tabButtonWidth: (plotTypeValue === "indicators" && hasScaleIndicators ? 165 : 100) * jaspTheme.uiScale
					values: getValuesModOptions(plotTypeValue, factorCount, hasScaleIndicators, bindingRevision)

					rowComponent: ComponentsList
					{
						id: plotItemList
						name: "plotItemList"
						readonly property bool isCorrelation: rowValue === "covariances"
						property var factorPair: isCorrelation ? factorPairRow(factors.factorsTitles) : []
						property var correlationBinding: ({revision: 0, useTitles: true})
						addItemManually: false
						headerLabels: [qsTr("Moderator 1"), qsTr("Moderator 2"), qsTr("Display plot")]
						rSource: isCorrelation ? "" :
							"plotOptionsForQml." + plotSecondLayer.plotInvValue + "." + plotThirdLayer.plotTypeValue + "." + rowValue
						// Plot rows normally use titles. R also accepts factor names, so keep that key if it was saved.
						onInitializedChanged: if (initialized && isCorrelation && factorPair.length === 1)
							correlationBinding = {revision: correlationBinding.revision + 1,
								useTitles: columnsNames.indexOf(factorPair[0].value) === -1};
						values: isCorrelation ? sourceRows(correlationBinding.useTitles ?
							factorPairRow(factors.factorsTitles, true) : factorPair, correlationBinding.revision) : []

						rowComponent: RowLayout
						{
							Text { text: plotItemList.isCorrelation ? rowLabel : rowValue ; Layout.preferredWidth: 150*jaspTheme.uiScale }
							DropDown
							{
								name: "plotModerator1"
								id: plotMod1
								// Squared/cubic effects are automatically included in marginal effect plots,
								// so we only show base moderators and interaction terms
								source: [moderators, {name: "moderatorInteractionTerms", condition: "moderatorInteractionTermsInclude"}]

								addEmptyValue: true
								info: qsTr("Moderator on the x-axis. An included interaction term A:B puts A on the x-axis with lines for B; then leave Moderator 2 empty.")
								// The empty choice is first. Only clear the checkbox on user activation, so saved options can restore independently.
								onActivated: (index) => {
									if (index === 0 && !plotMod2.currentValue)
										displayPlot.checked = false;
								}
							}
							DropDown
							{
								name: "plotModerator2"
								id: plotMod2
								addEmptyValue: true
								source: plotMod1
								// source: [{id: plotMod1, discard: {values: [plotMod1.currentValue]}}]
								info: qsTr("Optional second moderator: lines for its values or levels (continuous: mean - 1 SD, mean, mean + 1 SD). Other moderators are held at their mean, 0 or reference level.")
								onActivated: (index) => {
									if (index === 0 && !plotMod1.currentValue)
										displayPlot.checked = false;
								}
							}

							CheckBox
							{
								id: displayPlot
								name: "includePlot"
								enabled: checked || !!plotMod1.currentValue || !!plotMod2.currentValue
								info: qsTr("Draw this plot.")
							}
						}
					}
				}
			}
		}
	}

}



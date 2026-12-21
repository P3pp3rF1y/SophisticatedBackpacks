package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.SharedConstants;
import net.minecraft.commands.Commands;
import net.minecraft.core.HolderLookup;
import net.minecraft.core.LayeredRegistryAccess;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.Identifier;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.RegistryLayer;
import net.minecraft.server.ReloadableServerResources;
import net.minecraft.server.WorldLoader;
import net.minecraft.server.packs.repository.PackRepository;
import net.minecraft.server.packs.repository.ServerPacksSource;
import net.minecraft.server.packs.resources.CloseableResourceManager;
import net.minecraft.server.permissions.PermissionSet;
import net.minecraft.util.CommonColors;
import net.minecraft.world.item.*;
import net.minecraft.world.item.crafting.*;
import net.minecraft.world.level.Level;
import net.minecraft.world.level.WorldDataConfiguration;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.subtypes.BackpackSubtypeInterpreter;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.subtypes.SubtypeInterpreters;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SmithingBackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.*;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import org.junit.jupiter.api.Tag;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;
import org.mockito.Mockito;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.concurrent.Executor;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.*;

@Tag("recipeViewerRegression")
class BackpackRecipeViewerDisplaySpecTest {
	@Test
	void tierUpgradeUsagePreservesFocusedBackpackComponents() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack tintedBasicBackpack = tintedStack(ModItems.BACKPACK.get());

		List<CraftingDisplayVariant> usages = getCraftingUsagesFor(catalog, tintedBasicBackpack);

		assertEquals(2, usages.size());
		assertTrue(usages.stream().allMatch(usage -> ItemStack.isSameItemSameComponents(tintedBasicBackpack, usage.inputs().get(4))));
		assertTrue(usages.stream().anyMatch(usage -> ItemStack.isSameItemSameComponents(tintedStack(ModItems.COPPER_BACKPACK.get()), usage.firstOutput())));
		assertTrue(usages.stream().anyMatch(usage -> ItemStack.isSameItemSameComponents(tintedStack(ModItems.IRON_BACKPACK.get()), usage.firstOutput())));
	}

	@Test
	void tierUpgradeRecipePreservesFocusedResultComponents() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack tintedIronBackpack = tintedStack(ModItems.IRON_BACKPACK.get());

		List<CraftingDisplayVariant> recipes = getCraftingRecipesFor(catalog, tintedIronBackpack);

		assertEquals(2, recipes.size());
		assertTrue(recipes.stream().anyMatch(recipe -> ItemStack.isSameItemSameComponents(tintedStack(ModItems.BACKPACK.get()), recipe.inputs().get(4))));
		assertTrue(
				recipes.stream().anyMatch(recipe -> ItemStack.isSameItemSameComponents(tintedStack(ModItems.COPPER_BACKPACK.get()), recipe.inputs().get(4))));
		assertTrue(recipes.stream().allMatch(recipe -> ItemStack.isSameItemSameComponents(tintedIronBackpack, recipe.firstOutput())));
	}

	@Test
	void ironTierRecipeCanComeFromBasicAndCopper() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack ironBackpack = new ItemStack(ModItems.IRON_BACKPACK.get());

		List<CraftingDisplayVariant> recipes = getCraftingRecipesFor(catalog, ironBackpack);

		assertEquals(2, recipes.size());
		assertTrue(recipes.stream().anyMatch(recipe -> ItemStack.isSameItem(new ItemStack(ModItems.BACKPACK.get()), recipe.inputs().get(4))));
		assertTrue(recipes.stream().anyMatch(recipe -> ItemStack.isSameItem(new ItemStack(ModItems.COPPER_BACKPACK.get()), recipe.inputs().get(4))));
	}

	@Test
	void tierUsageChainCanReachNetheriteSmithingUpgrade() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();

		ItemStack ironBackpack = new ItemStack(ModItems.IRON_BACKPACK.get());
		ItemStack goldBackpack = getCraftingUsagesFor(catalog, ironBackpack).getFirst().firstOutput();
		ItemStack diamondBackpack = getCraftingUsagesFor(catalog, goldBackpack).getFirst().firstOutput();
		List<SmithingDisplayVariant> smithingUsages = getSmithingUsagesFor(catalog, diamondBackpack);

		assertEquals(1, smithingUsages.size());
		assertTrue(ItemStack.isSameItem(new ItemStack(ModItems.NETHERITE_BACKPACK.get()), smithingUsages.getFirst().result()));
	}

	@Test
	void smithingUsagePreservesFocusedDiamondBackpackComponents() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack tintedDiamondBackpack = tintedStack(ModItems.DIAMOND_BACKPACK.get());

		List<SmithingDisplayVariant> usages = getSmithingUsagesFor(catalog, tintedDiamondBackpack);

		assertEquals(1, usages.size());
		assertSameStack(tintedDiamondBackpack, usages.getFirst().base());
		assertSameStack(tintedStack(ModItems.NETHERITE_BACKPACK.get()), usages.getFirst().result());
	}

	@Test
	void smithingRecipePreservesFocusedNetheriteBackpackComponents() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack tintedNetheriteBackpack = tintedStack(ModItems.NETHERITE_BACKPACK.get());

		List<SmithingDisplayVariant> recipes = getSmithingRecipesFor(catalog, tintedNetheriteBackpack);

		assertEquals(1, recipes.size());
		assertSameStack(tintedStack(ModItems.DIAMOND_BACKPACK.get()), recipes.getFirst().base());
		assertSameStack(tintedNetheriteBackpack, recipes.getFirst().result());
	}

	@Test
	void smithingSyntheticRecipeHolderUsesFocusedBaseAndResult() {
		SmithingDisplaySpec spec = getSmithingSpecForResult(createCatalog(), new ItemStack(ModItems.NETHERITE_BACKPACK.get()));
		ItemStack tintedNetheriteBackpack = tintedStack(ModItems.NETHERITE_BACKPACK.get());
		SmithingDisplayVariant focusedVariant = spec.getRecipesFor(tintedNetheriteBackpack).getFirst();

		RecipeHolder<SmithingRecipe> recipeHolder = spec.recipeHolder(focusedVariant);

		SmithingTransformRecipe recipe = (SmithingTransformRecipe) recipeHolder.value();
		assertTrue(recipe.baseIngredient().test(tintedStack(ModItems.DIAMOND_BACKPACK.get())));
		assertFalse(recipe.baseIngredient().test(tintedStack(ModItems.IRON_BACKPACK.get())));
		assertSameStack(tintedNetheriteBackpack,
				recipe.assemble(new SmithingRecipeInput(ItemStack.EMPTY, tintedStack(ModItems.DIAMOND_BACKPACK.get()), new ItemStack(Items.NETHERITE_INGOT))));
	}

	@Test
	void globalTierUpgradeDisplaysDoNotIncludeGeneratedTintedVariants() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();

		List<CraftingDisplayVariant> globalVariants = catalog.getGlobalCraftingDisplays().stream().flatMap(view -> view.variants().stream()).toList();

		assertFalse(globalVariants.isEmpty());
		assertTrue(globalVariants.stream().noneMatch(variant -> isTinted(variant.firstOutput())));
		assertTrue(globalVariants.stream().noneMatch(variant -> variant.inputs().stream().anyMatch(BackpackRecipeViewerDisplaySpecTest::isTinted)));
	}

	@Test
	void globalSmithingDisplaysDoNotIncludeGeneratedTintedVariants() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();

		List<SmithingDisplayVariant> globalVariants = catalog.getGlobalSmithingDisplays().stream().flatMap(view -> view.variants().stream()).toList();

		assertFalse(globalVariants.isEmpty());
		assertTrue(globalVariants.stream().noneMatch(variant -> isTinted(variant.base())));
		assertTrue(globalVariants.stream().noneMatch(variant -> isTinted(variant.result())));
	}

	@Test
	void focusedHigherTierSingleColorDyeRecipeNarrowsDyeInputAndResult() {
		SingleColorDyeRecipeSpec ironBackpackDyeSpec = createCatalog().getGroupedCraftingSpecs().stream()
				.filter(spec -> spec.sourceStacks().stream().anyMatch(stack -> stack.is(ModItems.IRON_BACKPACK.get()))).findFirst().orElseThrow();
		ItemStack redIronBackpack = new ItemStack(ModItems.IRON_BACKPACK.get());
		BackpackItem.setColors(redIronBackpack, CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED), CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED));
		redIronBackpack.set(ModCoreDataComponents.NUMBER_OF_INVENTORY_SLOTS, 54);
		redIronBackpack.set(ModCoreDataComponents.NUMBER_OF_UPGRADE_SLOTS, 2);

		List<RecipeHolder<GroupedCraftingRecipe>> focusedRecipes = ironBackpackDyeSpec.getRecipesFor(redIronBackpack);

		assertEquals(1, focusedRecipes.size());
		GroupedCraftingRecipe focusedRecipe = focusedRecipes.getFirst().value();
		assertEquals(1, focusedRecipe.getVariants().size());
		assertEquals(2, focusedRecipe.getInputSlots().size());
		assertEquals(1, focusedRecipe.getInputSlots().get(1).size());
		assertSameStack(new ItemStack(dyeItem(DyeColor.RED)), focusedRecipe.getInputSlots().get(1).getFirst());
		assertSameStack(redIronBackpack, focusedRecipe.getResultStacks().getFirst());
	}

	@Test
	void assembleUsesWoolTintWhenAllThreeMatch() {
		try (TestRecipeResources.LoadedResources resources = TestRecipeResources.load()) {
			SleepingUpgradeRecipe recipe = getSleepingUpgradeRecipe(resources);
			Level level = Mockito.mock(Level.class);
			CraftingInput offsetT = CraftingInput.of(3, 3,
					List.of(ItemStack.EMPTY, ItemStack.EMPTY, ItemStack.EMPTY, new ItemStack(Items.WOOL.red()), new ItemStack(Items.WOOL.red()),
							new ItemStack(Items.WOOL.red()), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY));

			boolean matches = recipe.matches(offsetT, level);
			ItemStack result = recipe.assemble(offsetT);

			assertTrue(matches);
			assertTrue(result.is(ModItems.SLEEPING_UPGRADE.get()));
			assertEquals(CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED) & 0xFFFFFF, SleepingUpgradeItem.getColor(result));
		}
	}

	@Test
	void assembleKeepsDefaultWhenOneOfThreeWoolsDiffers() {
		try (TestRecipeResources.LoadedResources resources = TestRecipeResources.load()) {
			SleepingUpgradeRecipe recipe = getSleepingUpgradeRecipe(resources);
			Level level = Mockito.mock(Level.class);
			ItemStack defaultUpgrade = ClientRecipeHelper.getResultItem(recipe, resources.registryLookup());
			CraftingInput mixed = CraftingInput.of(3, 2, List.of(new ItemStack(Items.WOOL.red()), new ItemStack(Items.WOOL.white()),
					new ItemStack(Items.WOOL.red()), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY));

			boolean matches = recipe.matches(mixed, level);
			ItemStack result = recipe.assemble(mixed);

			assertTrue(matches);
			assertFalse(defaultUpgrade.has(ModDataComponents.SLEEPING_BAG_COLOR));
			assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(defaultUpgrade));
			assertSameStack(defaultUpgrade, result);
		}
	}

	private static SleepingUpgradeRecipe getSleepingUpgradeRecipe(TestRecipeResources.LoadedResources resources) {
		Recipe<?> loadedRecipe = resources.recipeManager().byKey(ClientRecipeHelper.recipeKey(SophisticatedBackpacks.getIdentifier("sleeping_upgrade")))
				.orElseThrow().value();
		return assertInstanceOf(SleepingUpgradeRecipe.class, loadedRecipe);
	}

	@Test
	void sleepingWoolCardsShowMatchingDyesAndMixedDefaults() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		Identifier recipeId = SophisticatedBackpacks.getIdentifier("sleeping_upgrade");
		ItemStack upgradeBase = new ItemStack(ModItems.UPGRADE_BASE.get());
		ItemStack undyedUpgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		Map<Item, Integer> woolTints = Arrays.stream(DyeColor.values())
				.collect(Collectors.toMap(color -> BuiltInRegistries.ITEM.getValue(Identifier.withDefaultNamespace(color.getName() + "_wool")),
						color -> CommonColors.TEXTURE_TINT_COLORS.pick(color) & 0xFFFFFF));

		List<CraftingDisplayView> cards = catalog.getGlobalCraftingDisplays().stream().filter(view -> view.spec().replacedRecipeIds().contains(recipeId))
				.toList();

		assertEquals(2, cards.size());
		CraftingDisplayView matching = cards.getFirst();
		CraftingDisplayView mixed = cards.getLast();
		assertEquals(recipeId, matching.spec().id());
		assertNotEquals(recipeId, mixed.spec().id());
		for (CraftingDisplayView card : cards) {
			assertEquals(recipeId, card.spec().transferRecipeId());
			assertEquals(3, card.spec().width());
			assertEquals(2, card.spec().height());
			assertTrue(card.variants().stream().allMatch(variant -> variant.inputs().size() == 6 && variant.inputs().get(3).isEmpty()
					&& ItemStack.isSameItemSameComponents(upgradeBase, variant.inputs().get(4)) && variant.inputs().get(5).isEmpty()));
		}
		assertEquals(woolTints.keySet(), matching.variants().stream().map(variant -> variant.inputs().getFirst().getItem()).collect(Collectors.toSet()));
		assertEquals(woolTints.size(), matching.variants().size());
		for (CraftingDisplayVariant variant : matching.variants()) {
			ItemStack wool = variant.inputs().getFirst();
			assertEquals(1, distinctWoolCount(variant));
			assertEquals(woolTints.get(wool.getItem()), variant.firstOutput().get(ModDataComponents.SLEEPING_BAG_COLOR));
		}
		assertTrue(mixed.variants().stream()
				.allMatch(variant -> distinctWoolCount(variant) > 1 && ItemStack.isSameItemSameComponents(undyedUpgrade, variant.firstOutput())));
		assertTrue(mixed.variants().stream().anyMatch(variant -> distinctWoolCount(variant) == 2));
		assertTrue(mixed.variants().stream().anyMatch(variant -> distinctWoolCount(variant) == 3));
	}

	@Test
	void sleepingWoolCardsKeepCompleteVariantsWhenFocused() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack redWool = new ItemStack(Items.WOOL.red());
		ItemStack undyedUpgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		ItemStack redUpgrade = undyedUpgrade.copy();
		SleepingUpgradeItem.setColor(redUpgrade, CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED));

		List<CraftingDisplayView> usages = catalog.getCraftingUsagesFor(redWool).stream().filter(view -> view.spec().hasCorrelatedVariants()).toList();
		List<CraftingDisplayView> redRecipes = catalog.getCraftingRecipesFor(redUpgrade).stream().filter(view -> !view.spec().shapeless()).toList();
		List<CraftingDisplayView> undyedRecipes = catalog.getCraftingRecipesFor(undyedUpgrade);

		assertEquals(2, usages.size());
		assertTrue(usages.stream().flatMap(view -> view.variants().stream())
				.allMatch(variant -> variant.inputs().subList(0, 3).stream().anyMatch(wool -> ItemStack.isSameItemSameComponents(redWool, wool))));
		assertEquals(1, redRecipes.size());
		assertEquals(1, redRecipes.getFirst().variants().size());
		assertTrue(redRecipes.getFirst().variants().getFirst().inputs().subList(0, 3).stream().allMatch(wool -> wool.is(Items.WOOL.red())));
		assertEquals(1, undyedRecipes.size());
		assertTrue(undyedRecipes.getFirst().variants().stream().allMatch(variant -> distinctWoolCount(variant) > 1));
	}

	@Test
	void getComfortsRecipeOmitsTheCardWhenNoConversionsAreLoaded() {
		try (MockedStatic<ClientRecipeHelper> recipes = Mockito.mockStatic(ClientRecipeHelper.class)) {
			recipes.when(() -> ClientRecipeHelper.getRecipe(Mockito.any(Identifier.class))).thenReturn(Optional.empty());

			Optional<CraftingDisplaySpec> card = SleepingUpgradeRecipeDisplays.getComfortsRecipe();

			assertTrue(card.isEmpty());
		}
	}

	@Test
	void registerDyeRecipesOmitsSleepingUpgradeWhenDyeRecipeIsNotLoaded() {
		IRecipeViewerDisplayCatalog catalog = new RecipeViewerDisplayCatalog();
		try (TestRecipeResources.LoadedResources resources = TestRecipeResources.load();
				MockedStatic<ClientRecipeHelper> recipes = Mockito.mockStatic(ClientRecipeHelper.class)) {
			recipes.when(() -> ClientRecipeHelper.getRecipe(Mockito.any(Identifier.class))).thenAnswer(invocation -> {
				Identifier id = invocation.getArgument(0);
				return id.equals(SophisticatedBackpacks.getIdentifier("sleeping_upgrade_dye"))
						? Optional.empty()
						: resources.recipeManager().byKey(ClientRecipeHelper.recipeKey(id));
			});

			BackpackRecipeViewerDisplays.registerDyeRecipes(catalog, stack -> Optional.empty());

			assertFalse(catalog.getGroupedCraftingSpecs().stream()
					.anyMatch(spec -> spec.id().equals(SophisticatedBackpacks.getIdentifier("single_color_sleeping_upgrade"))));
		}
	}

	@Test
	void getUsagesForSleepingUpgradePairsEachDyeWithItsResult() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		SingleColorDyeRecipeSpec spec = catalog.getGroupedCraftingSpecs().stream().filter(SingleColorDyeRecipeSpec.class::isInstance)
				.map(SingleColorDyeRecipeSpec.class::cast)
				.filter(recipe -> recipe.id().equals(SophisticatedBackpacks.getIdentifier("single_color_sleeping_upgrade"))).findFirst().orElseThrow();
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		PropertyBasedSubtypeInterpreter subtype = SubtypeInterpreters.getSubtypeInterpreters().get(upgrade.getItem());
		Map<Item, Integer> expectedTints = Arrays.stream(DyeColor.values())
				.collect(Collectors.toMap(BackpackRecipeViewerDisplaySpecTest::dyeItem, color -> CommonColors.TEXTURE_TINT_COLORS.pick(color) & 0xFFFFFF));
		ItemStack redDye = new ItemStack(Items.DYE.red());

		GroupedCraftingRecipe display = spec.getUsagesFor(upgrade).getFirst().value();
		Map<Item, Integer> displayedTints = display.getVariants().stream().collect(
				Collectors.toMap(variant -> variant.displayedInputs().getFirst().getItem(), variant -> SleepingUpgradeItem.getColor(variant.result())));
		ItemStack redResult = display.findResultForDisplayedInput(redDye).orElseThrow();
		GroupedCraftingRecipe focusedRecipe = spec.getRecipesFor(redResult).getFirst().value();

		assertTrue(DyeRecipesMaker.canShowDyeUsagesFor(upgrade));
		assertFalse(DyeRecipesMaker.canShowDyeRecipesFor(upgrade));
		assertNull(subtype.getComparableData(upgrade));
		assertEquals(expectedTints, displayedTints);
		assertTrue(display.getVariants().stream().allMatch(variant -> variant.result().is(ModItems.SLEEPING_UPGRADE.get())));
		assertEquals(2, display.getInputSlots().size());
		assertSameStack(upgrade, display.getInputSlots().getFirst().getFirst());
		assertEquals(CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED) & 0xFFFFFF, SleepingUpgradeItem.getColor(redResult));
		assertTrue(DyeRecipesMaker.canShowDyeRecipesFor(redResult));
		assertNotNull(subtype.getComparableData(redResult));
		assertSameStack(redDye, focusedRecipe.getInputSlots().get(1).getFirst());
	}

	private static long distinctWoolCount(CraftingDisplayVariant variant) {
		return variant.inputs().subList(0, 3).stream().map(ItemStack::getItem).distinct().count();
	}

	private static ItemStack tintedStack(Item item) {
		ItemStack stack = new ItemStack(item);
		BackpackItem.setColors(stack, 0x336699, 0x99CC33);
		return stack;
	}

	private static boolean isTinted(ItemStack stack) {
		if (!(stack.getItem() instanceof BackpackItem)) {
			return false;
		}
		BackpackWrapper wrapper = (BackpackWrapper) BackpackWrapper.fromStack(stack);
		return wrapper.getMainColor() != BackpackWrapper.DEFAULT_MAIN_COLOR || wrapper.getAccentColor() != BackpackWrapper.DEFAULT_ACCENT_COLOR;
	}

	private static IRecipeViewerDisplayCatalog createCatalog() {
		IRecipeViewerDisplayCatalog catalog = new RecipeViewerDisplayCatalog();
		BackpackSubtypeInterpreter subtypeInterpreter = new BackpackSubtypeInterpreter();
		IRecipeViewerDisplayContext context = stack -> stack.getItem() instanceof BackpackItem ? Optional.of(subtypeInterpreter) : Optional.empty();
		try (TestRecipeResources.LoadedResources resources = TestRecipeResources.load();
				MockedStatic<ClientRecipeHelper> clientRecipeHelper = Mockito.mockStatic(ClientRecipeHelper.class, Mockito.CALLS_REAL_METHODS)) {
			mockClientRecipeHelper(clientRecipeHelper, resources);
			BackpackRecipeViewerDisplays.register(catalog, context);
		}
		return catalog;
	}

	@SuppressWarnings({"unchecked", "rawtypes"})
	private static void mockClientRecipeHelper(MockedStatic<ClientRecipeHelper> clientRecipeHelper, TestRecipeResources.LoadedResources resources) {
		RecipeManager recipeManager = resources.recipeManager();
		clientRecipeHelper.when(() -> ClientRecipeHelper.transformAllRecipeHoldersOfTypeIntoMultiple(Mockito.any(), Mockito.any(), Mockito.any()))
				.thenAnswer(invocation -> {
					RecipeType recipeType = invocation.getArgument(0);
					Class recipeClass = invocation.getArgument(1);
					return ClientRecipeHelper.transformAllRecipeHoldersOfTypeIntoMultiple(recipeManager, recipeType, recipeClass, invocation.getArgument(2));
				});
		clientRecipeHelper.when(() -> ClientRecipeHelper.transformAllRecipeHoldersOfType(Mockito.any(), Mockito.any(), Mockito.any()))
				.thenAnswer(invocation -> {
					RecipeType recipeType = invocation.getArgument(0);
					Class recipeClass = invocation.getArgument(1);
					return ClientRecipeHelper.transformAllRecipeHoldersOfType(recipeManager, recipeType, recipeClass, invocation.getArgument(2));
				});
		clientRecipeHelper.when(() -> ClientRecipeHelper.assemble(Mockito.any(), Mockito.any()))
				.thenAnswer(invocation -> assembleRecipe(invocation.getArgument(0), invocation.getArgument(1), resources.registryLookup()));
		clientRecipeHelper.when(() -> ClientRecipeHelper.getResultItem(Mockito.any()))
				.thenAnswer(invocation -> ClientRecipeHelper.getResultItem(invocation.getArgument(0), resources.registryLookup()));
		clientRecipeHelper.when(() -> ClientRecipeHelper.getRecipe(Mockito.any(Identifier.class)))
				.thenAnswer(invocation -> recipeManager.byKey(ClientRecipeHelper.recipeKey(invocation.getArgument(0))));
	}

	private static ItemStack assembleRecipe(Recipe<CraftingInput> recipe, CraftingInput input, HolderLookup.Provider registryLookup) {
		if (recipe instanceof BackpackUpgradeRecipe) {
			ItemStack result = ClientRecipeHelper.getResultItem(recipe, registryLookup).copy();
			for (int slot = 0; slot < input.size(); slot++) {
				ItemStack slotStack = input.getItem(slot);
				if (slotStack.getItem() instanceof BackpackItem) {
					result.applyComponents(slotStack.getComponents());
					return result;
				}
			}
		}
		return ClientRecipeHelper.assemble(recipe, input, registryLookup);
	}

	private static List<RecipeHolder<?>> createRecipeHolders() {
		return List.of(
				new RecipeHolder<>(ClientRecipeHelper.recipeKey(Identifier.parse("test:backpack_to_iron_backpack")),
						backpackUpgradeRecipe(ModItems.BACKPACK.get(), ModItems.IRON_BACKPACK.get())),
				new RecipeHolder<>(ClientRecipeHelper.recipeKey(Identifier.parse("test:copper_backpack_to_iron_backpack")),
						backpackUpgradeRecipe(ModItems.COPPER_BACKPACK.get(), ModItems.IRON_BACKPACK.get())),
				new RecipeHolder<>(ClientRecipeHelper.recipeKey(Identifier.parse("test:iron_backpack_to_gold_backpack")),
						backpackUpgradeRecipe(ModItems.IRON_BACKPACK.get(), ModItems.GOLD_BACKPACK.get())),
				new RecipeHolder<>(ClientRecipeHelper.recipeKey(Identifier.parse("test:gold_backpack_to_diamond_backpack")),
						backpackUpgradeRecipe(ModItems.GOLD_BACKPACK.get(), ModItems.DIAMOND_BACKPACK.get())),
				new RecipeHolder<>(ClientRecipeHelper.recipeKey(Identifier.parse("test:diamond_backpack_to_netherite_backpack")),
						smithingBackpackUpgradeRecipe()));
	}

	private static BackpackUpgradeRecipe backpackUpgradeRecipe(Item sourceItem, Item resultItem) {
		List<Optional<Ingredient>> ingredients = new ArrayList<>(Collections.nCopies(9, Optional.empty()));
		ingredients.set(4, Optional.of(Ingredient.of(sourceItem)));
		return new BackpackUpgradeRecipe(new ShapedRecipe(new Recipe.CommonInfo(true), new CraftingRecipe.CraftingBookInfo(CraftingBookCategory.MISC, ""),
				new ShapedRecipePattern(3, 3, ingredients, Optional.empty()), ItemStackTemplate.fromNonEmptyStack(new ItemStack(resultItem))));
	}

	private static SmithingBackpackUpgradeRecipe smithingBackpackUpgradeRecipe() {
		return new SmithingBackpackUpgradeRecipe(new Recipe.CommonInfo(true), Optional.of(Ingredient.of(Items.NETHERITE_UPGRADE_SMITHING_TEMPLATE)),
				Ingredient.of(ModItems.DIAMOND_BACKPACK.get()), Optional.of(Ingredient.of(Items.NETHERITE_INGOT)),
				ItemStackTemplate.fromNonEmptyStack(new ItemStack(ModItems.NETHERITE_BACKPACK.get())));
	}

	private static Item dyeItem(DyeColor color) {
		return switch (color) {
			case WHITE -> Items.DYE.white();
			case ORANGE -> Items.DYE.orange();
			case MAGENTA -> Items.DYE.magenta();
			case LIGHT_BLUE -> Items.DYE.lightBlue();
			case YELLOW -> Items.DYE.yellow();
			case LIME -> Items.DYE.lime();
			case PINK -> Items.DYE.pink();
			case GRAY -> Items.DYE.gray();
			case LIGHT_GRAY -> Items.DYE.lightGray();
			case CYAN -> Items.DYE.cyan();
			case PURPLE -> Items.DYE.purple();
			case BLUE -> Items.DYE.blue();
			case BROWN -> Items.DYE.brown();
			case GREEN -> Items.DYE.green();
			case RED -> Items.DYE.red();
			case BLACK -> Items.DYE.black();
		};
	}

	private static List<CraftingDisplayVariant> getCraftingUsagesFor(IRecipeViewerDisplayCatalog catalog, ItemStack stack) {
		return catalog.getCraftingSpecs().stream().flatMap(spec -> spec.getUsagesFor(stack).stream()).toList();
	}

	private static List<CraftingDisplayVariant> getCraftingRecipesFor(IRecipeViewerDisplayCatalog catalog, ItemStack stack) {
		return catalog.getCraftingSpecs().stream().flatMap(spec -> spec.getRecipesFor(stack).stream()).toList();
	}

	private static List<SmithingDisplayVariant> getSmithingUsagesFor(IRecipeViewerDisplayCatalog catalog, ItemStack stack) {
		return catalog.getSmithingUsagesFor(stack).stream().flatMap(view -> view.variants().stream()).toList();
	}

	private static List<SmithingDisplayVariant> getSmithingRecipesFor(IRecipeViewerDisplayCatalog catalog, ItemStack stack) {
		return catalog.getSmithingRecipesFor(stack).stream().flatMap(view -> view.variants().stream()).toList();
	}

	private static SmithingDisplaySpec getSmithingSpecForResult(IRecipeViewerDisplayCatalog catalog, ItemStack stack) {
		return catalog.getSmithingRecipesFor(stack).getFirst().spec();
	}

	private static void assertSameStack(ItemStack expected, ItemStack actual) {
		assertTrue(ItemStack.isSameItemSameComponents(expected, actual), "Expected " + expected + " but got " + actual);
	}

	private final static class TestRecipeResources {
		private TestRecipeResources() {
		}

		private static LoadedResources load() {
			SharedConstants.tryDetectVersion();
			Bootstrap.bootStrap();

			ExecutorService backgroundExecutor = Executors.newFixedThreadPool(2);
			Executor gameExecutor = Runnable::run;
			try {
				PackRepository packRepository = ServerPacksSource.createVanillaTrustedRepository();
				WorldLoader.PackConfig packConfig = new WorldLoader.PackConfig(packRepository, WorldDataConfiguration.DEFAULT, false, false);
				WorldLoader.InitConfig initConfig = new WorldLoader.InitConfig(packConfig, Commands.CommandSelection.INTEGRATED, PermissionSet.NO_PERMISSIONS);

				return WorldLoader.load(initConfig, context -> new WorldLoader.DataLoadOutput<>(UnitCookie.INSTANCE, context.datapackDimensions()),
						(resourceManager, resources, registries, cookie) -> new LoadedResources(resourceManager, resources, registries), backgroundExecutor,
						gameExecutor).join();
			} finally {
				backgroundExecutor.shutdown();
			}
		}

		private enum UnitCookie {
			INSTANCE
		}

		private record LoadedResources(CloseableResourceManager resourceManager, ReloadableServerResources serverResources,
				LayeredRegistryAccess<RegistryLayer> registries) implements AutoCloseable {
			private RecipeManager recipeManager() {
				return serverResources.getRecipeManager();
			}

			private HolderLookup.Provider registryLookup() {
				return serverResources.getRegistryLookup();
			}

			@Override
			public void close() {
				resourceManager.close();
			}
		}
	}
}

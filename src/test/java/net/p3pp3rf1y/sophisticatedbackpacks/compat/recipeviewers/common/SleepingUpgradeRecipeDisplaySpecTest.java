package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import com.google.gson.JsonObject;
import com.google.gson.JsonParser;
import net.minecraft.core.Holder;
import net.minecraft.core.RegistryAccess;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.tags.ItemTags;
import net.minecraft.tags.TagKey;
import net.minecraft.world.Container;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.DyeItem;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.CraftingBookCategory;
import net.minecraft.world.item.crafting.Recipe;
import net.minecraft.world.item.crafting.RecipeType;
import net.minecraft.world.level.Level;
import net.minecraftforge.common.crafting.ConditionalAdvancement;
import net.minecraftforge.common.crafting.CraftingHelper;
import net.minecraftforge.common.crafting.VanillaIngredientSerializer;
import net.minecraftforge.common.crafting.conditions.ICondition;
import net.minecraftforge.common.crafting.conditions.ModLoadedCondition;
import net.minecraftforge.fml.ModList;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common.subtypes.SubtypeInterpreters;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeDyeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeTestBootstrap;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplaySpec;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplayVariant;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplayView;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.GroupedCraftingRecipe;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.IRecipeViewerDisplayCatalog;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.RecipeViewerDisplayCatalog;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.SingleColorDyeRecipeSpec;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.mockito.MockedStatic;

import java.io.InputStreamReader;
import java.nio.charset.StandardCharsets;
import java.util.Arrays;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Optional;
import java.util.Set;
import java.util.function.Function;
import java.util.stream.Collectors;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.ArgumentMatchers.any;
import static org.mockito.ArgumentMatchers.anyBoolean;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.ArgumentMatchers.eq;
import static org.mockito.Mockito.CALLS_REAL_METHODS;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;

class SleepingUpgradeRecipeDisplaySpecTest {
	private static final ResourceLocation WOOL_RECIPE_ID = SophisticatedBackpacks.getRL("sleeping_upgrade");
	private static Map<TagKey<Item>, List<Holder<Item>>> originalItemTags;
	private static SleepingUpgradeRecipe recipe;
	private static JsonObject recipeJson;

	@BeforeAll
	static void loadRecipe() throws Exception {
		SleepingUpgradeTestBootstrap.bootstrap();
		SleepingUpgradeTestBootstrap.bindBackpackTiers();
		originalItemTags = new HashMap<>();
		BuiltInRegistries.ITEM.getTags().forEach(pair -> originalItemTags.put(pair.getFirst(), pair.getSecond().stream().toList()));
		Map<TagKey<Item>, List<Holder<Item>>> tagsWithWool = new HashMap<>(originalItemTags);
		List<Holder<Item>> vanillaWool = Arrays.stream(DyeColor.values()).map(color -> BuiltInRegistries.ITEM.wrapAsHolder(wool(color))).toList();
		tagsWithWool.put(ItemTags.WOOL, vanillaWool);
		BuiltInRegistries.ITEM.bindTags(tagsWithWool);
		if (CraftingHelper.getID(VanillaIngredientSerializer.INSTANCE) == null) {
			CraftingHelper.register(new ResourceLocation("minecraft", "item"), VanillaIngredientSerializer.INSTANCE);
		}
		try (InputStreamReader input = new InputStreamReader(
				Objects.requireNonNull(
						SleepingUpgradeRecipeDisplaySpecTest.class.getResourceAsStream("/data/sophisticatedbackpacks/recipes/sleeping_upgrade.json")),
				StandardCharsets.UTF_8)) {
			recipeJson = JsonParser.parseReader(input).getAsJsonObject();
		}
		recipe = readRecipe(recipeJson);
	}

	private static SleepingUpgradeRecipe readRecipe(JsonObject json) {
		try (MockedStatic<CraftingHelper> crafting = mockStatic(CraftingHelper.class, CALLS_REAL_METHODS)) {
			// The separate test JVM binds its fixture items in the vanilla registry without starting FML.
			crafting.when(() -> CraftingHelper.getItem(anyString(), anyBoolean()))
					.thenAnswer(invocation -> BuiltInRegistries.ITEM.getOptional(new ResourceLocation(invocation.getArgument(0, String.class))).orElseThrow());
			return new SleepingUpgradeRecipe.Serializer().fromJson(WOOL_RECIPE_ID, json);
		}
	}

	@Test
	void generatedComfortsConversionAndUnlockAreExcludedWhenComfortsIsAbsent() throws Exception {
		CraftingHelper.register(ModLoadedCondition.Serializer.INSTANCE);
		JsonObject conversion = readGeneratedJson("/data/sophisticatedbackpacks/recipes/compat/comforts/sleeping_upgrade_red.json");
		JsonObject unlock = readGeneratedJson("/data/sophisticatedbackpacks/advancements/recipes/misc/compat/comforts/sleeping_upgrade_red.json");
		ModList mods = mock(ModList.class);

		try (MockedStatic<ModList> modList = mockStatic(ModList.class)) {
			modList.when(ModList::get).thenReturn(mods);

			assertFalse(CraftingHelper.processConditions(conversion, "conditions", ICondition.IContext.EMPTY));
			assertNull(ConditionalAdvancement.processConditional(unlock, ICondition.IContext.EMPTY));
		}
	}

	private static JsonObject readGeneratedJson(String path) throws Exception {
		try (InputStreamReader input = new InputStreamReader(Objects.requireNonNull(SleepingUpgradeRecipeDisplaySpecTest.class.getResourceAsStream(path)),
				StandardCharsets.UTF_8)) {
			return JsonParser.parseReader(input).getAsJsonObject();
		}
	}

	@AfterAll
	static void restoreTags() {
		if (originalItemTags != null) {
			BuiltInRegistries.ITEM.resetTags();
			BuiltInRegistries.ITEM.bindTags(originalItemTags);
		}
	}

	@Test
	void assembleUsesWoolTintWhenAllThreeMatch() {
		Level level = mock(Level.class);
		CraftingContainer offsetT = SleepingUpgradeRecipeDisplays.craftingInput(3, 3,
				List.of(ItemStack.EMPTY, ItemStack.EMPTY, ItemStack.EMPTY, new ItemStack(Items.RED_WOOL), new ItemStack(Items.RED_WOOL),
						new ItemStack(Items.RED_WOOL), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY));

		boolean matches = recipe.matches(offsetT, level);
		ItemStack result = recipe.assemble(offsetT, RegistryAccess.EMPTY);

		assertTrue(matches);
		assertTrue(result.is(ModItems.SLEEPING_UPGRADE.get()));
		assertEquals(Optional.of(tint(DyeColor.RED)), SleepingUpgradeItem.getCustomColor(result));
	}

	@Test
	void assembleKeepsDefaultWhenOneOfThreeWoolsDiffers() {
		Level level = mock(Level.class);
		ItemStack defaultUpgrade = recipe.getResultItem(RegistryAccess.EMPTY);
		CraftingContainer input = SleepingUpgradeRecipeDisplays.craftingInput(3, 2, List.of(new ItemStack(Items.RED_WOOL), new ItemStack(Items.WHITE_WOOL),
				new ItemStack(Items.RED_WOOL), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY));

		boolean matches = recipe.matches(input, level);
		ItemStack result = recipe.assemble(input, RegistryAccess.EMPTY);

		assertTrue(matches);
		assertEquals(Optional.empty(), SleepingUpgradeItem.getCustomColor(defaultUpgrade));
		assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(defaultUpgrade));
		assertTrue(ItemStack.matches(defaultUpgrade, result));
	}

	@Test
	void serializerPreservesDisabledRecipeNotification() {
		JsonObject silentRecipe = recipeJson.deepCopy();
		silentRecipe.addProperty("show_notification", false);

		SleepingUpgradeRecipe loadedRecipe = readRecipe(silentRecipe);

		assertFalse(loadedRecipe.showNotification());
	}

	@Test
	void sleepingWoolCardsShowMatchingDyesAndMixedDefaults() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack upgradeBase = new ItemStack(ModItems.UPGRADE_BASE.get());
		ItemStack defaultUpgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		Map<Item, Integer> woolTints = Arrays.stream(DyeColor.values())
				.collect(Collectors.toMap(SleepingUpgradeRecipeDisplaySpecTest::wool, SleepingUpgradeRecipeDisplaySpecTest::tint));

		List<CraftingDisplayView> displays = catalog.getGlobalCraftingDisplays().stream()
				.filter(display -> display.spec().replacedRecipeIds().contains(WOOL_RECIPE_ID)).toList();

		assertEquals(2, displays.size());
		CraftingDisplayView matching = displays.get(0);
		CraftingDisplayView mixed = displays.get(1);
		assertEquals(WOOL_RECIPE_ID, matching.spec().id());
		assertNotEquals(WOOL_RECIPE_ID, mixed.spec().id());
		for (CraftingDisplayView display : displays) {
			assertTrue(display.spec().hasCorrelatedVariants());
			assertEquals(WOOL_RECIPE_ID, display.spec().transferRecipeId());
			assertEquals(3, display.spec().width());
			assertEquals(2, display.spec().height());
			assertTrue(display.variants().stream().allMatch(row -> row.inputs().size() == 6 && row.inputs().get(3).isEmpty()
					&& ItemStack.isSameItemSameTags(upgradeBase, row.inputs().get(4)) && row.inputs().get(5).isEmpty()));
		}
		assertEquals(woolTints.keySet(), matching.variants().stream().map(row -> row.inputs().get(0).getItem()).collect(Collectors.toSet()));
		assertEquals(woolTints.size(), matching.variants().size());
		for (CraftingDisplayVariant row : matching.variants()) {
			assertEquals(1, distinctWoolCount(row));
			assertEquals(Optional.of(woolTints.get(row.inputs().get(0).getItem())), SleepingUpgradeItem.getCustomColor(row.firstOutput()));
		}
		assertTrue(mixed.variants().stream().allMatch(row -> ItemStack.isSameItemSameTags(defaultUpgrade, row.firstOutput())));
		assertEquals(Set.of(2L, 3L), mixed.variants().stream().map(SleepingUpgradeRecipeDisplaySpecTest::distinctWoolCount).collect(Collectors.toSet()));
	}

	@Test
	void sleepingWoolCardsKeepCompleteVariantsWhenFocused() {
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		ItemStack redWool = new ItemStack(Items.RED_WOOL);
		ItemStack defaultUpgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		ItemStack redUpgrade = defaultUpgrade.copy();
		SleepingUpgradeItem.setColor(redUpgrade, tint(DyeColor.RED));

		List<CraftingDisplayView> usages = catalog.getCraftingUsagesFor(redWool).stream().filter(view -> view.spec().hasCorrelatedVariants()).toList();
		List<CraftingDisplayView> redRecipes = catalog.getCraftingRecipesFor(redUpgrade).stream().filter(view -> !view.spec().shapeless()).toList();
		List<CraftingDisplayView> defaultRecipes = catalog.getCraftingRecipesFor(defaultUpgrade);

		assertEquals(2, usages.size());
		assertTrue(usages.stream().flatMap(view -> view.variants().stream())
				.allMatch(row -> row.inputs().subList(0, 3).stream().anyMatch(wool -> ItemStack.isSameItemSameTags(redWool, wool))));
		assertEquals(1, redRecipes.size());
		assertEquals(1, redRecipes.get(0).variants().size());
		assertTrue(redRecipes.get(0).variants().get(0).inputs().subList(0, 3).stream().allMatch(wool -> wool.is(Items.RED_WOOL)));
		assertEquals(1, defaultRecipes.size());
		assertTrue(defaultRecipes.get(0).variants().stream().allMatch(row -> distinctWoolCount(row) > 1));
	}

	@Test
	void getComfortsRecipeOmitsTheCardWhenNoConversionsAreLoaded() {
		try (MockedStatic<ClientRecipeHelper> ignored = mockStatic(ClientRecipeHelper.class)) {
			assertTrue(SleepingUpgradeRecipeDisplays.getComfortsRecipe().isEmpty());
		}
	}

	@Test
	void getUsagesForSleepingUpgradePairsEachDyeWithItsResult() {
		ItemStack undyed = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		IRecipeViewerDisplayCatalog catalog = createCatalog();
		SingleColorDyeRecipeSpec spec = catalog.getGroupedCraftingSpecs().stream().filter(SingleColorDyeRecipeSpec.class::isInstance)
				.map(SingleColorDyeRecipeSpec.class::cast).filter(card -> card.id().equals(SophisticatedBackpacks.getRL("single_color_sleeping_upgrade")))
				.findFirst().orElseThrow();
		PropertyBasedSubtypeInterpreter subtype = SubtypeInterpreters.getSubtypeInterpreters().get(undyed.getItem());
		Map<Item, Integer> expectedTints = Arrays.stream(DyeColor.values())
				.collect(Collectors.toMap(DyeItem::byColor, SleepingUpgradeRecipeDisplaySpecTest::tint));
		ItemStack redDye = new ItemStack(Items.RED_DYE);

		GroupedCraftingRecipe display = spec.getUsagesFor(undyed).get(0);
		Map<Item, Integer> displayedTints = display.getVariants().stream()
				.collect(Collectors.toMap(row -> row.displayedInputs().get(0).getItem(), row -> SleepingUpgradeItem.getColor(row.result())));
		ItemStack redResult = display.findResultForDisplayedInput(redDye).orElseThrow();
		GroupedCraftingRecipe focusedRecipe = spec.getRecipesFor(redResult).get(0);

		assertTrue(DyeRecipesMaker.canShowDyeUsagesFor(undyed));
		assertFalse(DyeRecipesMaker.canShowDyeRecipesFor(undyed));
		assertNull(subtype.getComparableData(undyed));
		assertEquals(expectedTints, displayedTints);
		assertTrue(display.getVariants().stream().allMatch(row -> row.result().is(ModItems.SLEEPING_UPGRADE.get())));
		assertEquals(2, display.getInputSlots().size());
		assertTrue(ItemStack.matches(undyed, display.getInputSlots().get(0).get(0)));
		assertEquals(tint(DyeColor.RED), SleepingUpgradeItem.getColor(redResult));
		assertTrue(DyeRecipesMaker.canShowDyeRecipesFor(redResult));
		assertFalse(DyeRecipesMaker.canShowDyeUsagesFor(redResult));
		assertNotNull(subtype.getComparableData(redResult));
		assertTrue(ItemStack.matches(redDye, focusedRecipe.getInputSlots().get(1).get(0)));
	}

	@Test
	void registerDyeRecipesOmitsSleepingUpgradeWhenDyeRecipeIsNotLoaded() {
		IRecipeViewerDisplayCatalog catalog = new RecipeViewerDisplayCatalog();
		try (MockedStatic<ClientRecipeHelper> recipes = mockStatic(ClientRecipeHelper.class)) {
			recipes.when(() -> ClientRecipeHelper.getRecipe(SophisticatedBackpacks.getRL("sleeping_upgrade_dye"))).thenReturn(Optional.empty());

			BackpackRecipeViewerDisplays.registerDyeRecipes(catalog, stack -> Optional.empty());

			assertFalse(catalog.getGroupedCraftingSpecs().stream()
					.anyMatch(spec -> spec.id().equals(SophisticatedBackpacks.getRL("single_color_sleeping_upgrade"))));
		}
	}

	private static IRecipeViewerDisplayCatalog createCatalog() {
		IRecipeViewerDisplayCatalog catalog = new RecipeViewerDisplayCatalog();
		try (MockedStatic<ClientRecipeHelper> client = mockStatic(ClientRecipeHelper.class)) {
			ResourceLocation dyeId = SophisticatedBackpacks.getRL("sleeping_upgrade_dye");
			client.when(() -> ClientRecipeHelper.getRecipe(dyeId)).thenReturn(Optional.of(new SleepingUpgradeDyeRecipe(dyeId, CraftingBookCategory.MISC)));
			client.when(() -> ClientRecipeHelper.transformAllRecipesOfTypeIntoMultiple(eq(RecipeType.CRAFTING), eq(SleepingUpgradeRecipe.class), any()))
					.thenAnswer(invocation -> {
						Function<SleepingUpgradeRecipe, List<CraftingDisplaySpec>> transform = invocation.getArgument(2);
						return transform.apply(recipe);
					});
			client.when(() -> ClientRecipeHelper.assemble(any(), any())).thenAnswer(invocation -> {
				Recipe<Container> craftingRecipe = invocation.getArgument(0);
				return craftingRecipe.assemble(invocation.getArgument(1), RegistryAccess.EMPTY);
			});
			BackpackRecipeViewerDisplays.register(catalog, stack -> Optional.empty());
		}
		return catalog;
	}

	private static long distinctWoolCount(CraftingDisplayVariant row) {
		return row.inputs().subList(0, 3).stream().map(ItemStack::getItem).distinct().count();
	}

	private static Item wool(DyeColor color) {
		return BuiltInRegistries.ITEM.get(new ResourceLocation("minecraft", color.getName() + "_wool"));
	}

	private static int tint(DyeColor color) {
		return ColorHelper.getColor(color.getTextureDiffuseColors()) & 0xFFFFFF;
	}
}

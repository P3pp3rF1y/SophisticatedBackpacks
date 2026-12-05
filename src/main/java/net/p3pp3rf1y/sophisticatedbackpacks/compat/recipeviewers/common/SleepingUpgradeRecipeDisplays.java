package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.core.NonNullList;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.Ingredient;
import net.minecraft.world.item.crafting.Recipe;
import net.minecraft.world.item.crafting.RecipeType;
import net.minecraft.world.item.crafting.ShapelessRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.CompatModIds;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CorrelatedCraftingFocusBehavior;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplaySpec;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.CraftingDisplayVariant;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;
import java.util.Set;
import java.util.stream.Collectors;

final class SleepingUpgradeRecipeDisplays {
	private static final ResourceLocation WOOL_RECIPE_ID = SophisticatedBackpacks.getRL("sleeping_upgrade");
	private static final ResourceLocation MIXED_WOOL_DISPLAY_ID = SophisticatedBackpacks.getRL("sleeping_upgrade_mixed_wool");
	private static final ResourceLocation COMFORTS_DISPLAY_ID = SophisticatedBackpacks.getRL("sleeping_upgrade_from_comforts");

	private SleepingUpgradeRecipeDisplays() {
	}

	static List<CraftingDisplaySpec> getWoolRecipes() {
		return ClientRecipeHelper.transformAllRecipesOfTypeIntoMultiple(RecipeType.CRAFTING, SleepingUpgradeRecipe.class,
				SleepingUpgradeRecipeDisplays::createDisplays);
	}

	static boolean isComfortsSleepingBag(ItemStack stack) {
		ResourceLocation id = BuiltInRegistries.ITEM.getKey(stack.getItem());
		return id.getNamespace().equals(CompatModIds.COMFORTS) && id.getPath().startsWith("sleeping_bag_");
	}

	static Optional<CraftingDisplaySpec> getComfortsRecipe() {
		List<CraftingDisplayVariant> variants = new ArrayList<>();
		for (DyeColor color : DyeColor.values()) {
			ResourceLocation recipeId = SophisticatedBackpacks.getRL("compat/comforts/sleeping_upgrade_" + color.getName());
			ClientRecipeHelper.getRecipe(recipeId).flatMap(holder -> createComfortsVariant(holder, color)).ifPresent(variants::add);
		}
		if (variants.isEmpty()) {
			return Optional.empty();
		}
		Set<ResourceLocation> replacedIds = variants.stream().map(variant -> variant.recipeId().orElseThrow()).collect(Collectors.toSet());
		NonNullList<Ingredient> ingredients = NonNullList.of(Ingredient.EMPTY, Ingredient.of(ModItems.UPGRADE_BASE.get()),
				Ingredient.of(variants.stream().map(variant -> variant.inputs().get(1))));
		return Optional.of(new CraftingDisplaySpec(COMFORTS_DISPLAY_ID, true, 2, 1, ingredients, variants, variants, replacedIds,
				CorrelatedCraftingFocusBehavior.INSTANCE));
	}

	private static Optional<CraftingDisplayVariant> createComfortsVariant(Recipe<?> candidate, DyeColor color) {
		if (!(candidate instanceof ShapelessRecipe recipe) || recipe.getIngredients().size() != 2) {
			return Optional.empty();
		}
		ItemStack[] first = recipe.getIngredients().get(0).getItems();
		ItemStack[] second = recipe.getIngredients().get(1).getItems();
		if (first.length != 1 || second.length != 1) {
			return Optional.empty();
		}
		ItemStack base = first[0].is(ModItems.UPGRADE_BASE.get()) ? first[0] : second[0];
		ItemStack bag = base == first[0] ? second[0] : first[0];
		ResourceLocation bagId = new ResourceLocation(CompatModIds.COMFORTS, "sleeping_bag_" + color.getName());
		if (!base.is(ModItems.UPGRADE_BASE.get()) || !bagId.equals(BuiltInRegistries.ITEM.getKey(bag.getItem()))) {
			return Optional.empty();
		}
		List<ItemStack> inputs = List.of(base, bag);
		ItemStack result = ClientRecipeHelper.assemble(recipe, craftingInput(2, 1, inputs));
		if (!result.is(ModItems.SLEEPING_UPGRADE.get()) || SleepingUpgradeItem.getCustomColor(result).isEmpty()) {
			return Optional.empty();
		}
		return Optional.of(new CraftingDisplayVariant(inputs, List.of(result), Optional.of(recipe.getId())));
	}

	private static List<CraftingDisplaySpec> createDisplays(SleepingUpgradeRecipe recipe) {
		if (!recipe.getId().equals(WOOL_RECIPE_ID) || recipe.getWidth() != 3 || recipe.getHeight() != 2) {
			return List.of();
		}

		DyeColor[] colors = DyeColor.values();
		List<CraftingDisplayVariant> matching = new ArrayList<>();
		List<CraftingDisplayVariant> mixed = new ArrayList<>();
		for (int i = 0; i < colors.length; i++) {
			DyeColor color = colors[i];
			DyeColor other = colors[(i + 5) % colors.length];
			DyeColor third = i % 2 == 0 ? color : colors[(i + 10) % colors.length];
			addVariant(recipe, matching, color, color, color, true);
			addVariant(recipe, mixed, color, other, third, false);
		}
		if (matching.isEmpty() || mixed.isEmpty()) {
			return List.of();
		}

		return List.of(
				new CraftingDisplaySpec(WOOL_RECIPE_ID, false, 3, 2, recipe.getIngredients(), matching, matching, Set.of(WOOL_RECIPE_ID),
						CorrelatedCraftingFocusBehavior.INSTANCE),
				new CraftingDisplaySpec(MIXED_WOOL_DISPLAY_ID, false, 3, 2, recipe.getIngredients(), mixed, mixed, Set.of(WOOL_RECIPE_ID),
						CorrelatedCraftingFocusBehavior.INSTANCE));
	}

	private static void addVariant(SleepingUpgradeRecipe recipe, List<CraftingDisplayVariant> variants, DyeColor first, DyeColor second, DyeColor third,
			boolean hasDye) {
		List<ItemStack> inputs = List.of(wool(first), wool(second), wool(third), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY);
		for (int slot = 0; slot < inputs.size(); slot++) {
			if (!recipe.getIngredients().get(slot).test(inputs.get(slot))) {
				return;
			}
		}
		ItemStack result = ClientRecipeHelper.assemble(recipe, craftingInput(3, 2, inputs));
		if (result.is(ModItems.SLEEPING_UPGRADE.get()) && SleepingUpgradeItem.getCustomColor(result).isPresent() == hasDye) {
			variants.add(new CraftingDisplayVariant(inputs, List.of(result)));
		}
	}

	private static ItemStack wool(DyeColor color) {
		return new ItemStack(BuiltInRegistries.ITEM.get(new ResourceLocation("minecraft", color.getName() + "_wool")));
	}

	static CraftingContainer craftingInput(int width, int height, List<ItemStack> inputs) {
		CraftingContainer input = BackpackTierUpgradeRecipesMaker.createCraftingInventory(width, height);
		for (int slot = 0; slot < inputs.size(); slot++) {
			input.setItem(slot, inputs.get(slot));
		}
		return input;
	}
}

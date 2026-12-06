package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.core.Holder;
import net.minecraft.core.NonNullList;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.Identifier;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.item.crafting.Ingredient;
import net.minecraft.world.item.crafting.RecipeHolder;
import net.minecraft.world.item.crafting.RecipeType;
import net.minecraft.world.item.crafting.ShapedRecipe;
import net.minecraft.world.item.crafting.ShapelessRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.compat.CompatModIds;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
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
	private static final Identifier WOOL_RECIPE_ID = SophisticatedBackpacks.getIdentifier("sleeping_upgrade");
	private static final Identifier MIXED_WOOL_DISPLAY_ID = SophisticatedBackpacks.getIdentifier("sleeping_upgrade_mixed_wool");
	private static final Identifier COMFORTS_DISPLAY_ID = SophisticatedBackpacks.getIdentifier("sleeping_upgrade_from_comforts");

	private SleepingUpgradeRecipeDisplays() {
	}

	static List<CraftingDisplaySpec> getWoolRecipes() {
		return ClientRecipeHelper.transformAllRecipeHoldersOfTypeIntoMultiple(RecipeType.CRAFTING, SleepingUpgradeRecipe.class,
				SleepingUpgradeRecipeDisplays::createDisplays);
	}

	static boolean isComfortsSleepingBag(ItemStack stack) {
		Identifier id = BuiltInRegistries.ITEM.getKey(stack.getItem());
		return id.getNamespace().equals(CompatModIds.COMFORTS) && id.getPath().startsWith("sleeping_bag_");
	}

	static Optional<CraftingDisplaySpec> getComfortsRecipe() {
		List<CraftingDisplayVariant> variants = new ArrayList<>();
		for (DyeColor color : DyeColor.values()) {
			Identifier recipeId = SophisticatedBackpacks.getIdentifier("compat/comforts/sleeping_upgrade_" + color.getName());
			ClientRecipeHelper.getRecipe(recipeId).flatMap(holder -> createComfortsVariant(holder, color)).ifPresent(variants::add);
		}
		if (variants.isEmpty()) {
			return Optional.empty();
		}
		Set<Identifier> replacedIds = variants.stream().map(variant -> variant.recipeId().orElseThrow()).collect(Collectors.toSet());
		NonNullList<Ingredient> ingredients = NonNullList.of(ClientRecipeHelper.emptyDisplayIngredient(), Ingredient.of(ModItems.UPGRADE_BASE.get()),
				Ingredient.of(variants.stream().map(variant -> variant.inputs().get(1).getItem())));
		return Optional.of(new CraftingDisplaySpec(COMFORTS_DISPLAY_ID, true, 2, 1, ingredients, variants, variants, replacedIds,
				CorrelatedCraftingFocusBehavior.INSTANCE));
	}

	private static Optional<CraftingDisplayVariant> createComfortsVariant(RecipeHolder<?> holder, DyeColor color) {
		if (!(holder.value() instanceof ShapelessRecipe recipe) || recipe.placementInfo().ingredients().size() != 2) {
			return Optional.empty();
		}
		List<Ingredient> ingredients = recipe.placementInfo().ingredients();
		List<Holder<Item>> first = ingredients.get(0).items().toList();
		List<Holder<Item>> second = ingredients.get(1).items().toList();
		if (first.size() != 1 || second.size() != 1) {
			return Optional.empty();
		}
		ItemStack firstStack = new ItemStack(first.getFirst());
		ItemStack secondStack = new ItemStack(second.getFirst());
		ItemStack base = firstStack.is(ModItems.UPGRADE_BASE.get()) ? firstStack : secondStack;
		ItemStack bag = base == firstStack ? secondStack : firstStack;
		Identifier bagId = Identifier.fromNamespaceAndPath(CompatModIds.COMFORTS, "sleeping_bag_" + color.getName());
		if (!base.is(ModItems.UPGRADE_BASE.get()) || !bagId.equals(BuiltInRegistries.ITEM.getKey(bag.getItem()))) {
			return Optional.empty();
		}
		List<ItemStack> inputs = List.of(base, bag);
		ItemStack result = ClientRecipeHelper.assemble(recipe, CraftingInput.of(2, 1, inputs));
		if (!result.is(ModItems.SLEEPING_UPGRADE.get()) || !result.has(ModDataComponents.SLEEPING_BAG_COLOR)) {
			return Optional.empty();
		}
		return Optional.of(new CraftingDisplayVariant(inputs, List.of(result), Optional.of(holder.id().identifier())));
	}

	private static List<CraftingDisplaySpec> createDisplays(RecipeHolder<SleepingUpgradeRecipe> holder) {
		SleepingUpgradeRecipe recipe = holder.value();
		ShapedRecipe shaped = recipe.getCompose();
		if (!holder.id().identifier().equals(WOOL_RECIPE_ID) || shaped.getWidth() != 3 || shaped.getHeight() != 2) {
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

		NonNullList<Ingredient> ingredients = NonNullList.createWithCapacity(shaped.getIngredients().size());
		shaped.getIngredients().forEach(ingredient -> ingredients.add(ingredient.orElseGet(ClientRecipeHelper::emptyDisplayIngredient)));
		return List.of(
				new CraftingDisplaySpec(WOOL_RECIPE_ID, false, 3, 2, ingredients, matching, matching, Set.of(WOOL_RECIPE_ID),
						CorrelatedCraftingFocusBehavior.INSTANCE),
				new CraftingDisplaySpec(MIXED_WOOL_DISPLAY_ID, false, 3, 2, ingredients, mixed, mixed, Set.of(WOOL_RECIPE_ID),
						CorrelatedCraftingFocusBehavior.INSTANCE));
	}

	private static void addVariant(SleepingUpgradeRecipe recipe, List<CraftingDisplayVariant> variants, DyeColor first, DyeColor second, DyeColor third,
			boolean hasDye) {
		List<ItemStack> inputs = List.of(wool(first), wool(second), wool(third), ItemStack.EMPTY, new ItemStack(ModItems.UPGRADE_BASE.get()), ItemStack.EMPTY);
		List<Optional<Ingredient>> ingredients = recipe.getCompose().getIngredients();
		for (int slot = 0; slot < inputs.size(); slot++) {
			ItemStack input = inputs.get(slot);
			if (!ingredients.get(slot).map(ingredient -> ingredient.test(input)).orElseGet(input::isEmpty)) {
				return;
			}
		}
		ItemStack result = ClientRecipeHelper.assemble(recipe, CraftingInput.of(3, 2, inputs));
		if (result.is(ModItems.SLEEPING_UPGRADE.get()) && result.has(ModDataComponents.SLEEPING_BAG_COLOR) == hasDye) {
			variants.add(new CraftingDisplayVariant(inputs, List.of(result)));
		}
	}

	private static ItemStack wool(DyeColor color) {
		return new ItemStack(BuiltInRegistries.ITEM.getValue(Identifier.withDefaultNamespace(color.getName() + "_wool")));
	}
}

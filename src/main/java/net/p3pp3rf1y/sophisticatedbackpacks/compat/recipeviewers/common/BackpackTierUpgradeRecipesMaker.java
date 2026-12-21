package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.core.NonNullList;
import net.minecraft.resources.Identifier;
import net.minecraft.util.CommonColors;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.inventory.TransientCraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.ItemStackTemplate;
import net.minecraft.world.item.crafting.*;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.RecipeViewerRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;

import java.util.ArrayList;
import java.util.Collection;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;

public class BackpackTierUpgradeRecipesMaker {
	private BackpackTierUpgradeRecipesMaker() {
	}

	public static <T extends PropertyBasedSubtypeInterpreter> List<BackpackTierUpgradeDisplayRecipe> getGroupedShapedCraftingRecipes(
			Function<ItemStack, Optional<T>> subtypeInterpreterGetter) {
		return ClientRecipeHelper.transformAllRecipeHoldersOfTypeIntoMultiple(RecipeType.CRAFTING, BackpackUpgradeRecipe.class, recipeHolder -> {
			BackpackTierUpgradeDisplayRecipe displayRecipe = createDisplayRecipe(recipeHolder, subtypeInterpreterGetter);
			return List.of(displayRecipe);
		});
	}

	private static <T extends CraftingRecipe, U extends PropertyBasedSubtypeInterpreter> BackpackTierUpgradeDisplayRecipe createDisplayRecipe(
			RecipeHolder<T> recipeHolder, Function<ItemStack, Optional<U>> getSubtypeInterpreter) {
		T recipe = recipeHolder.value();
		CraftingContainer craftingInventory = createCraftingInventory();
		List<Optional<Ingredient>> recipeIngredients = new ArrayList<>(RecipeViewerRecipeHelper.getIngredients(recipe));
		int backpackIngredientIndex = findBackpackIngredientIndex(recipeIngredients);
		NonNullList<Ingredient> ingredientsCopy = copyIngredients(recipeIngredients);
		Map<String, BackpackTierUpgradeVariantPair> variantPairs = new LinkedHashMap<>();
		for (ItemStack backpackItem : getBackpackItems(recipe)) {
			populateCraftingInventory(recipeIngredients, craftingInventory, backpackIngredientIndex, backpackItem);
			ItemStack result = ClientRecipeHelper.assemble(recipe, craftingInventory.asCraftInput());
			BackpackTierUpgradeVariantPair pair = new BackpackTierUpgradeVariantPair(backpackItem.copy(), result.copy());
			variantPairs.putIfAbsent(getPairKey(pair, getSubtypeInterpreter), pair);
		}
		Identifier id = recipeHolder.id().identifier().withPath(path -> "backpack_tier_upgrade_grouped/" + path);
		int width = RecipeViewerRecipeHelper.getShapedRecipe(recipe).map(ShapedRecipe::getWidth).orElse(0);
		int height = RecipeViewerRecipeHelper.getShapedRecipe(recipe).map(ShapedRecipe::getHeight).orElse(0);
		List<Optional<Ingredient>> shapedIngredients = ingredientsCopy.stream().map(Optional::of).toList();
		RecipeHolder<CraftingRecipe> displayRecipeHolder = new RecipeHolder<>(recipeHolder.id(),
				new ShapedRecipe(new Recipe.CommonInfo(true), new CraftingRecipe.CraftingBookInfo(CraftingBookCategory.MISC, ""),
						new ShapedRecipePattern(width, height, shapedIngredients, Optional.empty()),
						ItemStackTemplate.fromNonEmptyStack(ClientRecipeHelper.getResultItem(recipe))));
		return new BackpackTierUpgradeDisplayRecipe(id, displayRecipeHolder, width, height, ingredientsCopy, backpackIngredientIndex,
				List.copyOf(variantPairs.values()));
	}

	private static CraftingContainer createCraftingInventory() {
		return new TransientCraftingContainer(new AbstractContainerMenu(null, -1) {
			@Override
			public ItemStack quickMoveStack(Player player, int index) {
				return ItemStack.EMPTY;
			}

			public boolean stillValid(Player playerIn) {
				return false;
			}
		}, 3, 3);
	}

	private static NonNullList<Ingredient> copyIngredients(Collection<Optional<Ingredient>> ingredients) {
		NonNullList<Ingredient> ingredientsCopy = NonNullList.createWithCapacity(ingredients.size());
		ingredients.forEach(ingredient -> ingredientsCopy.add(ingredient.orElseGet(ClientRecipeHelper::emptyDisplayIngredient)));
		return ingredientsCopy;
	}

	private static int findBackpackIngredientIndex(List<Optional<Ingredient>> ingredients) {
		for (int i = 0; i < ingredients.size(); i++) {
			for (ItemStack ingredientItem : getIngredientItems(ingredients.get(i))) {
				if (ingredientItem.getItem() instanceof BackpackItem) {
					return i;
				}
			}
		}
		throw new IllegalStateException("Backpack tier upgrade recipe missing backpack ingredient");
	}

	private static void populateCraftingInventory(List<Optional<Ingredient>> ingredients, CraftingContainer craftingInventory, int backpackIngredientIndex,
			ItemStack backpackItem) {
		for (int i = 0; i < ingredients.size(); i++) {
			if (i == backpackIngredientIndex) {
				craftingInventory.setItem(i, backpackItem.copy());
				continue;
			}
			List<ItemStack> ingredientItems = getIngredientItems(ingredients.get(i));
			craftingInventory.setItem(i, ingredientItems.isEmpty() ? ItemStack.EMPTY : ingredientItems.getFirst());
		}
	}

	private static <U extends PropertyBasedSubtypeInterpreter> String getPairKey(BackpackTierUpgradeVariantPair pair,
			Function<ItemStack, Optional<U>> getSubtypeInterpreter) {
		return getSubtypeInterpreter.apply(pair.source()).map(interpreter -> interpreter.getRegistrySanitizedItemString(pair.source()))
				.orElse(pair.source().toString()) + "->"
				+ getSubtypeInterpreter.apply(pair.result()).map(interpreter -> interpreter.getRegistrySanitizedItemString(pair.result()))
						.orElse(pair.result().toString());
	}

	private static List<ItemStack> getBackpackItems(CraftingRecipe recipe) {
		NonNullList<ItemStack> backpackItems = NonNullList.create();
		for (Optional<Ingredient> ingredient : RecipeViewerRecipeHelper.getIngredients(recipe)) {
			for (ItemStack ingredientItem : getIngredientItems(ingredient)) {
				Item item = ingredientItem.getItem();
				if (item instanceof BackpackItem) {
					addRecipeViewerVariants(backpackItems, item);
				}
			}
		}

		return backpackItems;
	}

	private static void addRecipeViewerVariants(List<ItemStack> backpackItems, Item item) {
		backpackItems.add(new ItemStack(item));
		for (DyeColor color : DyeColor.values()) {
			ItemStack stack = new ItemStack(item);
			int tint = CommonColors.TEXTURE_TINT_COLORS.pick(color);
			BackpackItem.setColors(stack, tint, tint);
			backpackItems.add(stack);
		}
	}

	private static List<ItemStack> getIngredientItems(Optional<Ingredient> ingredient) {
		return ingredient.map(value -> value.items().map(ItemStack::new).toList()).orElse(List.of());
	}
}

package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.core.NonNullList;
import net.minecraft.resources.ResourceLocation;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.CraftingContainer;
import net.minecraft.world.inventory.TransientCraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.*;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.subtypes.PropertyBasedSubtypeInterpreter;

import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Optional;
import java.util.function.Function;

@SuppressWarnings("PMD.UnnecessaryImport")
public class BackpackTierUpgradeRecipesMaker {
	private BackpackTierUpgradeRecipesMaker() {
	}

	public static <T extends PropertyBasedSubtypeInterpreter> List<BackpackTierUpgradeDisplayRecipe> getGroupedShapedCraftingRecipes(
			Function<ItemStack, Optional<T>> subtypeInterpreterGetter) {
		return ClientRecipeHelper.transformAllRecipesOfTypeIntoMultiple(RecipeType.CRAFTING, BackpackUpgradeRecipe.class, recipe -> {
			BackpackTierUpgradeDisplayRecipe displayRecipe = createDisplayRecipe(recipe, subtypeInterpreterGetter);
			return List.of(displayRecipe);
		});
	}

	private static <T extends CraftingRecipe, U extends PropertyBasedSubtypeInterpreter> BackpackTierUpgradeDisplayRecipe createDisplayRecipe(T recipe,
			Function<ItemStack, Optional<U>> getSubtypeInterpreter) {
		CraftingContainer craftingInventory = createCraftingInventory(3, 3);
		int backpackIngredientIndex = findBackpackIngredientIndex(recipe.getIngredients());
		NonNullList<Ingredient> ingredientsCopy = copyIngredients(recipe.getIngredients());
		Map<String, BackpackTierUpgradeVariantPair> variantPairs = new LinkedHashMap<>();
		for (ItemStack backpackItem : getBackpackItems(recipe)) {
			populateCraftingInventory(recipe.getIngredients(), craftingInventory, backpackIngredientIndex, backpackItem);
			ItemStack result = ClientRecipeHelper.assemble(recipe, craftingInventory);
			BackpackTierUpgradeVariantPair pair = new BackpackTierUpgradeVariantPair(backpackItem.copy(), result.copy());
			variantPairs.putIfAbsent(getPairKey(pair, getSubtypeInterpreter), pair);
		}
		ResourceLocation id = recipe.getId().withPath(path -> "backpack_tier_upgrade_grouped/" + path);
		int width = recipe instanceof ShapedRecipe shapedRecipe ? shapedRecipe.getWidth() : 0;
		int height = recipe instanceof ShapedRecipe shapedRecipe ? shapedRecipe.getHeight() : 0;
		CraftingRecipe displayRecipe = new ShapedRecipe(recipe.getId(), "", CraftingBookCategory.MISC, width, height, ingredientsCopy,
				ClientRecipeHelper.getResultItem(recipe));
		return new BackpackTierUpgradeDisplayRecipe(id, displayRecipe, width, height, ingredientsCopy, backpackIngredientIndex,
				List.copyOf(variantPairs.values()));
	}

	static CraftingContainer createCraftingInventory(int width, int height) {
		return new TransientCraftingContainer(new AbstractContainerMenu(null, -1) {
			@Override
			public ItemStack quickMoveStack(Player player, int index) {
				return ItemStack.EMPTY;
			}

			public boolean stillValid(Player playerIn) {
				return false;
			}
		}, width, height);
	}

	private static NonNullList<Ingredient> copyIngredients(NonNullList<Ingredient> ingredients) {
		NonNullList<Ingredient> ingredientsCopy = NonNullList.createWithCapacity(ingredients.size());
		ingredientsCopy.addAll(ingredients);
		return ingredientsCopy;
	}

	private static int findBackpackIngredientIndex(NonNullList<Ingredient> ingredients) {
		for (int i = 0; i < ingredients.size(); i++) {
			for (ItemStack ingredientItem : ingredients.get(i).getItems()) {
				if (ingredientItem.getItem() instanceof BackpackItem) {
					return i;
				}
			}
		}
		throw new IllegalStateException("Backpack tier upgrade recipe missing backpack ingredient");
	}

	private static void populateCraftingInventory(NonNullList<Ingredient> ingredients, CraftingContainer craftingInventory, int backpackIngredientIndex,
			ItemStack backpackItem) {
		for (int i = 0; i < ingredients.size(); i++) {
			if (i == backpackIngredientIndex) {
				craftingInventory.setItem(i, backpackItem.copy());
				continue;
			}
			Ingredient ingredient = ingredients.get(i);
			ItemStack[] ingredientItems = ingredient.getItems();
			craftingInventory.setItem(i, ingredient.isEmpty() ? ItemStack.EMPTY : ingredientItems[0]);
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
		for (Ingredient ingredient : recipe.getIngredients()) {
			ItemStack[] ingredientItems = ingredient.getItems();

			for (ItemStack ingredientItem : ingredientItems) {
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
			int colorValue = net.p3pp3rf1y.sophisticatedcore.util.ColorHelper.getColor(color.getTextureDiffuseColors());
			BackpackItem.setColors(stack, colorValue, colorValue);
			backpackItems.add(stack);
		}
		ItemStack stack = new ItemStack(item);
		BackpackItem.setColors(stack, net.p3pp3rf1y.sophisticatedcore.util.ColorHelper.getColor(DyeColor.YELLOW.getTextureDiffuseColors()),
				net.p3pp3rf1y.sophisticatedcore.util.ColorHelper.getColor(DyeColor.LIME.getTextureDiffuseColors()));
		backpackItems.add(stack);
	}
}

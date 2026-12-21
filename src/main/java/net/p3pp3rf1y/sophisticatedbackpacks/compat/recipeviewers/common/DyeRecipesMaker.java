package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.Identifier;
import net.minecraft.util.CommonColors;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.Item;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.ItemStackTemplate;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.*;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeDyeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.DyeVariantPair;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.SingleColorDyeRecipeSpec;
import net.p3pp3rf1y.sophisticatedcore.init.ModCoreDataComponents;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;

import java.util.ArrayList;
import java.util.List;
import java.util.Optional;

public class DyeRecipesMaker {
	private DyeRecipesMaker() {
	}

	public static List<RecipeHolder<CraftingRecipe>> getMultipleColorsRecipes() {
		List<RecipeHolder<CraftingRecipe>> recipes = new ArrayList<>();
		addMultipleColorsRecipe(recipes);

		return recipes;
	}

	public static List<SingleColorDyeRecipeSpec> getSingleColorRecipeSpecs() {
		List<SingleColorDyeRecipeSpec> recipes = new ArrayList<>();
		for (Item backpackItem : getBackpackItems()) {
			List<DyeVariantPair> variants = new ArrayList<>();
			for (DyeColor color : DyeColor.values()) {
				ItemStack backpackOutput = new ItemStack(backpackItem);
				int tint = CommonColors.TEXTURE_TINT_COLORS.pick(color);
				BackpackWrapper.fromStack(backpackOutput).setColors(tint, tint);
				variants.add(new DyeVariantPair(new ItemStack(dyeItem(color)), backpackOutput));
			}
			Identifier id = Identifier.fromNamespaceAndPath(SophisticatedBackpacks.MOD_ID,
					"single_color_" + BuiltInRegistries.ITEM.getKey(backpackItem).getPath());
			recipes.add(new SingleColorDyeRecipeSpec(id, List.of(new ItemStack(backpackItem)), variants));
		}
		return recipes;
	}

	private static void addMultipleColorsRecipe(List<RecipeHolder<CraftingRecipe>> recipes) {
		for (Item backpackItem : getBackpackItems()) {
			List<Optional<Ingredient>> ingredients = new ArrayList<>();
			ingredients.add(Optional.of(Ingredient.of(dyeItem(DyeColor.YELLOW))));
			ingredients.add(Optional.of(Ingredient.of(backpackItem)));
			ingredients.add(Optional.empty());
			ingredients.add(Optional.of(Ingredient.of(dyeItem(DyeColor.LIME))));
			ingredients.add(Optional.of(Ingredient.of(dyeItem(DyeColor.BLUE))));
			ingredients.add(Optional.of(Ingredient.of(dyeItem(DyeColor.BLACK))));

			ItemStack backpackOutput = new ItemStack(backpackItem);
			int clothColor = ColorHelper.calculateColor(BackpackWrapper.DEFAULT_MAIN_COLOR, BackpackWrapper.DEFAULT_MAIN_COLOR,
					List.of(DyeColor.YELLOW, DyeColor.LIME));
			int trimColor = ColorHelper.calculateColor(BackpackWrapper.DEFAULT_ACCENT_COLOR, BackpackWrapper.DEFAULT_ACCENT_COLOR,
					List.of(DyeColor.BLUE, DyeColor.BLACK));

			BackpackWrapper.fromStack(backpackOutput).setColors(clothColor, trimColor);

			ShapedRecipePattern pattern = new ShapedRecipePattern(3, 2, ingredients, Optional.empty());
			Identifier id = Identifier.fromNamespaceAndPath(SophisticatedBackpacks.MOD_ID,
					"multiple_colors_" + BuiltInRegistries.ITEM.getKey(backpackItem).getPath());
			recipes.add(new RecipeHolder<>(ClientRecipeHelper.recipeKey(id), new ShapedRecipe(new Recipe.CommonInfo(true),
					new CraftingRecipe.CraftingBookInfo(CraftingBookCategory.MISC, ""), pattern, ItemStackTemplate.fromNonEmptyStack(backpackOutput))));
		}
	}

	public static SingleColorDyeRecipeSpec getSleepingUpgradeDyeRecipeSpec() {
		SleepingUpgradeDyeRecipe recipe = new SleepingUpgradeDyeRecipe();
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		List<DyeVariantPair> variants = new ArrayList<>();
		for (DyeColor color : DyeColor.values()) {
			ItemStack dye = new ItemStack(dyeItem(color));
			ItemStack result = recipe.assemble(CraftingInput.of(2, 1, List.of(upgrade, dye)));
			variants.add(new DyeVariantPair(dye, result));
		}
		return new SingleColorDyeRecipeSpec(SophisticatedBackpacks.getIdentifier("single_color_sleeping_upgrade"), List.of(upgrade), variants);
	}

	public static boolean canShowDyeUsagesFor(ItemStack stack) {
		if (stack.is(ModItems.SLEEPING_UPGRADE.get())) {
			return !stack.has(ModDataComponents.SLEEPING_BAG_COLOR) && !stack.has(ModDataComponents.SLEEPING_BAG_DEPLOYMENT);
		}
		return stack.getItem() instanceof BackpackItem && !stack.has(ModCoreDataComponents.MAIN_COLOR) && !stack.has(ModCoreDataComponents.ACCENT_COLOR)
				&& !stack.has(ModCoreDataComponents.RENDER_DATA);
	}

	public static boolean canShowDyeRecipesFor(ItemStack stack) {
		if (stack.is(ModItems.SLEEPING_UPGRADE.get())) {
			return stack.has(ModDataComponents.SLEEPING_BAG_COLOR) && !stack.has(ModDataComponents.SLEEPING_BAG_DEPLOYMENT);
		}
		if (!stack.is(ModItems.BACKPACK.get()) || !stack.has(ModCoreDataComponents.MAIN_COLOR) || !stack.has(ModCoreDataComponents.ACCENT_COLOR)) {
			return false;
		}
		int mainColor = stack.get(ModCoreDataComponents.MAIN_COLOR);
		int accentColor = stack.get(ModCoreDataComponents.ACCENT_COLOR);
		if (mainColor != accentColor) {
			return false;
		}
		for (DyeColor dyeColor : DyeColor.values()) {
			if (CommonColors.TEXTURE_TINT_COLORS.pick(dyeColor) == mainColor) {
				return true;
			}
		}
		return false;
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

	private static List<Item> getBackpackItems() {
		return List.of(ModItems.BACKPACK.get(), ModItems.COPPER_BACKPACK.get(), ModItems.IRON_BACKPACK.get(), ModItems.GOLD_BACKPACK.get(),
				ModItems.DIAMOND_BACKPACK.get(), ModItems.NETHERITE_BACKPACK.get());
	}
}

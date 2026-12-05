package net.p3pp3rf1y.sophisticatedbackpacks.compat.recipeviewers.common;

import net.minecraft.tags.ItemTags;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.BackpackUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.crafting.SleepingUpgradeRecipe;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.ClientRecipeHelper;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.IRecipeViewerDisplayCatalog;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.IRecipeViewerDisplayContext;
import net.p3pp3rf1y.sophisticatedcore.compat.recipeviewers.common.SingleColorDyeRecipeSpec;

public class BackpackRecipeViewerDisplays {
	public static boolean isSleepingUpgradeCraftingFocus(ItemStack stack) {
		return stack.is(ItemTags.WOOL) || stack.is(ModItems.UPGRADE_BASE.get()) || stack.is(ModItems.SLEEPING_UPGRADE.get())
				|| SleepingUpgradeRecipeDisplays.isComfortsSleepingBag(stack);
	}

	private BackpackRecipeViewerDisplays() {
	}

	public static void register(IRecipeViewerDisplayCatalog catalog, IRecipeViewerDisplayContext context) {
		registerDyeRecipes(catalog, context);
		catalog.addCraftingSpecExtensionRecipeClass(BackpackUpgradeRecipe.class);
		catalog.addCraftingSpecExtensionRecipeClass(SleepingUpgradeRecipe.class);
		SleepingUpgradeRecipeDisplays.getWoolRecipes().forEach(catalog::addCraftingSpec);
		SleepingUpgradeRecipeDisplays.getComfortsRecipe().ifPresent(catalog::addCraftingSpec);
		BackpackTierUpgradeRecipesMaker.getGroupedShapedCraftingRecipes(context::getSubtypeInterpreter).stream().map(BackpackTierUpgradeDisplayRecipe::toSpec)
				.forEach(catalog::addCraftingSpec);
		BackpackSmithingUpgradeRecipesMaker.getGroupedSmithingRecipes().stream().map(BackpackSmithingUpgradeDisplayRecipe::toSpec)
				.forEach(catalog::addSmithingSpec);
	}

	public static void registerDyeRecipes(IRecipeViewerDisplayCatalog catalog, IRecipeViewerDisplayContext context) {
		DyeRecipesMaker.getSingleColorRecipeSpecs().stream()
				.map(spec -> new SingleColorDyeRecipeSpec(spec.id(), spec.sourceStacks(), spec.variantPairs(),
						(recipeResult, focusedOutput) -> context.getSubtypeInterpreter(focusedOutput)
								.map(interpreter -> recipeResult.is(focusedOutput.getItem())
										&& interpreter.getComparableData(recipeResult).equals(interpreter.getComparableData(focusedOutput)))
								.orElse(ItemStack.isSameItemSameComponents(recipeResult, focusedOutput))))
				.forEach(catalog::addGroupedCraftingSpec);
		if (ClientRecipeHelper.getRecipe(SophisticatedBackpacks.getRL("sleeping_upgrade_dye")).isPresent()) {
			catalog.addGroupedCraftingSpec(DyeRecipesMaker.getSleepingUpgradeDyeRecipeSpec());
		}
		DyeRecipesMaker.getMultipleColorsRecipes().forEach(catalog::addCraftingRecipe);
	}

	public static boolean needsSyntheticSmithingDisplay(ItemStack stack) {
		if (!(stack.getItem() instanceof BackpackItem)) {
			return false;
		}
		return BackpackItem.getMainColor(stack) != BackpackItem.DEFAULT_MAIN_COLOR || BackpackItem.getAccentColor(stack) != BackpackItem.DEFAULT_ACCENT_COLOR;
	}
}

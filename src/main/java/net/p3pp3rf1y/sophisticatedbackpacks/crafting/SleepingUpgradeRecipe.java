package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.tags.ItemTags;
import net.minecraft.util.CommonColors;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.crafting.CraftingBookCategory;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.item.crafting.CraftingRecipe;
import net.minecraft.world.item.crafting.PlacementInfo;
import net.minecraft.world.item.crafting.RecipeSerializer;
import net.minecraft.world.item.crafting.ShapedRecipe;
import net.minecraft.world.item.crafting.display.RecipeDisplay;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.crafting.IWrapperRecipe;
import net.p3pp3rf1y.sophisticatedcore.crafting.RecipeWrapperSerializer;

import java.util.List;

public class SleepingUpgradeRecipe implements CraftingRecipe, IWrapperRecipe<ShapedRecipe> {
	public static final RecipeSerializer<SleepingUpgradeRecipe> SERIALIZER = RecipeWrapperSerializer.create(SleepingUpgradeRecipe::new,
			ShapedRecipe.SERIALIZER);
	private final ShapedRecipe compose;

	public SleepingUpgradeRecipe(ShapedRecipe compose) {
		this.compose = compose;
	}

	@Override
	public ShapedRecipe getCompose() {
		return compose;
	}

	@Override
	public boolean matches(CraftingInput input, Level level) {
		return compose.matches(input, level);
	}

	@Override
	public ItemStack assemble(CraftingInput input) {
		ItemStack result = compose.assemble(input);
		List<ItemStack> wool = input.items().stream().filter(stack -> stack.is(ItemTags.WOOL)).toList();
		if (wool.size() != 3) {
			return result;
		}

		DyeColor matchingColor = null;
		for (DyeColor color : DyeColor.values()) {
			if (wool.stream().allMatch(stack -> stack.is(color.getDyedTag()))) {
				if (matchingColor != null) {
					return result;
				}
				matchingColor = color;
			}
		}
		if (matchingColor != null) {
			SleepingUpgradeItem.setColor(result, CommonColors.TEXTURE_TINT_COLORS.pick(matchingColor));
		}
		return result;
	}

	@Override
	public RecipeSerializer<SleepingUpgradeRecipe> getSerializer() {
		return ModItems.SLEEPING_UPGRADE_RECIPE_SERIALIZER.get();
	}

	@Override
	public boolean showNotification() {
		return compose.showNotification();
	}

	@Override
	public String group() {
		return compose.group();
	}

	@Override
	public CraftingBookCategory category() {
		return compose.category();
	}

	@Override
	public PlacementInfo placementInfo() {
		return compose.placementInfo();
	}

	@Override
	public List<RecipeDisplay> display() {
		return compose.display();
	}
}

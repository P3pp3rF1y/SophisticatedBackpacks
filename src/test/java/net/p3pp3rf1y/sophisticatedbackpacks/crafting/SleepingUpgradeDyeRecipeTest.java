package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.component.DataComponentMap;
import net.minecraft.core.component.DataComponents;
import net.minecraft.server.Bootstrap;
import net.minecraft.util.CommonColors;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.CraftingInput;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModDataComponents;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagDeployment;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.*;

class SleepingUpgradeDyeRecipeTest {
	private final SleepingUpgradeDyeRecipe recipe = new SleepingUpgradeDyeRecipe();

	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
		ModItems.SLEEPING_UPGRADE.get().builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		Items.AIR.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		Items.DIRT.builtInRegistryHolder().bindComponents(DataComponentMap.EMPTY);
		Items.DYE.red().builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.DYE, DyeColor.RED).build());
		Items.DYE.blue().builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.DYE, DyeColor.BLUE).build());
		Items.DYE.white().builtInRegistryHolder().bindComponents(DataComponentMap.builder().set(DataComponents.DYE, DyeColor.WHITE).build());
	}

	@Test
	void assembleUndyedUpgradeUsesDyeNotDefaultSlateAndDoesNotMutateInput() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		upgrade.set(ModDataComponents.SLEEPING_KEY_INTERACTION, true);

		ItemStack result = assemble(upgrade, new ItemStack(Items.DYE.red()));

		assertEquals(CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.RED) & 0xFFFFFF, SleepingUpgradeItem.getColor(result));
		assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(upgrade));
		assertFalse(upgrade.has(ModDataComponents.SLEEPING_BAG_COLOR));
		assertTrue(result.getOrDefault(ModDataComponents.SLEEPING_KEY_INTERACTION, false));
		assertEquals(1, result.getCount());
	}

	@Test
	void assembleMixesExplicitColorAndAllDyesRegardlessOfGridPosition() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		SleepingUpgradeItem.setColor(upgrade, SleepingUpgradeItem.DEFAULT_COLOR);

		ItemStack result = recipe
				.assemble(CraftingInput.of(2, 2, List.of(new ItemStack(Items.DYE.red()), ItemStack.EMPTY, new ItemStack(Items.DYE.blue()), upgrade)));

		assertEquals(ColorHelper.calculateColor(SleepingUpgradeItem.DEFAULT_COLOR, -1, List.of(DyeColor.RED, DyeColor.BLUE)) & 0xFFFFFF,
				SleepingUpgradeItem.getColor(result));
		assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(upgrade));
	}

	@Test
	void assembleWhiteIsExplicitAndDifferentFromUndyedDefault() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		ItemStack dye = new ItemStack(Items.DYE.white());

		ItemStack result = assemble(upgrade, dye);

		assertEquals(CommonColors.TEXTURE_TINT_COLORS.pick(DyeColor.WHITE) & 0xFFFFFF, SleepingUpgradeItem.getColor(result));
		assertTrue(result.has(ModDataComponents.SLEEPING_BAG_COLOR));
	}

	@Test
	void assembleRejectsDeployedUpgradeAndExtraOrMissingIngredients() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		upgrade.set(ModDataComponents.SLEEPING_BAG_DEPLOYMENT,
				new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH, UUID.randomUUID()));

		ItemStack deployedResult = assemble(upgrade, new ItemStack(Items.DYE.red()));
		ItemStack noDyeResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), ItemStack.EMPTY);
		ItemStack wrongIngredientResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), new ItemStack(Items.DIRT));
		ItemStack twoUpgradesResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), new ItemStack(ModItems.SLEEPING_UPGRADE.get()));

		assertTrue(deployedResult.isEmpty());
		assertTrue(noDyeResult.isEmpty());
		assertTrue(wrongIngredientResult.isEmpty());
		assertTrue(twoUpgradesResult.isEmpty());
	}

	private ItemStack assemble(ItemStack first, ItemStack second) {
		return recipe.assemble(CraftingInput.of(2, 1, List.of(first, second)));
	}
}

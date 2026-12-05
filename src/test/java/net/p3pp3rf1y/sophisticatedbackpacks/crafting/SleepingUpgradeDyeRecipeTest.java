package net.p3pp3rf1y.sophisticatedbackpacks.crafting;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.core.NonNullList;
import net.minecraft.core.RegistryAccess;
import net.minecraft.nbt.NbtOps;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.TransientCraftingContainer;
import net.minecraft.world.item.DyeColor;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraft.world.item.crafting.CraftingBookCategory;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.SophisticatedBackpacks;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingBagDeployment;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeTestBootstrap;
import net.p3pp3rf1y.sophisticatedcore.util.ColorHelper;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.UUID;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;

class SleepingUpgradeDyeRecipeTest {
	private final SleepingUpgradeDyeRecipe recipe = new SleepingUpgradeDyeRecipe(SophisticatedBackpacks.getRL("sleeping_upgrade_dye"),
			CraftingBookCategory.MISC);

	@BeforeAll
	static void bootstrap() throws ReflectiveOperationException {
		SleepingUpgradeTestBootstrap.bootstrap();
	}

	@Test
	void assembleUndyedUpgradeUsesDyeNotDefaultSlateAndDoesNotMutateInput() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		upgrade.getOrCreateTag().putBoolean("sleepingKeyInteraction", true);

		ItemStack result = assemble(upgrade, new ItemStack(Items.RED_DYE));

		assertEquals(ColorHelper.getColor(DyeColor.RED.getTextureDiffuseColors()) & 0xFFFFFF, SleepingUpgradeItem.getColor(result));
		assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(upgrade));
		assertTrue(SleepingUpgradeItem.getCustomColor(upgrade).isEmpty());
		assertTrue(SleepingUpgradeItem.isKeyInteractionEnabled(result));
		assertEquals(1, result.getCount());
	}

	@Test
	void assembleMixesExplicitColorAndAllDyesRegardlessOfGridPosition() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		SleepingUpgradeItem.setColor(upgrade, SleepingUpgradeItem.DEFAULT_COLOR);

		ItemStack result = recipe.assemble(craftingInput(2, 2, new ItemStack(Items.RED_DYE), ItemStack.EMPTY, new ItemStack(Items.BLUE_DYE), upgrade),
				RegistryAccess.EMPTY);

		assertEquals(ColorHelper.calculateColor(SleepingUpgradeItem.DEFAULT_COLOR, -1, List.of(DyeColor.RED, DyeColor.BLUE)) & 0xFFFFFF,
				SleepingUpgradeItem.getColor(result));
		assertEquals(SleepingUpgradeItem.DEFAULT_COLOR, SleepingUpgradeItem.getColor(upgrade));
	}

	@Test
	void assembleWhiteIsExplicitAndDifferentFromUndyedDefault() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		ItemStack dye = new ItemStack(Items.WHITE_DYE);

		ItemStack result = assemble(upgrade, dye);

		assertEquals(ColorHelper.getColor(DyeColor.WHITE.getTextureDiffuseColors()) & 0xFFFFFF, SleepingUpgradeItem.getColor(result));
		assertTrue(SleepingUpgradeItem.getCustomColor(result).isPresent());
	}

	@Test
	void assembleRejectsDeployedUpgradeAndExtraOrMissingIngredients() {
		ItemStack upgrade = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH,
				UUID.randomUUID());
		upgrade.addTagElement("sleepingBagDeployment", SleepingBagDeployment.CODEC.encodeStart(NbtOps.INSTANCE, deployment).result().orElseThrow());

		ItemStack deployedResult = assemble(upgrade, new ItemStack(Items.RED_DYE));
		ItemStack noDyeResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), ItemStack.EMPTY);
		ItemStack wrongIngredientResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), new ItemStack(Items.DIRT));
		ItemStack twoUpgradesResult = assemble(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), new ItemStack(ModItems.SLEEPING_UPGRADE.get()));

		assertTrue(deployedResult.isEmpty());
		assertTrue(noDyeResult.isEmpty());
		assertTrue(wrongIngredientResult.isEmpty());
		assertTrue(twoUpgradesResult.isEmpty());
	}

	private ItemStack assemble(ItemStack first, ItemStack second) {
		return recipe.assemble(craftingInput(2, 1, first, second), RegistryAccess.EMPTY);
	}

	private static TransientCraftingContainer craftingInput(int width, int height, ItemStack... stacks) {
		return new TransientCraftingContainer(mock(AbstractContainerMenu.class), width, height, NonNullList.of(ItemStack.EMPTY, stacks));
	}
}

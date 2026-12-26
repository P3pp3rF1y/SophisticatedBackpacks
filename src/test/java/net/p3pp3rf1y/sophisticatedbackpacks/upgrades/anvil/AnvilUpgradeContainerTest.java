package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.anvil;

import net.minecraft.SharedConstants;
import net.minecraft.core.BlockPos;
import net.minecraft.server.Bootstrap;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.world.entity.player.Abilities;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.inventory.Slot;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.item.Items;
import net.minecraftforge.items.ItemStackHandler;
import net.p3pp3rf1y.sophisticatedcore.common.gui.UpgradeContainerType;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class AnvilUpgradeContainerTest {
	@BeforeAll
	static void bootstrap() {
		SharedConstants.tryDetectVersion();
		Bootstrap.bootStrap();
	}

	@Test
	void refreshUsesSharedNameWithoutAnInputSlotChange() {
		AnvilUpgradeWrapper wrapper = wrapperWithInputs(new ItemStack(Items.BOOK), ItemStack.EMPTY, "First name");
		AnvilUpgradeContainer container = open(wrapper, new Abilities());
		Slot preview = container.getSlots().get(2);
		assertEquals("First name", preview.getItem().getHoverName().getString());

		when(wrapper.getItemName()).thenReturn("New name");
		container.refreshRecipeResult();

		assertEquals("New name", preview.getItem().getHoverName().getString());
		assertEquals(1, container.getCost());
	}

	@Test
	void refreshRecalculatesRepairWhenOnlyInstabuildChanges() {
		ItemStack tool = new ItemStack(Items.IRON_PICKAXE);
		tool.setDamageValue(180);
		tool.setRepairCost(40);
		AnvilUpgradeWrapper wrapper = wrapperWithInputs(tool, new ItemStack(Items.IRON_PICKAXE), "");
		Abilities abilities = new Abilities();
		AnvilUpgradeContainer container = open(wrapper, abilities);
		Slot preview = container.getSlots().get(2);
		container.refreshRecipeResult();
		assertTrue(preview.getItem().isEmpty());

		abilities.instabuild = true;
		container.refreshRecipeResult();

		assertTrue(preview.getItem().is(Items.IRON_PICKAXE));
		assertEquals(0, preview.getItem().getDamageValue());
	}

	private static AnvilUpgradeContainer open(AnvilUpgradeWrapper wrapper, Abilities abilities) {
		Player player = mock(Player.class);
		ServerLevel level = mock(ServerLevel.class);
		when(player.level()).thenReturn(level);
		when(player.blockPosition()).thenReturn(BlockPos.ZERO);
		when(player.getAbilities()).thenReturn(abilities);
		return new AnvilUpgradeContainer(player, 0, wrapper, new UpgradeContainerType<>(AnvilUpgradeContainer::new));
	}

	private static AnvilUpgradeWrapper wrapperWithInputs(ItemStack left, ItemStack right, String name) {
		AnvilUpgradeWrapper wrapper = mock(AnvilUpgradeWrapper.class);
		ItemStackHandler inputs = new ItemStackHandler(2);
		inputs.setStackInSlot(0, left);
		inputs.setStackInSlot(1, right);
		when(wrapper.getInventory()).thenReturn(inputs);
		when(wrapper.getItemName()).thenReturn(name);
		return wrapper;
	}
}

package net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping;

import net.minecraft.core.BlockPos;
import net.minecraft.core.Direction;
import net.minecraft.core.GlobalPos;
import net.minecraft.world.item.ItemStack;
import net.minecraft.world.level.Level;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.IBackpackWrapper;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedcore.upgrades.UpgradeHandler;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.util.List;
import java.util.Optional;
import java.util.UUID;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicReference;

import static org.junit.jupiter.api.Assertions.*;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.when;

class SleepingUpgradeWrapperTest {
	@BeforeAll
	static void bootstrap() throws ReflectiveOperationException {
		SleepingUpgradeTestBootstrap.bootstrap();
	}

	@Test
	void setDeploymentPersistsLinkAndLocksRemovalIncludingSameItemSwap() {
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		UpgradeHandler handler = mock(UpgradeHandler.class);
		when(backpack.getUpgradeHandler()).thenReturn(handler);
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicReference<ItemStack> saved = new AtomicReference<>(ItemStack.EMPTY);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saved.set(stack.copy()));
		when(handler.getTypeWrappers(SleepingUpgradeItem.TYPE)).thenReturn(List.of(upgrade));
		SleepingBagDeployment deployment = new SleepingBagDeployment(GlobalPos.of(Level.OVERWORLD, BlockPos.ZERO), BlockPos.ZERO.south(2), Direction.SOUTH,
				UUID.randomUUID());

		upgrade.setDeployment(Optional.of(deployment));

		assertEquals(Optional.of(deployment), upgrade.getDeployment());
		assertFalse(ModItems.SLEEPING_UPGRADE.get().canRemoveUpgradeFrom(backpack, false).isSuccessful());
		assertFalse(ModItems.SLEEPING_UPGRADE.get().canSwapUpgradeFor(new ItemStack(ModItems.SLEEPING_UPGRADE.get()), 0, backpack, false).isSuccessful());
		assertEquals(Optional.of(deployment), SleepingUpgradeItem.getDeployment(saved.get()));

		upgrade.setDeployment(Optional.empty());

		assertFalse(upgrade.isDeployed());
		assertTrue(ModItems.SLEEPING_UPGRADE.get().canRemoveUpgradeFrom(backpack, false).isSuccessful());
		assertFalse(SleepingUpgradeItem.isDeployed(saved.get()));
	}

	@Test
	void setEnabledLeavesUpgradeEnabledWithoutSaving() {
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicInteger saves = new AtomicInteger();
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saves.incrementAndGet());

		upgrade.setEnabled(false);

		assertTrue(upgrade.isEnabled());
		assertFalse(upgrade.canBeDisabled());
		assertEquals(0, saves.get());
	}

	@Test
	void setKeyInteractionEnabledPersistsSetting() {
		ItemStack item = new ItemStack(ModItems.SLEEPING_UPGRADE.get());
		AtomicReference<ItemStack> saved = new AtomicReference<>(ItemStack.EMPTY);
		IBackpackWrapper backpack = mock(IBackpackWrapper.class);
		UpgradeHandler handler = mock(UpgradeHandler.class);
		when(backpack.getUpgradeHandler()).thenReturn(handler);
		SleepingUpgradeWrapper upgrade = new SleepingUpgradeWrapper(backpack, item, stack -> saved.set(stack.copy()));

		upgrade.setKeyInteractionEnabled(true);

		assertTrue(upgrade.isKeyInteractionEnabled());
		assertTrue(SleepingUpgradeItem.isKeyInteractionEnabled(saved.get()));
	}
}

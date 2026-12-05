package net.p3pp3rf1y.sophisticatedbackpacks.client.init;

import net.minecraftforge.client.event.RegisterColorHandlersEvent;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.BackpackItem;
import net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper.BackpackRenderInfo;
import net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;

import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.COPPER_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.DIAMOND_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.GOLD_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.IRON_BACKPACK;
import static net.p3pp3rf1y.sophisticatedbackpacks.init.ModItems.NETHERITE_BACKPACK;

public class ModItemColors {
	private ModItemColors() {
	}

	public static void registerItemColorHandlers(RegisterColorHandlersEvent.Item event) {
		event.register((backpack, layer) -> {
			if (layer < 0 || layer > 2 || !(backpack.getItem() instanceof BackpackItem)) {
				return -1;
			}
			if (layer == 0) {
				return BackpackItem.getMainColor(backpack);
			} else if (layer == 1) {
				return BackpackItem.getAccentColor(backpack);
			}
			return BackpackRenderInfo.getSleepingBagRenderColor(backpack) | 0xFF_000000;
		}, BACKPACK.get(), COPPER_BACKPACK.get(), IRON_BACKPACK.get(), GOLD_BACKPACK.get(), DIAMOND_BACKPACK.get(), NETHERITE_BACKPACK.get());
		event.register((upgrade, layer) -> layer == 1 ? SleepingUpgradeItem.getColor(upgrade) | 0xFF_000000 : -1, ModItems.SLEEPING_UPGRADE.get());
		event.register((preview, layer) -> layer == 0 ? SleepingUpgradeItem.getColor(preview) | 0xFF_000000 : -1, ModItems.SLEEPING_BAG_PREVIEW.get());
	}
}

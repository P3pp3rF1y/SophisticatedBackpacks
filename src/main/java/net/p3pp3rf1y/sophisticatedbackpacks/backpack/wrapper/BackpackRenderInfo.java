package net.p3pp3rf1y.sophisticatedbackpacks.backpack.wrapper;

import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.item.ItemStack;
import net.p3pp3rf1y.sophisticatedbackpacks.upgrades.sleeping.SleepingUpgradeItem;
import net.p3pp3rf1y.sophisticatedcore.renderdata.RenderInfo;
import net.p3pp3rf1y.sophisticatedcore.util.NBTHelper;

import java.util.List;
import java.util.Optional;
import java.util.function.Supplier;

public class BackpackRenderInfo extends RenderInfo {
	static final String RENDER_INFO_TAG = "renderInfo";
	private static final String SLEEPING_BAG_TINT_TAG = "sleepingBagTint";
	private final ItemStack backpack;

	public BackpackRenderInfo(ItemStack backpack, Supplier<Runnable> getSaveHandler) {
		super(getSaveHandler);
		this.backpack = backpack;
		deserialize();
	}

	public static int getSleepingBagRenderColor(ItemStack backpack) {
		return NBTHelper.getCompound(backpack, RENDER_INFO_TAG).filter(info -> info.contains(SLEEPING_BAG_TINT_TAG))
				.map(info -> info.getInt(SLEEPING_BAG_TINT_TAG)).orElse(SleepingUpgradeItem.DEFAULT_COLOR);
	}

	@Override
	public void setUpgradeItems(List<ItemStack> upgradeItems) {
		ItemStack previousSleepingUpgrade = sleepingUpgrade(getUpgradeItems());
		ItemStack sleepingUpgrade = sleepingUpgrade(upgradeItems);
		Optional<Integer> tint = SleepingUpgradeItem.getCustomColor(sleepingUpgrade);
		if (tint.isPresent()) {
			CompoundTag info = getRenderInfoTag().orElseGet(CompoundTag::new);
			info.putInt(SLEEPING_BAG_TINT_TAG, tint.get());
			serializeRenderInfo(info);
		} else {
			getRenderInfoTag().filter(info -> info.contains(SLEEPING_BAG_TINT_TAG)).ifPresent(info -> {
				info.remove(SLEEPING_BAG_TINT_TAG);
				serializeRenderInfo(info);
			});
		}
		super.setUpgradeItems(upgradeItems, !ItemStack.matches(previousSleepingUpgrade, sleepingUpgrade));
	}

	private static ItemStack sleepingUpgrade(List<ItemStack> upgrades) {
		return upgrades.stream().filter(stack -> stack.getItem() instanceof SleepingUpgradeItem).findFirst().orElse(ItemStack.EMPTY);
	}

	@Override
	protected void serializeRenderInfo(CompoundTag renderInfo) {
		NBTHelper.setCompoundNBT(backpack, RENDER_INFO_TAG, renderInfo);
	}

	@Override
	protected void deserialize() {
		super.deserialize();
	}

	@Override
	protected Optional<CompoundTag> getRenderInfoTag() {
		return NBTHelper.getCompound(backpack, RENDER_INFO_TAG);
	}
}
